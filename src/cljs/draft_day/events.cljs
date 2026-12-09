(ns draft-day.events
  "Every mutating event, and the guards that keep a reply from writing into the
  wrong board.

  A REPLY MUST PROVE IT IS STILL WANTED. Two things can be true by the time one
  lands: the request has been superseded, or the manager has switched leagues
  under it. So `:recompute`/`:fetch-waivers` stamp a monotonic sequence number
  and only the newest may write, and every league-scoped request threads
  `db/league-key` through `:on-success` so the answer goes to the league it was
  asked for. A full re-rank takes long enough that overlapping requests
  routinely answer out of order; without the stamp a board computed under the
  *previous* scoring config wins and stays.

  A BOARD IS STAMPED, NOT CLEARED. `:ranked-loaded` records the
  `db/rules-stamp` its request carried, so the board can *say* it belongs to
  another league rather than blanking. Clearing could not: two leagues on one
  format would blank for nothing, and a recompute that never lands would leave
  an empty table explaining itself no better than a wrong one. `:waivers` is
  the exception: it states facts about a league (who is rostered, your FAAB,
  the drop), and under another league's name those are not stale, they are
  false.

  PERSISTENCE IS ALL-OR-NOTHING. Saved state either matches the current
  `fx/storage-version` or is not loaded at all, so no event here repairs one.
  Archived drafts live under their own key and version and are unaffected by a
  bump.

  The in-season half runs on the same statelessness as the draft board: the
  browser owns the synced league and re-POSTs it, and the server holds nothing
  between requests."
  (:require [clojure.string :as str]
            [re-frame.core :as rf]
            [draft-day.db :as db]
            [draft-day.sensei :as sensei]
            [draft-day.providers :as providers]
            [draft-day.scoring :as scoring]
            [draft-day.fx :as fx]))

;; Persist a whitelisted slice to localStorage after any mutating event.
(def persist
  (rf/->interceptor
   :id :persist
   :after (fn [ctx]
            (let [new-db (or (get-in ctx [:effects :db]) (get-in ctx [:coeffects :db]))]
              (assoc-in ctx [:effects :persist!] (select-keys new-db db/persist-keys))))))

;; ---- boot / data loading ----

(defn place-view
  "Put an unplaced view on the tab its phase opens on — through `:set-view`, so
  that tab's board loads — once the phase is known, and only then: placing it
  sooner drew one half and took it back. `fallback` stands in for a phase the
  data will never settle. Once placed, only a league switch or a phase change
  moves it; a later universe reload must not carry the manager off the board
  he kept up to undo the last pick."
  ([db] (place-view db nil))
  ([db fallback]
   (when (nil? (:view db))
     (when-let [v (db/view-for db (or (db/phase db) fallback) nil)]
       [:dispatch [:set-view v]]))))

(def sync-max-age-ms
  "How old a league's stored rosters may be before opening it syncs them again.
  Not zero: a sync re-fetches the season's whole bid history."
  (* 15 60 1000))

(defn sync-due?
  "Whether league `entry`'s stored rosters are too old to draw: never synced,
  synced over `sync-max-age-ms` before `now-ms`, or with no `:synced-at` to
  say when. A stored sync is drawn as the truth, so one older than the last
  claim lists a held player as free."
  [entry now-ms]
  (or (nil? (:sync entry))
      (not (< (- now-ms (js/Date.parse (:synced-at entry))) sync-max-age-ms))))

(rf/reg-event-fx
 :boot
 (fn [_ _]
   ;; Archived drafts are read separately — see the ns docstring.
   (let [db    (-> (merge (db/default-db) (fx/load-persisted))
                   (assoc :drafts (fx/read-drafts))
                   (update :columns db/reconcile-columns db/column-catalog)
                   (update :waiver-columns db/reconcile-columns db/waiver-column-catalog))
         ;; A stored override or a synced league's finished draft already says
         ;; which half this is; otherwise the week does, when the universe lands.
         ;; A stored tab is reopened through `:set-view` so its board loads,
         ;; unless its phase no longer has it.
         place (if-let [v (:view db)]
                 [:dispatch [:set-view (db/view-for db v)]]
                 (place-view db))
         lg    (db/active-league db)]
     {:db db
      :fx (cond-> [[:dispatch [:fetch-players]]
                   [:dispatch [:fetch-sensei-status]]]
            place (conj place)
            ;; One never synced is left to `:set-view`'s first-open sync.
            (and (:sync lg) (sync-due? lg (js/Date.now)))
            (conj [:dispatch [:sync-league (select-keys lg [:provider :league-id])]]))})))

;; The archive is written by an effect; this is the one place it is read back
;; into db, so there is a single reader rather than two `conj`s that can drift.
(rf/reg-event-db :refresh-drafts
  (fn [db _] (assoc db :drafts (fx/read-drafts))))

(rf/reg-event-fx
 :fetch-players
 (fn [{:keys [db]} [_ refresh?]]
   {:db   (assoc db :status "Loading players…" :universe-error nil)
    :http {:method :get
           :url (str "/api/players" (when refresh? "?refresh=true"))
           :on-success [:players-loaded]
           :on-failure [:load-failed]}}))

(rf/reg-event-fx
 :players-loaded
 (fn [{:keys [db]} [_ resp]]
   (let [status (str (:count resp) " players · " (:source resp))
         db'    (assoc db
                       :players (:players resp)
                       :universe (:universe resp)
                       :status status
                       :universe-status status)
         ;; The universe carries `:through-week`, so this is the first moment
         ;; the app is sure whether the season has started.
         place  (place-view db')]
     {:db db'
      :fx (cond-> [[:dispatch [:recompute]]]
            place (conj place))})))

;; For the player card's week-by-week log. No re-rank: the rankings request reads
;; the server's universe, not this copy. A failure keeps the copy already held.
(rf/reg-event-fx
 :reload-universe
 (fn [_ _]
   {:http {:method :get
           :url "/api/players"
           :on-success [:universe-reloaded]
           :on-failure [:universe-reload-failed]}}))

(rf/reg-event-db :universe-reloaded
  (fn [db [_ resp]]
    (assoc db :players (:players resp) :universe (:universe resp))))

(rf/reg-event-db :universe-reload-failed
  (fn [db _] db))

(rf/reg-event-fx :load-failed
  (fn [{:keys [db]} [_ err]]
    ;; The week will not come now. Whatever else says season still does — a
    ;; synced league's finished draft — and otherwise draft day, where this
    ;; status line is read.
    ;;
    ;; `:universe-error` beside it, because the status line is shared: a tab
    ;; that waits on the universe must be able to tell failed from still coming.
    (let [place (place-view db :draft)]
      (cond-> {:db (assoc db :status (str "Load failed: " err) :universe-error err)}
        place (assoc :fx [place])))))

;; ---- rankings recompute ----

(defn- league-state [db]
  {:teams              (:teams db)
   :drafted-player-ids (vec (keys (:drafted db)))
   :starting-bankroll  (get-in db [:config :starting-bankroll])
   :picks              (:picks db)})

(rf/reg-event-fx
 :recompute
 (fn [{:keys [db]} _]
   ;; Universe still in flight; :players-loaded re-dispatches once it lands,
   ;; so a config change made in the meantime is picked up rather than lost.
   (if-not (seq (:players db))
     {}
     (let [n (inc (:recompute-seq db 0))]
       {:db   (assoc db :recompute-seq n)
        :http {:method :post :url "/api/rankings"
               :body {:num-teams          (get-in db [:config :num-teams])
                      :scoring            (get-in db [:config :scoring])
                      :replacement-config (db/replacement-config (get-in db [:config :roster]))
                      :league-state       (league-state db)}
               ;; Rules ride along so the board can be compared against the
               ;; rules in force when it is *read* — see the ns docstring.
               :on-success [:ranked-loaded n (db/rules-stamp (:config db))]
               :on-failure [:recompute-failed n]}}))))

(rf/reg-event-db :ranked-loaded
  (fn [db [_ n rules resp]]
    ;; Only the newest request may write the board — see the ns docstring.
    (if-not (= n (:recompute-seq db))
      db
      (let [err (:recompute-error db)]
        (cond-> (assoc db :ranked resp :ranked-rules rules :recompute-error nil)
          ;; Reclaim the status line only while the error is still on it —
          ;; a league import owns it too and may have spoken since.
          (and err (= err (:status db)))
          (assoc :status (:universe-status db)))))))

(rf/reg-event-db :recompute-failed
  (fn [db [_ n err]]
    ;; Leave :ranked alone: stale but readable beats blank, and the status
    ;; line plus `:ranked-rules` are what say so. See the ns docstring. Only the
    ;; newest request may speak, or an old failure sits over a board that landed.
    (if-not (= n (:recompute-seq db))
      db
      (let [msg (str "Rankings update failed: " err)]
        (assoc db :status msg :recompute-error msg)))))

;; ---- UI state ----

(rf/reg-event-fx :set-view [persist]
  (fn [{:keys [db]} [_ v section]]
    ;; Each board is a full rank of the universe, so it loads on first open
    ;; only: after that a refresh is a button, not a side effect of navigation.
    ;;
    ;; `section` deep-links into Settings — "Connect a league" means the
    ;; accounts section, not whichever one was open last.
    ;;
    ;; Which boards a tab loads is `db/waiver-views` and `db/matchup-view?` —
    ;; every season tab needs the matchup, for the header's week. A league
    ;; whose rosters never arrived is synced first, as `:set-active-league`
    ;; does; `:league-synced` asks for both boards.
    (let [lg       (db/active-league db)
          matchup? (and (db/matchup-view? v) (nil? (:matchup db)))
          fx       (if (and matchup? lg (nil? (:sync lg))
                            (providers/matchups? (:provider lg)))
                     [[:dispatch [:sync-league (select-keys lg [:provider :league-id])]]]
                     (cond-> []
                       (and (db/waiver-views v) (nil? (:waivers db)))
                       (conj [:dispatch [:fetch-waivers]])
                       matchup? (conj [:dispatch [:fetch-matchup]])))]
      (cond-> {:db (cond-> (assoc db :view v)
                     section (assoc :settings-section section))}
        (seq fx) (assoc :fx fx)))))
;; ---- phase ----

(defn with-phase
  "Store `p` as the phase override for league `k` — or, with `k` nil, for when
  no league is active. `p` is stored exactly: nil is automatic."
  [db k p]
  (if k (assoc-in db [:leagues k :phase] p) (assoc db :phase p)))

(rf/reg-event-fx :set-phase [persist]
  (fn [{:keys [db]} [_ k p]]
    ;; Only a change to the league on screen moves the view, and only off a tab
    ;; the new phase does not have.
    (let [db' (with-phase db k p)
          v   (db/view-for db' (:view db'))]
      (cond-> {:db db'}
        (and (= k (:active-league db)) (not= v (:view db')))
        (assoc :fx [[:dispatch [:set-view v]]])))))

(rf/reg-event-db :set-settings-section (fn [db [_ k]] (assoc db :settings-section k)))
(rf/reg-event-db :set-search    (fn [db [_ q]] (assoc db :search q)))
(rf/reg-event-db :set-pos-filter (fn [db [_ p]] (assoc db :pos-filter (if (= p (:pos-filter db)) nil p))))
(rf/reg-event-db :set-nominated (fn [db [_ id]] (assoc db :nominated-id id)))
(rf/reg-event-db :set-status    (fn [db [_ s]] (assoc db :status s)))

;; ---- watch list ----
;; Client-only tracking state, feeding no valuation input — so these persist
;; but deliberately skip :recompute (as :set-position-budget does).

(rf/reg-event-db :watch-toggle [persist]
  (fn [db [_ id]]
    (update db :watchlist
            (fn [ids]
              (if (some #{id} ids)
                (vec (remove #{id} ids))
                ;; Appended, never inserted: the order is the manager's, and a
                ;; new star does not jump the ones already ranked.
                (conj (vec ids) id))))))

(rf/reg-event-db :watch-remove [persist]
  (fn [db [_ id]] (update db :watchlist #(vec (remove #{id} %)))))

;; Keyed by player-id, not row index — the rows on screen are the *undrafted*
;; watch list, so an index there is not one into the stored vector.
(rf/reg-event-db :move-watch-onto [persist]
  (fn [db [_ from-id to-id]]
    (update db :watchlist db/move-watch-onto from-id to-id)))

;; A one-shot rewrite, not a sort mode — there is no `:watch-sort` key in db to
;; consult afterwards, which is what lets `:watchlist-players` promise an order.
(rf/reg-event-db :watch-sort [persist]
  (fn [db [_ k]]
    ;; The one place a stale read would *write*: sorting between a switch and
    ;; its reply would persist the previous league's ranking. So it refuses.
    (if (not= (:ranked-rules db) (db/rules-stamp (:config db)))
      db
      (update db :watchlist db/sort-watchlist
              (db/index-by-id (get-in db [:ranked :players])) k))))

(rf/reg-event-db
 :set-sort
 (fn [db [_ k]]
   (update db :sort
           (fn [{:keys [key dir]}]
             (if (= key k)
               {:key k :dir (- dir)}
               ;; Ascending where lower is better (ranks, tiers, ADP) and for
               ;; text; everything else is dollars or points, best-first.
               {:key k :dir (if (#{:name :team :position :rank :adp :ecr :tier :fp-tier} k) 1 -1)})))))

;; ---- columns ----

(rf/reg-event-db :toggle-column [persist]
  (fn [db [_ k]]
    (update db :columns (fn [cols] (mapv #(if (= (:key %) k) (update % :visible? not) %) cols)))))

;; Reorder is keyed, not indexed: the picker drags against every column while the
;; board header drags against the visible ones only, and both dispatch this.
(rf/reg-event-db :move-column-onto [persist]
  (fn [db [_ from-k to-k]]
    (update db :columns db/move-column-onto from-k to-k)))

(rf/reg-event-db :reset-columns [persist]
  (fn [db _] (assoc db :columns (db/default-columns))))

;; ---- draft actions ----

;; One copy of the FLEX rule, in `db` so both sides of the wire read the same
;; one — this file's private version was the fourth spelling of it.
(def ^:private eligible? db/slot-accepts?)

(defn- fill-slot [roster position player-id]
  (if-let [idx (first (keep-indexed (fn [i s] (when (and (nil? (:player-id s))
                                                         (eligible? (:pos s) position)) i))
                                    roster))]
    (assoc-in roster [idx :player-id] player-id)
    roster))

(rf/reg-event-fx :record-pick [persist]
  (fn [{:keys [db]} [_ {:keys [player-id price team-id position]}]]
    (let [price (js/parseInt price 10)
          teams (mapv (fn [t]
                        (if (= (:team-id t) team-id)
                          (-> t
                              (update :roster fill-slot position player-id)
                              (update :bankroll - price))
                          t))
                      (:teams db))]
      {:db (-> db
               (assoc :teams teams)
               (update :drafted assoc player-id {:price price :team-id team-id})
               (update :picks conj {:player-id player-id :position position :price price :team-id team-id})
               (assoc :nominated-id nil))
       :fx [[:dispatch [:recompute]]]})))

(rf/reg-event-fx :undo-pick [persist]
  (fn [{:keys [db]} [_ player-id]]
    (let [{:keys [price team-id]} (get-in db [:drafted player-id])
          teams (mapv (fn [t]
                        (if (= (:team-id t) team-id)
                          (-> t
                              (update :roster (fn [r] (mapv #(if (= (:player-id %) player-id)
                                                               (assoc % :player-id nil) %) r)))
                              (update :bankroll + price))
                          t))
                      (:teams db))]
      {:db (-> db
               (assoc :teams teams)
               (update :drafted dissoc player-id)
               (update :picks (fn [ps] (vec (remove #(= (:player-id %) player-id) ps)))))
       :fx [[:dispatch [:recompute]]]})))

;; ---- config / Sleeper import ----

;; ---- modals ----
;; `:modal` names what is open. A modal with no argument is a bare keyword; one
;; that needs an argument is `{:kind ... :player-id ...}`. `db/modal-kind` is
;; the one reader that knows both shapes, so nothing here has to.

(def news-fresh-ms
  "How long a player's news is reused before reopening his card asks again."
  (* 5 60 1000))

(defn show-modal-effects
  "A player card opens on the game log and asks for his news; every other modal
  is just shown."
  [db m]
  (let [card? (= :player-detail (db/modal-kind m))]
    {:db (cond-> (assoc db :modal m)
           card? (assoc :player-detail-tab :game-log))
     :fx (cond-> []
           card? (conj [:dispatch [:fetch-player-news (:player-id m)]]))}))

(rf/reg-event-fx :show-modal
  (fn [{:keys [db]} [_ m]] (show-modal-effects db m)))

(rf/reg-event-db :set-player-detail-tab
  (fn [db [_ tab]] (assoc db :player-detail-tab tab)))

;; Reopening a card inside `news-fresh-ms` costs no request. A failure is retried
;; on the next open, so one dropped request does not blank a player until reload.
(rf/reg-event-fx :fetch-player-news
  (fn [{:keys [db]} [_ id]]
    (let [{:keys [state at]} (get-in db [:player-news id])
          now (js/Date.now)]
      (when (and id (not (or (= :loading state)
                             (and (= :loaded state) at (< (- now at) news-fresh-ms)))))
        {:db   (assoc-in db [:player-news id] {:state :loading})
         :http {:method :get
                :url (str "/api/players/" (js/encodeURIComponent id) "/news")
                :on-success [:player-news-loaded id]
                :on-failure [:player-news-failed id]}}))))

(rf/reg-event-db :player-news-loaded
  (fn [db [_ id reply]]
    (assoc-in db [:player-news id] {:state :loaded :reply reply :at (js/Date.now)})))

(rf/reg-event-db :player-news-failed
  (fn [db [_ id _err]]
    (assoc-in db [:player-news id] {:state :failed})))
(rf/reg-event-db :close-modal (fn [db _] (assoc db :modal nil)))

(rf/reg-event-db :escape-pressed
  ;; One Escape, one effect, and the modal wins because it is on top of the
  ;; tile. Closing the modal AND clearing the comparison underneath it would
  ;; take away the pair the manager was holding, invisibly, behind the thing he
  ;; just shut.
  ;;
  ;; It is one event rather than a handler per surface because two document-level
  ;; listeners are order-dependent: whichever ran second would see `:modal`
  ;; already nil and clear `:compare` anyway. The precedence has to be a rule in
  ;; one place, which is also what makes it testable.
  ;;
  ;; The comparison is cleared only from the tab it is on. The listener lives in
  ;; `core/app` now and so is attached for the life of the app, where it used to
  ;; unmount with the tile — without this the manager could hold a pair, switch
  ;; to the draft board, press Escape for some unrelated reason and come back to
  ;; find it gone, which is the same silent loss the paragraph above is about.
  ;; The modal is not view-scoped: it opens over whatever is on screen.
  (fn [db _]
    (cond
      (:modal db)         (assoc db :modal nil)
      (and (= :waivers (:view db))
           (seq (:compare db))) (assoc db :compare [])
      :else               db)))

(rf/reg-event-fx :archive-draft
  (fn [{:keys [db]} _]
    ;; Refuses an empty shell, and a repeat press against unchanged state —
    ;; that would list one draft as several. Only the first applies on start.
    (when (and (db/drafted-anything? db)
               (not= (:picks db) (:picks (last (fx/read-drafts)))))
      {:archive-draft! (db/archive-entry db (.toISOString (js/Date.)))
       :fx [[:dispatch [:refresh-drafts]]]})))

(rf/reg-event-fx :start-draft [persist]
  (fn [{:keys [db]} [_ {:keys [num-teams starting-bankroll team-names]}]]
    ;; The modal draws a connected league's figures read-only; this holds the
    ;; same line, so the modal is not a way round Settings.
    (let [owned     (db/league-owned-keys db)
          pick      (fn [k typed] (if (owned k) (get-in db [:config k]) typed))
          finite    (fn [x] (when (and (number? x) (js/isFinite x)) x))
          num-teams (max 2 (min 20 (or (finite (pick :num-teams num-teams)) 12)))
          bankroll  (max 1 (or (finite (pick :starting-bankroll starting-bankroll)) 200))
          cfg   (assoc (:config db)
                       :num-teams num-teams
                       :starting-bankroll bankroll)
          teams (db/make-teams-named (take num-teams (concat team-names (repeat "")))
                                     (:roster cfg) bankroll)]
      {:db (-> db
               (db/set-config cfg)
               (assoc :teams teams)
               ;; reset ALL in-progress draft state
               (assoc :drafted {} :picks [] :nominated-id nil :modal nil)
               (assoc :my-team-id (:team-id (first teams))))
       ;; The one place a completed draft is destroyed. `db` is still the
       ;; outgoing draft: `:db` above is a value, not an assignment.
       :fx [(when (db/drafted-anything? db)
              [:archive-draft! (db/archive-entry db (.toISOString (js/Date.)))])
            [:dispatch [:refresh-drafts]]
            [:dispatch [:recompute]]]})))

(defn apply-config
  "Merge `new-cfg` into the live config and rebuild the teams it sizes.

  Debounced for the same reason as :set-scoring-weight — the League and Roster
  fields dispatch per keystroke, and each one re-ranks the whole universe."
  [db new-cfg]
  (let [cfg   (merge (:config db) new-cfg)
        teams (if (empty? (:picks db))
                (db/make-teams (:num-teams cfg) (:roster cfg) (:starting-bankroll cfg))
                (:teams db))]
    {:db (-> db (db/set-config cfg) (assoc :teams teams))
     :debounce {:id :recompute :event [:recompute]}}))

;; The import's own path: it is what sets a league's rules, so nothing is
;; dropped here. Hand edits go through `:edit-config`.
(rf/reg-event-fx :apply-config [persist]
  (fn [{:keys [db]} [_ new-cfg]]
    (apply-config db new-cfg)))

;; A hand edit from Settings. What the active league sets is dropped — its
;; import is the only writer, and an edit here would be reverted by the next
;; Re-sync without a word.
(rf/reg-event-fx :edit-config [persist]
  (fn [{:keys [db]} [_ new-cfg]]
    (let [cfg (apply dissoc new-cfg (db/league-owned-keys db))]
      (if (seq cfg) (apply-config db cfg) {}))))

;; Manager's per-position budget plan — client-only tracking, so no team
;; rebuild and no :recompute; just persist the :config slice.
(rf/reg-event-db :set-position-budget [persist]
  (fn [db [_ bucket v]]
    (let [v (if (and (number? v) (not (js/isNaN v))) (max 0 v) 0)]
      (db/update-config db assoc-in [:budget-plan bucket] v))))

(defn scoring-editable?
  "A connected league's scoring is its import's, never the manager's — see
  `db/league-owned-keys`."
  [db]
  (not (contains? (db/league-owned-keys db) :scoring)))

(rf/reg-event-fx :select-scoring-preset [persist]
  (fn [{:keys [db]} [_ preset]]
    (if (scoring-editable? db)
      {:db (db/update-config db assoc :scoring preset)
       :fx [[:dispatch [:recompute]]]}
      {})))

;; Seeded from the shared preset table, never a fetched one: picking Custom
;; before an async reply landed used to write nil, which the server read as PPR.
(rf/reg-event-fx :enable-custom-scoring [persist]
  (fn [{:keys [db]} _]
    (let [s (get-in db [:config :scoring])]
      (if (or (map? s) (not (scoring-editable? db)))
        {}
        {:db (db/update-config db assoc :scoring (scoring/resolve-config s))
         :fx [[:dispatch [:recompute]]]}))))

(rf/reg-event-fx :set-scoring-weight [persist]
  (fn [{:keys [db]} [_ stat-key v]]
    ;; `usable-weight` is the server's own guard; a NaN used to 400 the call.
    ;; Debounced, because each edit re-ranks the whole universe.
    (if (scoring-editable? db)
      {:db (db/update-config db assoc-in [:scoring stat-key] (scoring/usable-weight v))
       :debounce {:id :recompute :event [:recompute]}}
      {})))

(defn league-request
  "The body of an import or a sync: which league, and what authorizes asking.

  The season is the *league entry's* and not this year's. A host that puts the
  season in its URL — ESPN does — would otherwise be asked in January for next
  season's copy of a league still being played, and answer with an empty shell
  rather than an error."
  [db {:keys [provider league-id] :as league}]
  (let [stored (get-in db [:leagues (db/league-key provider league-id)])
        league (merge stored league)]
    {:provider    provider
     :league-id   league-id
     :season      (:season league)
     :credentials (db/credentials-for db league)}))

(rf/reg-event-fx :import-league
  (fn [{:keys [db]} [_ {:keys [provider league-id] :as league}]]
    ;; `db/league-key` calls `name` on the provider, and `(name nil)` throws in
    ;; ClojureScript — killing the event rather than reporting anything.
    (if-not (and provider league-id)
      {:db (assoc db :status "Nothing to import — no league is selected.")}
      ;; The key rides along so imported rules land in the league they were
      ;; fetched for — see the ns docstring.
      (let [k (db/league-key provider league-id)]
        {:db   (-> db
                   (assoc :status "Importing league…")
                   (update :importing (fnil conj #{}) k))
         :http {:method :post :url "/api/league/import"
                :body (league-request db league)
                :on-success [:league-import-loaded k]
                :on-failure [:league-import-failed k]}}))))

;; A failed import now arrives at :league-import-failed, because the :http effect
;; routes any non-2xx there; this handler only ever sees a real config.
(rf/reg-event-fx :league-import-loaded [persist]
  (fn [{:keys [db]} [_ k resp]]
    ;; Nils dropped, not merged: a provider that omits a field has no opinion
    ;; about it, and `merge`ing the nil over what the manager already has is
    ;; how a missing `total_rosters`/`settings.size` reaches `db/make-teams` as
    ;; a team count of nothing.
    (let [cfg      (into {} (remove (comp nil? val))
                         (select-keys resp [:scoring :roster :num-teams :starting-bankroll]))
          known?   (contains? (:leagues db) k)
          ;; Only the active league's rules may touch the board.
          live?    (or (nil? k) (= k (:active-league db)))
          ;; Re-sync re-imports every time, and a league's rules almost never
          ;; move between presses: an unchanged import re-prices nothing.
          changed? (not= cfg (select-keys (:config db) (keys cfg)))]
      ;; What the import could not apply goes on the league, persisted, so the
      ;; warning outlives a reload and a late reply lands in its own league.
      ;; The status line describes *the board*, so it is gated with
      ;; `:apply-config` — a late reply would otherwise announce the old league.
      {:db (cond-> (update db :importing disj k)
             known? (-> (update-in [:leagues k :config] merge cfg)
                        (update-in [:leagues k] merge (select-keys resp [:name :season]))
                        (assoc-in [:leagues k :rules]
                                  {:status      :imported
                                   :unsupported (vec (:unsupported-scoring resp))
                                   :bankroll?   (contains? cfg :starting-bankroll)})))
       :fx (cond-> []
             (and live? changed?)
             (into [[:dispatch [:apply-config cfg]]
                    ;; Both in-season boards are priced under the rules too, and
                    ;; the sync that raced this import asked under the old ones;
                    ;; the seq guards drop its reply.
                    [:dispatch [:fetch-waivers]]])
             (and live? changed? (= :matchup (:view db)))
             (conj [:dispatch [:fetch-matchup]])
             live?
             (conj [:dispatch [:set-status (str "✓ Imported \"" (:name resp) "\" (" (:season resp) ")")]]))})))

(defn mark-stale
  "Flag the account a league is read through as needing a reconnect.

  On the account and not on the app, because the flag has to say *which* one:
  a manager with a Sleeper league and an ESPN league whose cookie expired must
  be sent to the ESPN card and left alone on the other."
  [db k stale?]
  (if-let [ak (:account-key (get-in db [:leagues k]))]
    (assoc-in db [:accounts ak :credentials-stale?] stale?)
    db))

(rf/reg-event-db :league-import-failed [persist]
  (fn [db [_ k err status]]
    ;; Both status lines: Settings renders `:waiver-status`, the header
    ;; `:status`, and only one put the failure on the unwatched tab.
    ;; Recorded on the league, because its rules are read-only: the manager
    ;; has to be told the board is still on the ones it had before. Assoc'd,
    ;; not replaced — the last good import's unapplied rules are still the
    ;; ones in force, and a failed retry must not wipe the list of them.
    (let [msg (str "League import failed: " err)]
      (cond-> (-> db
                  (assoc :status msg :waiver-status msg)
                  (update :importing disj k))
        (contains? (:leagues db) k) (update-in [:leagues k :rules] assoc :status :failed :error err)
        (= 401 status) (mark-stale k true)))))

;; ---- in-season: league sync + waivers ----

(rf/reg-event-fx :set-my-roster-id [persist]
  (fn [{:keys [db]} [_ id]]
    ;; Almost everything on the board is measured *from* this, and the first
    ;; board came back while it was nil — so picking a team must refetch.
    (if-let [k (:active-league db)]
      {:db  (assoc-in db [:leagues k :my-roster-id] id)
       :fx  [[:dispatch [:fetch-waivers]]]}
      {})))

;; ---- the active league ----

(defn activate
  "Make `k` the league everything on screen is about, swapping in its config,
  its teams and whatever the last league's board asserted about *its* league.

  `default-config` underneath, because a league whose import never landed has
  scoring and roster but no bankroll, and a nil bankroll reaches the rankings
  request as null."
  [db k]
  (let [cfg (merge db/default-config (get-in db [:leagues k :config]))]
    (cond-> (assoc db
                   :active-league k
                   :config cfg
                   ;; Dropped, while `:ranked` is only stamped — ns docstring.
                   :waivers nil
                   ;; Who you are playing and what he scored: under another
                   ;; league's name those are false, not stale.
                   :matchup nil
                   :matchup-pick nil
                   :lineup-view {}
                   :matchup-status nil
                   ;; And any reply still in flight about it: a switch only
                   ;; refetches on the matchup tab, so without the bump the old
                   ;; league's reply still matches and lands under this one.
                   :matchup-seq (inc (:matchup-seq db 0))
                   ;; Goes with the board it was asked about: a free agent in
                   ;; one league is rostered in another.
                   :compare []
                   ;; Answers about the league you left are false under this one's
                   ;; name; the bump drops what is still streaming.
                   :sensei-messages []
                   :sensei-busy? false
                   :sensei-seq (inc (:sensei-seq db 0)))
      ;; `:teams` is built from `:num-teams`, `:starting-bankroll` and the
      ;; roster template, all of which just moved. Picks keep theirs — TODO.md.
      (empty? (:picks db))
      (assoc :teams (db/make-teams (:num-teams cfg) (:roster cfg) (:starting-bankroll cfg))))))

(rf/reg-event-fx :set-active-league [persist]
  (fn [{:keys [db]} [_ k]]
    ;; Both boards, because both are priced under this league's rules — a
    ;; switch that moved one would leave Worth priced under the league you left.
    (if-let [entry (get (:leagues db) k)]
      ;; Leagues can be in different phases, so the tab on screen may not exist
      ;; in this one. Resolved here rather than through `:set-view`: both boards
      ;; are already being fetched below.
      (let [db'  (activate db k)
            view (db/view-for db' (:view db'))]
        {:db (assoc db' :view view)
         :fx (cond-> [[:http-stream-abort :sensei]
                      [:dispatch [:recompute]]
                      [:dispatch [:fetch-waivers]]]
               ;; A league added by pasted id has rosters nobody has fetched, and
               ;; a waiver board built on no league says everyone is free; one
               ;; synced long ago is wrong about the same claims.
               (sync-due? entry (js/Date.now))
               (conj [:dispatch [:sync-league (select-keys entry [:provider :league-id])]])
               ;; Only while a season tab is on screen, since the header's week
               ;; is the matchup's; anywhere else `:set-view`'s first-open fetch
               ;; picks it up, and this one is live. Not before a first sync,
               ;; which asks for it once there are rosters.
               (and (db/matchup-view? view) (:sync entry))
               (conj [:dispatch [:fetch-matchup]]))})
      {})))

(rf/reg-event-fx :sync-league
  (fn [{:keys [db]} [_ {:keys [provider league-id] :as league}]]
    ;; `db/league-key` calls `name` on the provider, and `(name nil)` throws in
    ;; ClojureScript — killing the event rather than reporting anything.
    (if-not (and provider league-id)
      {:db (assoc db :waiver-status "Nothing to sync — no league is selected.")}
      ;; Both keys: the board's status line is on two of the four season tabs,
      ;; and `:sync-status` is what the header's Re-sync shows on all of them.
      {:db   (assoc db :waiver-status "Syncing rosters…" :sync-status "Syncing rosters…"
                    :sync-error nil)
       :http {:method :post :url "/api/league/sync"
              :body (league-request db league)
              :on-success [:league-synced (db/league-key provider league-id)]
              :on-failure [:league-sync-failed (db/league-key provider league-id)]}})))

(rf/reg-event-fx :refresh-league
  (fn [{:keys [db]} [_ {:keys [provider league-id]}]]
    ;; Rules too, having no hand edit to overwrite (`db/league-owned-keys`), and
    ;; the universe, whose week-by-week logs are otherwise fetched only at boot.
    (if-not (and provider league-id)
      {:db (assoc db :waiver-status "Nothing to sync — no league is selected.")}
      (let [req {:provider provider :league-id league-id}]
        {:fx [[:dispatch [:sync-league req]]
              [:dispatch [:import-league req]]
              [:dispatch [:reload-universe]]]}))))

(rf/reg-event-fx :league-synced [persist]
  (fn [{:keys [db]} [_ k resp]]
    ;; Repaired on the way *in*, not only at boot: a provider that grew or
    ;; dropped a field should fail here, where the status line can say so.
    (let [league   (db/reconcile-league-sync resp)
          entry    (get (:leagues db) k)
          ;; Only when unset: a manager who corrected the dropdown must not
          ;; have that undone by the next re-sync.
          mine     (or (:my-roster-id entry)
                       (db/my-roster-id-for (:teams league)
                                            (:user-id (db/league-account db entry))))]
      ;; A reply for a league disconnected while it was in flight would merge
      ;; into a fresh entry with a name and a sync and no provider.
      (if-not entry
        {}
        {:db (-> db
               (update-in [:leagues k] merge
                          ;; Client clock: it answers "how old is what I am
                          ;; looking at", which is a question about this browser.
                          (cond-> {:sync league :my-roster-id mine
                                   :synced-at (.toISOString (js/Date.))}
                            ;; Name and season ride along so a league synced
                            ;; by pasted id still reads in the switcher.
                            (:name league)   (assoc :name (:name league))
                            (:season league) (assoc :season (:season league))))
               (assoc :waiver-status (if league
                                       (str "✓ Synced " (count (:teams league)) " rosters")
                                       "Sync returned nothing usable")
                      ;; Quiet again on success: the header's button then says
                      ;; how old the rosters are, which is the fresher fact —
                      ;; unless the bid history beside them did not refresh.
                      :sync-status (cond
                                     (not league) "Sync returned nothing usable"
                                     (:bid-history-error league)
                                     (str "bid history not refreshed: " (:bid-history-error league)))
                      :sync-error (boolean (or (not league) (:bid-history-error league)))))
       :fx (cond-> [[:dispatch [:fetch-waivers]]]
             ;; The matchup board asked with no rosters is every team empty.
             (and (db/matchup-view? (:view db)) (= k (:active-league db)))
             (conj [:dispatch [:fetch-matchup]]))}))))

(rf/reg-event-fx :connect-account
  (fn [{:keys [db]} [_ provider credentials]]
    ;; POST, not GET: an ESPN espn_s2 is a live session token and a query
    ;; string reaches browser history, proxy logs and Referer headers.
    {:db   (assoc db :waiver-status (str "Connecting to " (providers/label provider) "…"))
     :http {:method :post :url "/api/account/connect"
            :body {:provider (name provider) :credentials credentials}
            :on-success [:account-connected provider credentials]
            :on-failure [:account-connect-failed provider]}}))

(rf/reg-event-fx :account-connected [persist]
  (fn [{:keys [db]} [_ provider credentials {:keys [user leagues leagues-error]}]]
    ;; Credentials are stored, or this is a login the manager has to repeat on
    ;; every reload. They are the account's, not the app's: every league read
    ;; through it sends these and nothing else does.
    (let [ak  (db/account-key provider (:user-id user))
          db' (-> db
                  (assoc-in [:accounts ak]
                            {:provider    (name provider)
                             :user-id     (:user-id user)
                             :username    (:display-name user)
                             :avatar      (:avatar user)
                             :credentials credentials})
                  ;; Scoped to the account, so connecting a second host does not
                  ;; blow away the first one's list.
                  (update-in [:accounts ak] dissoc :credentials-stale?)
                  (assoc-in [:league-choices ak] (vec leagues))
                  (assoc-in [:league-choices-error ak] leagues-error))]
      (cond
        leagues-error
        {:db (assoc db' :waiver-status
                    (str (providers/label provider)
                         " is connected, but its leagues could not be listed. Paste a league ID."))}

        (empty? leagues)
        {:db (assoc db' :waiver-status
                    (str "That " (providers/label provider)
                         " account plays in no leagues this season."))}

        ;; One league is not a choice. Making the manager pick it out of a list
        ;; of one is a step that asks him to confirm the only possible answer.
        (= 1 (count leagues))
        {:db db' :fx [[:dispatch [:league-choose ak (first leagues)]]]}

        :else
        {:db (assoc db' :waiver-status (str "Pick one of " (count leagues) " leagues."))}))))

(rf/reg-event-db :account-connect-failed [persist]
  (fn [db [_ provider err status]]
    ;; Marked on whatever account this host already has, if any. A first
    ;; connection has no account to flag and the status line is the whole
    ;; report — there is nothing yet to reconnect.
    (cond-> (assoc db :waiver-status
                   (str (providers/label provider) " connection failed: " err))
      (= 401 status)
      (update :accounts
              #(reduce-kv (fn [m ak a]
                            (assoc m ak (cond-> a
                                          (= (name provider) (:provider a))
                                          (assoc :credentials-stale? true))))
                          {} %)))))

(rf/reg-event-fx :disconnect-account [persist]
  (fn [{:keys [db]} [_ ak]]
    ;; The leagues go with it. They are read through this account's credentials
    ;; and nothing else can refresh them, so leaving them behind would leave a
    ;; board naming rosters nobody can re-sync.
    (let [gone   (into #{} (comp (filter (fn [[_ e]] (= ak (:account-key e)))) (map key))
                       (:leagues db))
          db'    (-> db
                     (update :accounts dissoc ak)
                     (update :league-choices dissoc ak)
                     (update :league-choices-error dissoc ak)
                     (update :leagues #(apply dissoc % gone)))
          moved? (contains? gone (:active-league db))
          next-k (when moved? (first (sort (keys (:leagues db')))))]
      (if-not moved?
        {:db db'}
        {:db (cond-> (assoc db'
                      :active-league nil
                      :waivers nil
                      :compare []
                      ;; With no league left to activate nothing else drops what
                      ;; was asked about the one that went, or the replies in flight.
                      :waiver-seq (inc (:waiver-seq db 0))
                      :matchup nil
                      :matchup-pick nil
                      :matchup-status nil
                      :matchup-seq (inc (:matchup-seq db 0))
                      :sensei-messages []
                      :sensei-busy? false
                      :sensei-seq (inc (:sensei-seq db 0)))
               next-k (activate next-k))
         :fx (cond-> [[:http-stream-abort :sensei]]
               next-k (into [[:dispatch [:recompute]] [:dispatch [:fetch-waivers]]]))}))))

(defn choose-league
  "Store this league under its account, make it active, and go ask both
  questions about it: who is rostered, and what the rules are."
  [db ak provider league league-id]
  (let [k     (db/league-key provider league-id)
        ;; What we knew wins over the seed — a re-chosen league keeps its team
        ;; and rules — but the picker's name and season are freshest.
        entry (merge {:provider provider :league-id league-id
                      :account-key ak :config (:config db)}
                     (get (:leagues db) k)
                     (select-keys league [:name :season])
                     {:account-key ak})
        req   {:provider provider :league-id league-id}]
    ;; Sync is who is rostered, import is the rules; `:recompute` because until
    ;; the import answers this league seeds the previous one's config.
    {:db (-> db (assoc-in [:leagues k] entry) (activate k))
     :fx [[:http-stream-abort :sensei]
          [:dispatch [:sync-league req]]
          [:dispatch [:import-league req]]
          [:dispatch [:recompute]]]}))

(rf/reg-event-fx :league-choose [persist]
  (fn [{:keys [db]} [_ ak league]]
    ;; Takes the picker's league map or a bare typed id. The map carries a name
    ;; and season the sync supplies only on reply, and the switcher wants both.
    (let [league    (if (map? league) league {:league-id league})
          league-id (str (:league-id league))
          provider  (or (:provider league) (get-in db [:accounts ak :provider]))]
      (if-not provider
        ;; `db/league-key` calls `name` on the provider, and `(name nil)` throws
        ;; in ClojureScript — killing the event rather than reporting anything.
        {:db (assoc db :waiver-status "Connect an account before adding a league.")}
        (choose-league db ak provider league league-id)))))

(rf/reg-event-db :league-sync-failed [persist]
  (fn [db [_ k err status]]
    ;; A 401 is not an outage, it is an instruction: the host refused the
    ;; credentials and the card must offer a reconnect rather than a retry.
    (cond-> (assoc db
                   :waiver-status (str "League sync failed: " err)
                   ;; On the button that started it, so a re-sync from My Team
                   ;; or the season League tab is not silently month-old.
                   :sync-status (str "Sync failed: " err)
                   :sync-error true)
      ;; A matchup on a never-synced league waits for this sync, so it is the
      ;; one place that can say why the board never arrived.
      (= k (:active-league db)) (assoc :matchup-status (str "League sync failed: " err))
      (= 401 status) (mark-stale k true))))

(defn- waiver-request
  "The body of an /api/waivers call. `roster-size` is what the manager's league
  actually gives each team — the waiver board needs it to know whether a claim
  costs a drop, and `db/roster-template` is already the one place that expands a
  roster config into seats."
  [db]
  ;; Both halves come off the *active* league entry, so the payload the server
  ;; sees is unchanged and `rankings.waiver` knows nothing about a leagues map.
  (let [lg (db/active-league db)]
    {:scoring            (get-in db [:config :scoring])
     :num-teams          (get-in db [:config :num-teams])
     :replacement-config (db/replacement-config (get-in db [:config :roster]))
     :league             (:sync lg)
     :my-roster-id       (:my-roster-id lg)
     ;; The whole roster config, not `db/replacement-config` — that drops K and
     ;; DST, which fill starting slots. See `waiver/with-lineup-upgrade`.
     :roster             (get-in db [:config :roster])
     :roster-size        (count (db/roster-template (get-in db [:config :roster])))
     :include-rostered?  (boolean (:waiver-show-rostered? db))}))

;; Free agents only, or every rostered player too. Turning it on asks the board
;; again: the rostered rows are priced server-side and only sent on request.
;; Turning it off asks for nothing, since `:waiver-players` already drops them,
;; but it takes with them what only they could be holding: the Owner sort, and a
;; compare slot whose row is gone.
(rf/reg-event-fx :set-waiver-show-rostered [persist]
  (fn [{:keys [db]} [_ show?]]
    (if show?
      {:db       (assoc db :waiver-show-rostered? true)
       :dispatch [:fetch-waivers]}
      (let [held? (into #{} (comp (filter :owner) (map :player-id))
                        (get-in db [:waivers :players]))]
        {:db (cond-> (assoc db :waiver-show-rostered? false)
               (= :owner (get-in db [:waiver-sort :key]))
               (assoc :waiver-sort (:waiver-sort (db/default-db)))
               (seq (:compare db))
               (update :compare (fn [ids] (vec (remove held? ids)))))}))))

(rf/reg-event-fx :fetch-waivers
  (fn [{:keys [db]} _]
    ;; Stamped exactly as :recompute is — see the ns docstring. Worse symptom
    ;; here: a stale board says a player you just claimed is still free.
    (let [n (inc (:waiver-seq db 0))]
      {:db   (assoc db :waiver-seq n :waiver-status "Loading waiver board…")
       :http {:method :post :url "/api/waivers"
              :body (waiver-request db)
              :on-success [:waivers-loaded n]
              :on-failure [:waivers-failed n]}})))

(rf/reg-event-db :waivers-loaded
  (fn [db [_ n resp]]
    (if-not (= n (:waiver-seq db))
      db
      ;; Stamped with whether it was asked for the rostered rows, which the
      ;; board needs to tell an empty All players view from one still waiting
      ;; on its reply.
      (assoc db :waivers (assoc resp :rostered-included? (boolean (:waiver-show-rostered? db)))
             :waiver-status nil))))

(rf/reg-event-db :waivers-failed
  (fn [db [_ n err]]
    ;; Leave :waivers alone — the previous board is stale but readable, which
    ;; beats blanking it. Same call as :recompute-failed makes, and the same
    ;; seq guard: a league you left must not name its failure under this one.
    (if-not (= n (:waiver-seq db))
      db
      (assoc db :waiver-status (str "Waiver board failed: " err)))))


(defn- matchup-request
  "The body of an /api/matchup call.

  Unlike the waiver board this one takes a *live* fetch server-side, so it
  carries what a sync carries — whose scoreboard, which season, and the league's
  own credentials (`league-request`); an ESPN scoreboard cannot be read without
  them. Everything else is the same active-league copy the waiver request uses."
  [db]
  (let [lg (db/active-league db)]
    (merge
     (league-request db (select-keys lg [:provider :league-id]))
     {:scoring   (get-in db [:config :scoring])
     :league    (:sync lg)
     :roster    (get-in db [:config :roster])
     :my-roster-id (:my-roster-id lg)})))

(rf/reg-event-fx :fetch-matchup
  (fn [{:keys [db]} _]
    (let [lg (db/active-league db)]
      (cond
        (not (and (:provider lg) (:league-id lg)))
        {:db (assoc db :matchup-status "No league connected — nothing to look up.")}

        (not (providers/matchups? (:provider lg)))
        {:db (assoc db :matchup-status (str "No matchup board for "
                                            (providers/label (:provider lg))
                                            " leagues yet."))}

        ;; Asked with no rosters, every team comes back empty — a scoreboard
        ;; of blank lineups rather than a reason.
        (nil? (:sync lg))
        {:db (assoc db :matchup-status
                    "This league's rosters haven't been fetched — Re-sync to load them.")}

        ;; Stamped like the other two boards, and the worst race of the three
        ;; to lose: a stale scoreboard nothing on screen contradicts.
        :else
        (let [n (inc (:matchup-seq db 0))]
          {:db   (assoc db :matchup-seq n :matchup-status "Loading this week's matchup…")
           :http {:method :post :url "/api/matchup"
                  :body (matchup-request db)
                  :on-success [:matchup-loaded n]
                  :on-failure [:matchup-failed n]}})))))

(rf/reg-event-db :matchup-loaded
  (fn [db [_ n resp]]
    (if-not (= n (:matchup-seq db))
      db
      (assoc db :matchup resp :matchup-status nil))))

(rf/reg-event-db :matchup-failed
  (fn [db [_ n err]]
    ;; The previous board stays, as `:waivers-failed` does: a scoreboard a few
    ;; minutes old still answers who is winning.
    (if-not (= n (:matchup-seq db))
      db
      (assoc db :matchup-status (str "Matchup failed: " err)))))

(rf/reg-event-db :toggle-lineup-view
  ;; Per team, so each side of the matchup can show its set or best lineup on
  ;; its own. Which basis the best one is drawn by is the view's to resolve.
  (fn [db [_ roster-id]]
    (update-in db [:lineup-view roster-id] #(if (= % :best) :set :best))))

(rf/reg-event-db :set-matchup-pick
  ;; No refetch: every team came back in one reply. See `matchup-board`.
  ;; A different game is different teams, so each side opens on its set lineup.
  (fn [db [_ roster-id]] (assoc db :matchup-pick roster-id :lineup-view {})))

(rf/reg-event-db :set-waiver-sort
  (fn [db [_ k]]
    (update db :waiver-sort
            (fn [{:keys [key dir]}]
              (if (= key k)
                {:key k :dir (- dir)}
                ;; Ascending first where a lower number is better or the column
                ;; is text; everything else is points or dollars, best-first.
                {:key k :dir (if (#{:name :team :position :rank :ecr :bye :inj} k) 1 -1)})))))

(rf/reg-event-db :toggle-waiver-column [persist]
  (fn [db [_ k]]
    (update db :waiver-columns
            (fn [cols] (mapv #(if (= (:key %) k) (update % :visible? not) %) cols)))))

(rf/reg-event-db :move-waiver-column-onto [persist]
  (fn [db [_ from-k to-k]]
    (update db :waiver-columns db/move-column-onto from-k to-k)))

(rf/reg-event-db :reset-waiver-columns [persist]
  (fn [db _] (assoc db :waiver-columns (db/default-waiver-columns))))

;; ---- comparison ----

(rf/reg-event-db :compare-toggle
  (fn [db [_ id]]
    ;; Two slots, left then right; a third evicts the *older* rather than being
    ;; refused, so one player is held while the board is clicked through.
    (let [c (vec (:compare db))]
      (assoc db :compare
             (cond
               (some #{id} c)   (vec (remove #{id} c))
               (< (count c) 2)  (conj c id)
               :else            [(second c) id])))))

(rf/reg-event-db :compare-clear
  (fn [db _] (assoc db :compare [])))

;; ---- cache reset ----

(rf/reg-event-fx
 :reset-cache
 (fn [{:keys [db]} _]
   {:db   (assoc db :status "Resetting player cache…" :modal nil)
    :http {:method :post :url "/api/cache/reset"
           :on-success [:cache-reset-done]
           :on-failure [:load-failed]}}))

(rf/reg-event-fx
 :cache-reset-done
 (fn [_ _]
   {:fx [[:dispatch [:fetch-players true]]]}))

;; ---- Sensei's chat ----

(rf/reg-event-fx :fetch-sensei-status
  (fn [_ _]
    {:http {:method :get :url "/api/sensei/status"
            :on-success [:sensei-status-loaded]
            :on-failure [:sensei-status-failed]}}))

(rf/reg-event-db :sensei-status-loaded
  (fn [db [_ {:keys [enabled]}]] (assoc db :sensei-enabled? (boolean enabled))))

;; A server that cannot be asked has no chat to offer.
(rf/reg-event-db :sensei-status-failed
  (fn [db _] (assoc db :sensei-enabled? false)))

(rf/reg-event-db :sensei-toggle [persist]
  (fn [db _] (update db :sensei-open? not)))

;; Open is the column beside the board; folded is the bar above it.
(rf/reg-event-db :waiver-roster-toggle [persist]
  (fn [db _] (update db :waiver-roster-open? not)))

;; Not persisted: a drag fires this on every pointer move, and the write waits for
;; `:sensei-resize-end`.
(rf/reg-event-db :sensei-resize
  (fn [db [_ w]] (assoc db :sensei-width (sensei/clamp-width w))))

(rf/reg-event-db :sensei-resize-end [persist] (fn [db _] db))

(defn sensei-ask
  "The effects of putting `text` to Sensei with `db`'s conversation behind it, or
  none when it is blank or an answer is already on its way."
  [db text]
  (let [text (str/trim (str text))]
    (if (or (str/blank? text) (:sensei-busy? db))
      {}
      (let [n (inc (:sensei-seq db 0))]
        {:db (-> db
                 (assoc :sensei-seq n :sensei-busy? true)
                 (update :sensei-messages sensei/add-turn text))
         :http-stream {:id :sensei
                       :url "/api/sensei/chat"
                       :body (sensei/request-body (:sensei-messages db) text
                                                  (:active-league db))
                       :on-event [:sensei-event n]
                       :on-failure [:sensei-failed n]}}))))

(rf/reg-event-fx :sensei-send
  (fn [{:keys [db]} [_ text]] (sensei-ask db text)))

;; A stream that was stopped or outlived a league switch can still have an event
;; in flight; the sequence is what keeps it off the next answer.
(rf/reg-event-db :sensei-event
  (fn [db [_ n event]]
    (if (= n (:sensei-seq db))
      (cond-> (update db :sensei-messages sensei/apply-event event)
        (sensei/terminal? event) (assoc :sensei-busy? false))
      db)))

;; 403 and 404 mean the server will not chat with this browser, which the status
;; probe may not have known: the panel withdraws rather than offering it again.
(rf/reg-event-db :sensei-failed
  (fn [db [_ n message status]]
    (if (= n (:sensei-seq db))
      (cond-> (-> db
                  (update :sensei-messages sensei/fail :error message)
                  (assoc :sensei-busy? false))
        (contains? #{403 404} status) (assoc :sensei-enabled? false))
      db)))

(rf/reg-event-fx :sensei-stop
  (fn [{:keys [db]} _]
    {:db (-> db
             (update :sensei-messages sensei/fail :stopped nil)
             (assoc :sensei-busy? false)
             (update :sensei-seq inc))
     :http-stream-abort :sensei}))

(rf/reg-event-fx :sensei-clear
  (fn [{:keys [db]} _]
    {:db (assoc db :sensei-messages [] :sensei-busy? false
                :sensei-seq (inc (:sensei-seq db 0)))
     :http-stream-abort :sensei}))

;; Asks the newest question again, in place of the answer that failed.
(rf/reg-event-fx :sensei-retry
  (fn [{:keys [db]} _]
    (let [ms (:sensei-messages db)]
      (if (and (not (:sensei-busy? db)) (sensei/retryable? ms))
        (sensei-ask (assoc db :sensei-messages (vec (drop-last 2 ms)))
                    (sensei/last-question ms))
        {}))))
