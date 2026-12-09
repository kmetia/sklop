(ns kmet.sklop.core
  "The composition engine: rows, bundles, profiles, patches, cards and mounts.

   A composition layer over the kernel: data in, a mounted srce subtree out.
   It knows the row language (a row names a plugin source and carries config; a
   bundle is a reusable row list; a profile stacks bundles and patches) and the
   mount contract (`srce/plugin!`), not an application's source policy or
   table. A caller supplies the policy:

   - `:describe-source` turns a row into a card (`describe`, `describe-layer`),
     which is how a var source, an `:ext/…` id or a plain map is read without
     mounting it;
   - `:resolve-source` turns a row into the source `srce/plugin!` takes
     (`mount-rows!`);
   - `:timeout-ms` is the budget for a mount's asynchronous setups.

   The language is data only: `compose` never loads a plugin and never reads a
   process value. The caller supplies the table and the source policy."
  (:require [clojure.string :as str]
            [kmet.host.concurrent :as concurrent]
            [kmet.srce.core :as srce]))

(def ^:private patch-keys
  "The keys a patch entry may carry. `:name :inject :provide` are the card
   keys an insert/replace patch gains when the caller's describe policy
   describes it; the rest are the patch itself."
  #{:id :plugin :config :remove :after :before
    :name :inject :provide})

(defn layer?
  "True when X is a file-shaped composition layer: a map whose only keys are
   `:rows` and `:patch`, each a sequential collection of entries (either key
   may be absent). Internal layers may carry extra metadata such as `:lenient?`
   and `:path`; those are not part of a layer file."
  [x]
  (and (map? x)
       (every? #{:rows :patch} (keys x))
       (or (nil? (:rows x)) (sequential? (:rows x)))
       (or (nil? (:patch x)) (sequential? (:patch x)))))

(defn profile
  "The named PROFILE from TABLE; throws :kmet.sklop/unknown-profile."
  [table profile-name]
  (or (get (:profiles table) profile-name)
      (throw (ex-info (str "unknown profile: " (pr-str profile-name))
                      {:type :kmet.sklop/unknown-profile
                       :profile profile-name
                       :known (vec (sort (keys (:profiles table))))}))))

(defn- bundle-entry
  "Check one `:bundles` entry — `[:bundle/name layer?]` — and return its
   `[name layer]` pair."
  [entry]
  (if (and (vector? entry)
           (<= 1 (count entry) 2)
           (keyword? (first entry))
           (or (nil? (second entry)) (layer? (second entry))))
    [(first entry) (second entry)]
    (throw (ex-info (str "a :bundles entry is [:bundle/name layer?]: " (pr-str entry))
                    {:type :kmet.sklop/bad-bundle-entry :entry entry}))))

(defn bundle
  "The named BUNDLE-NAME from TABLE; throws :kmet.sklop/unknown-bundle. Public
   because a bundle has two mount points: a profile stacks it at the root, and
   a caller may mount it on one child ctx."
  [table bundle-name]
  (or (get (:bundles table) bundle-name)
      (throw (ex-info (str "unknown bundle: " (pr-str bundle-name))
                      {:type :kmet.sklop/unknown-bundle
                       :bundle bundle-name
                       :known (vec (sort (keys (:bundles table))))}))))

(defn layers
  "PROFILE-NAME's layers in application order: each bundle (followed by its
   per-stack extra layer, the `[:bundle/x {:rows … :patch …}]` second
   element), then the profile's own rows and patches."
  [table profile-name]
  (let [p (profile table profile-name)]
    (into []
          (concat
           (mapcat (fn [entry]
                     (let [[bundle-name extra] (bundle-entry entry)]
                       (cond-> [(bundle table bundle-name)]
                         (seq extra) (conj extra))))
                   (:bundles p))
           [(select-keys p [:rows :patch])]))))

(defn- deep-merge [a b]
  (if (and (map? a) (map? b))
    (merge-with deep-merge a b)
    b))

(defn- row-index [rows id]
  (first (keep-indexed (fn [i row] (when (= (:id row) id) i)) rows)))

(defn- unknown-row [id patch]
  (throw (ex-info (str "patch targets an unknown row: " (pr-str id))
                  {:type :kmet.sklop/unknown-row :id id :patch patch})))

(defn- bad-patch
  "Throw :kmet.sklop/bad-patch about PATCH, with the entry it rejected appended."
  [patch message]
  (throw (ex-info (str message ": " (pr-str patch))
                  {:type :kmet.sklop/bad-patch :patch patch})))

(defn- check-patch-shape!
  "Throw :kmet.sklop/bad-patch for the shape problems that do not depend on a
   source card, so a caller's describe policy is not run for a bad entry."
  [patch]
  (when-not (map? patch)
    (bad-patch patch "a patch entry must be a map"))
  (when-let [bad (seq (remove patch-keys (keys patch)))]
    (bad-patch patch (str "unknown patch keys " (vec bad))))
  (when (and (contains? patch :plugin) (not (:plugin patch)))
    (bad-patch patch "a :plugin patch needs a source"))
  (when (and (contains? patch :config) (nil? (:config patch)))
    (bad-patch patch "a :config patch cannot be nil"))
  (when (and (:after patch) (:before patch))
    (bad-patch patch "a patch insert takes :after or :before, not both"))
  (when (:remove patch)
    (when (contains? patch :config)
      (bad-patch patch "a :remove patch cannot also set :config"))
    (when (contains? patch :plugin)
      (bad-patch patch "a :remove patch cannot also set :plugin"))
    (when (or (:after patch) (:before patch))
      (bad-patch patch "a :remove patch takes no :after/:before"))
    (when-let [extra (seq (filter #(contains? patch %) [:name :inject :provide]))]
      (bad-patch patch (str "a :remove patch cannot set " (vec extra)))))
  (when (and (not (:remove patch))
             (or (:after patch) (:before patch))
             (not (:plugin patch)))
    (bad-patch patch "a patch with :after/:before needs a :plugin source"))
  patch)

(defn- check-patch!
  "Throw :kmet.sklop/bad-patch unless PATCH is a well-formed patch entry."
  [patch]
  (check-patch-shape! patch)
  (when (nil? (:id patch))
    (bad-patch patch "a patch entry needs an :id"))
  (when-not (or (contains? patch :config) (:plugin patch) (:remove patch))
    (bad-patch patch "a patch entry changes nothing"))
  patch)

(defn- patched-row
  "The row a source/config patch produces: a source patch replaces the card
   (the patch arrives already described), a config patch deep-merges it."
  [row patch]
  (let [row (if (:plugin patch)
              (merge (dissoc row :plugin :name :inject :provide)
                     (select-keys patch [:plugin :name :inject :provide]))
              row)]
    (if (contains? patch :config)
      (update row :config #(deep-merge (or % {}) (:config patch)))
      row)))

(defn- insert-at
  "The index PATCH inserts at among ROWS, or nil when its :after/:before
   anchor is absent. An anchor-less insert appends."
  [rows patch]
  (if-let [anchor (or (:after patch) (:before patch))]
    (when-let [i (row-index rows anchor)]
      (if (:before patch) i (inc i)))
    (count rows)))

(defn- insert-row
  "Insert PATCH (a row with an explicit or defaulted :id) among ROWS at AT."
  [rows at patch]
  (vec (concat (subvec rows 0 at)
               [(dissoc patch :after :before :remove)]
               (subvec rows at))))

(defn- unknown-or-dropped
  "Strict composition: raise :kmet.sklop/unknown-row naming MISSING. A LAYER
   flagged `:lenient?` instead records the patch in STATE's `:dropped` —
   `{:missing missing :patch patch :path (:path layer)}` — and continues."
  [state layer missing patch]
  (if (:lenient? layer)
    (update state :dropped conj {:missing missing :patch patch :path (:path layer)})
    (unknown-row missing patch)))

(defn- ensure-unique-ids!
  "Throw :kmet.sklop/duplicate-row when ROWS repeats an :id."
  [rows]
  (let [dupes (->> rows
                   (keep :id)
                   frequencies
                   (filter (fn [[_ n]] (> n 1)))
                   (map key)
                   sort)]
    (when (seq dupes)
      (throw (ex-info (str "duplicate row ids: " (pr-str (vec dupes)))
                      {:type :kmet.sklop/duplicate-row :ids (vec dupes)})))))

(defn- apply-patch
  "Apply PATCH of LAYER to STATE (`{:rows [...] :removed #{ids} :dropped
   [...]}`) and return the new state. Removing an id that an earlier patch
   removed is a no-op, so a project layer's disable of a row a global layer
   already disabled does not dangle; removing an id that was never there is an
   error unless LAYER is lenient."
  [state layer patch]
  (let [rows (:rows state)
        removed (:removed state)
        patch (check-patch! patch)
        id (:id patch)
        idx (row-index rows id)]
    (cond
      (:remove patch)
      (cond
        idx (-> state
                (assoc :rows (vec (concat (subvec rows 0 idx) (subvec rows (inc idx)))))
                (update :removed conj id))
        (contains? removed id) state
        :else (unknown-or-dropped state layer id patch))

      idx (do (when (or (:after patch) (:before patch))
                (bad-patch patch "a patch on an existing row takes no :after/:before"))
              (-> state
                  (assoc :rows (assoc rows idx (patched-row (nth rows idx) patch)))
                  (update :removed disj id)))

      (:plugin patch)
      (if-let [at (insert-at rows patch)]
        (-> state
            (assoc :rows (insert-row rows at patch))
            (update :removed disj id))
        (unknown-or-dropped state layer (or (:after patch) (:before patch)) patch))

      ;; a config overlay on a row an earlier patch removed has nothing to
      ;; apply; a never-present id is a typo (dropped when the layer is
      ;; lenient)
      (contains? removed id) state
      :else (unknown-or-dropped state layer id patch))))

(defn compose
  "Apply LAYERS in order to an empty composition → `{:rows [row …] :patches
   n :dropped [entry …]}`. Every row must carry an `:id` (a card's, resolved
   by the caller's describe policy); duplicate ids across stacked bundles are
   an error. A patch targeting an id an earlier patch removed is a no-op
   (remove or config), so a project layer's disable of a globally disabled row
   does not dangle; an id that was never there is an error.

   A layer flagged `:lenient? true` — an ambient user layer — drops a patch
   that names, or anchors on, a row that was never present instead of raising,
   and records it in `:dropped` as `{:missing missing :patch patch :path p}`
   (MISSING the absent row id, PATH the layer's own `:path`) so the entry can
   warn. Strict layers raise."
  [layers]
  (let [composed (reduce (fn [state layer]
                           (let [rows (into (:rows state) (:rows layer))]
                             (ensure-unique-ids! rows)
                             (reduce (fn [state patch] (apply-patch state layer patch))
                                     {:rows rows
                                      :removed (:removed state)
                                      :dropped (:dropped state)}
                                     (:patch layer))))
                         {:rows [] :removed #{} :dropped []}
                         layers)
        rows (:rows composed)
        patches (transduce (map #(count (:patch %))) + layers)
        missing (seq (remove :id rows))]
    (when missing
      (throw (ex-info "composed rows must carry an :id"
                      {:type :kmet.sklop/row-without-id :rows (vec missing)})))
    {:rows rows :patches patches :dropped (:dropped composed)}))

(defn- pad [s width] (format (str "%-" width "s") s))

(defn- render-row
  "One row line: id and source aligned, then the card (name when it differs,
   inject, provide, config)."
  [id-w src-w {:keys [id plugin name inject provide config]}]
  (let [head (str (pad (pr-str id) id-w) "  " (pad (pr-str plugin) src-w) "  ")]
    (str head
         (when (and name (not= name id)) (str "name=" (pr-str name) " "))
         "inject=" (pr-str (into (sorted-map) (or inject {})))
         " provide=" (pr-str (vec (sort-by str (or provide []))))
         " config=" (pr-str (or config {})))))

(defn render
  "The human-readable composition text: a header naming PROFILE-NAME with row
   and patch counts, then one line per row with ids and sources aligned and the
   card's inject/provide/config after them."
  [profile-name {:keys [rows patches]}]
  (let [id-w (reduce max 0 (map (comp count pr-str :id) rows))
        src-w (reduce max 0 (map (comp count pr-str :plugin) rows))]
    (str (str/join \newline
                   (cons (str "profile " (pr-str profile-name)
                              " rows=" (count rows)
                              " patches=" (or patches 0))
                         (map (partial render-row id-w src-w) rows)))
         \newline)))

;; ── cards ─────────────────────────────────────────────────────────────────

(defn- bad-row [row message]
  (throw (ex-info message {:type :kmet.sklop/bad-row :row row})))

(defn describe
  "The card for ROW: the row plus :id, :name, :inject and :provide.
   DESCRIBE-SOURCE is the caller's source policy: it receives ROW and returns
   the source's card (`{:name :inject :provide}`, plus :id when the policy has
   one). A row without a :plugin, or a source that does not describe as a
   card, is `:kmet.sklop/bad-row`."
  [row {:keys [describe-source]}]
  (when-not (fn? describe-source)
    (bad-row row "a card needs a :describe-source fn"))
  (when-not (:plugin row)
    (bad-row row (str "a row needs a :plugin source, got " (pr-str row))))
  (let [card (describe-source row)]
    (when-not (and (map? card) (keyword? (:name card)))
      (bad-row row (str "source " (pr-str (:plugin row))
                        " did not describe as a plugin card")))
    (let [described (merge card row)]
      (when-not (keyword? (:name described))
        (bad-row row (str "a card's :name must be a keyword, got "
                          (pr-str (:name described)))))
      (-> described
          (update :id #(or % (:id card) (:name card)))
          (update :inject srce/normalize-inject)
          (update :provide #(or % []))))))

(defn- describe-patch
  "Validate PATCH's shape before a source policy runs; describe it when it
   carries a plugin source, then apply the complete patch check."
  [patch opts]
  (check-patch-shape! patch)
  (-> (if (:plugin patch)
        (describe patch opts)
        patch)
      check-patch!))

(defn describe-layer
  "Describe LAYER's rows and its insert/replace patches through DESCRIBE-SOURCE;
   config-only and remove patches pass through. Invalid patch entries fail
   before DESCRIBE-SOURCE is called."
  [layer {:keys [describe-source]}]
  (let [opts {:describe-source describe-source}]
    (cond-> layer
      (:rows layer) (update :rows #(mapv (fn [row] (describe row opts)) %))
      (:patch layer) (update :patch #(mapv (fn [patch] (describe-patch patch opts)) %)))))

;; ── mounts ────────────────────────────────────────────────────────────────

(defn- setups-before
  "The `uid -> setup` of every mounted fiber before a mount, so the wait counts
   only setups introduced or replaced by this mount."
  [ctx]
  (into {} (map (juxt :uid :setup)) (srce/fibers ctx)))

(defn- pending-setups
  "The setup handles in flight under CTX that are new or changed since BEFORE."
  [ctx before]
  (into []
        (keep (fn [{:keys [uid setup]}]
                (when (and setup
                           (not (identical? setup (get before uid ::none))))
                  setup)))
        (srce/fibers ctx)))

(defn- await-setups!
  "Wait for asynchronous setups introduced or replaced by this mount and
   re-settle, so the caller sees decided fibers. TIMEOUT-MS is the caller's
   budget for the whole wait, spent in monotonic slices. A setup that has not
   settled by the deadline is left as it is: the fiber is still :starting and
   `inactive-rows` names it. A round whose handles are unchanged after settle
   stops, so a stuck setup cannot respin until the deadline."
  [ctx {:keys [timeout-ms before]}]
  (let [deadline (+ (concurrent/monotonic-ms) timeout-ms)]
    (loop [previous #{}]
      (let [handles (pending-setups ctx before)
            current (set handles)]
        (when (seq handles)
          (let [expired (concurrent/await-all
                         handles
                         (max 0 (- deadline (concurrent/monotonic-ms))))]
            (srce/settle! ctx)
            (when (and (empty? expired)
                       (not= current previous)
                       (< (concurrent/monotonic-ms) deadline))
              (recur current)))))))
  nil)

(defn- dispose-mounted!
  "Unwind FIBERS in reverse mount order, then any other new fiber under CTX
   that escaped a throwing mount; each with its child fibers."
  [ctx fibers before-uids]
  (doseq [fiber (rseq fibers)]
    (srce/dispose-subtree! (:ctx (srce/fiber-info fiber))))
  (doseq [{fiber-ctx :ctx}
          (->> (srce/fibers ctx)
               (filter (fn [{:keys [uid] fiber-ctx :ctx}]
                         (and (not (contains? before-uids uid))
                              (srce/inside? fiber-ctx ctx))))
               reverse)]
    (srce/dispose-subtree! fiber-ctx)))

(defn mount-rows!
  "Mount ROWS under CTX and return one fiber per row, in composition order —
   mounted, settled, and with any asynchronous setup awaited against
   TIMEOUT-MS. RESOLVE-SOURCE is the caller's source policy: it receives ROW
   and returns what `srce/plugin!` takes (a var, a plugin map, or a keyword a
   resolver understands); the row's :config is passed as is. If a row throws
   while mounting, every row already mounted by this call is unwound before
   the error escapes. A fiber that is not :active is not an error here;
   `inactive-rows` reports it for the caller's policy."
  [ctx rows {:keys [resolve-source timeout-ms]}]
  (when-not (fn? resolve-source)
    (throw (ex-info "mount-rows! needs a :resolve-source fn"
                    {:type :kmet.sklop/bad-mount :rows (count rows)})))
  (when-not (number? timeout-ms)
    (throw (ex-info "mount-rows! needs a :timeout-ms"
                    {:type :kmet.sklop/bad-mount :rows (count rows)})))
  (let [before (setups-before ctx)
        before-uids (set (keys before))
        mounted (volatile! [])]
    (try
      (let [fibers (mapv (fn [row]
                           (let [fiber (srce/plugin! ctx
                                                     (resolve-source row)
                                                     (:config row))]
                             (vswap! mounted conj fiber)
                             fiber))
                         rows)]
        (srce/settle! ctx)
        (await-setups! ctx {:timeout-ms timeout-ms :before before})
        fibers)
      (catch Throwable t
        (dispose-mounted! ctx @mounted before-uids)
        (throw t)))))

(defn inactive-rows
  "ROWS whose fiber is not :active after the mounts settled, as plain data:
   what a failed mount is reported in terms of."
  [rows fibers]
  (when-not (= (count rows) (count fibers))
    (throw (ex-info "inactive-rows needs one fiber per row"
                    {:type :kmet.sklop/bad-mount
                     :rows (count rows) :fibers (count fibers)})))
  (into []
        (keep (fn [[row fiber]]
                (let [{:keys [state error waiting-for]} (srce/fiber-info fiber)]
                  (when-not (= :active state)
                    {:id (:id row) :state state :error error
                     :waiting-for (vec (sort waiting-for))}))))
        (map vector rows fibers)))
