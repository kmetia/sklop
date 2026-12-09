(ns kmet.sklop.test-core
  "kmet.sklop.core — the composition model: bundle stacking, patch by row id,
   config deep-merge, insert/remove, the errors a bad layer must raise, the
   --dump-config rendering, and a mount with a caller-supplied source policy."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [kmet.host.concurrent :as concurrent]
            [kmet.sklop.core :as sklop]
            [kmet.srce.core :as srce]))

;; Rows arrive described (the caller's describe policy fills :id/:name from
;; the source); these fixtures are already cards.
(def read-row
  {:id :tool/read :plugin 'sklop.test/read :name :tool/read
   :inject {} :provide [] :config {}})

(def write-row
  {:id :tool/write :plugin 'sklop.test/write :name :tool/write
   :inject {} :provide [] :config {}})

(def bash-row
  {:id :tool/bash :plugin 'sklop.test/bash :name :tool/bash
   :inject {:tools nil} :provide [:tool/bash]
   :config {:shell {:args ["-c"]}}})

(defn- error-type
  "The :type of the exception F throws, or nil."
  [f]
  (try (f) nil (catch Exception e (:type (ex-data e)))))

(defn- ids [composed]
  (mapv :id (:rows composed)))

(deftest layers-apply-in-order
  (let [table {:bundles {:bundle/a {:rows [read-row]}
                         :bundle/b {:rows [write-row]}}
               :profiles {:p {:bundles [[:bundle/a {}] [:bundle/b {}]]
                              :rows [bash-row]
                              :patch []}}}
        layers (sklop/layers table :p)]
    (is (= 3 (count layers)) "one layer per bundle, then the profile's own")
    (is (= [:tool/read :tool/write :tool/bash]
           (ids (sklop/compose layers)))
        "bundles in stack order, profile rows last")))

(deftest patch-merges-config-by-row-id
  (let [composed (sklop/compose
                  [{:rows [bash-row]}
                   {:patch [{:id :tool/bash
                             :config {:shell {:env {"A" "1"}} :timeout 100}}]}])]
    (is (= {:shell {:args ["-c"] :env {"A" "1"}} :timeout 100}
           (:config (first (:rows composed))))
        "config values deep-merge; the row is otherwise untouched")
    (is (= 1 (:patches composed)))))

(deftest patch-removes-a-row
  (is (= [:tool/read]
         (ids (sklop/compose [{:rows [read-row write-row]}
                              {:patch [{:id :tool/write :remove true}]}])))))

(deftest patch-inserts-by-anchor
  (testing "an unknown id with a :plugin inserts"
    (is (= [:tool/read :tool/ls :tool/write]
           (ids (sklop/compose [{:rows [read-row write-row]}
                                {:patch [{:id :tool/ls :plugin 'sklop.test/ls
                                          :after :tool/read}]}]))))
    (is (= [:tool/ls :tool/read]
           (ids (sklop/compose [{:rows [read-row]}
                                {:patch [{:id :tool/ls :plugin 'sklop.test/ls
                                          :before :tool/read}]}]))))
    (is (= [:tool/read :tool/ls]
           (ids (sklop/compose [{:rows [read-row]}
                                {:patch [{:id :tool/ls :plugin 'sklop.test/ls}]}]))))))

(deftest an-insert-patch-strips-the-remove-flag
  (is (= {:id :x :plugin :a}
         (first (:rows (sklop/compose
                        [{:patch [{:id :x :plugin :a :remove false}]}]))))))

(deftest patch-replaces-a-source
  (let [row (first (:rows (sklop/compose
                           [{:rows [read-row]}
                            {:patch [{:id :tool/read :plugin 'sklop.test/read2
                                      :name :tool/read2}]}])))]
    (is (= 'sklop.test/read2 (:plugin row)))
    (is (= :tool/read2 (:name row)))))

(deftest replacing-a-source-replaces-its-card
  (let [card (fn [row]
               (if (= :new (:plugin row))
                 {:name :new}
                 {:name :old :inject [:tools] :provide [:old]}))
        described (mapv #(sklop/describe-layer % {:describe-source card})
                        [{:rows [{:id :x :plugin :old :config {:keep true}}]}
                         {:patch [{:id :x :plugin :new :config {:added true}}]}])
        row (first (:rows (sklop/compose described)))]
    (is (= :new (:plugin row)))
    (is (= :new (:name row)))
    (is (= {} (:inject row)) "the new card's inject replaces the old one")
    (is (= [] (:provide row)) "an undeclared provide clears the old one")
    (is (= {:keep true :added true} (:config row))
        "a source patch still deep-merges config")))

(deftest removing-an-already-removed-row-is-a-no-op
  (let [row {:id :tool/read :plugin 'sklop.test/read}
        composed (sklop/compose
                  [{:rows [row] :patch [{:id :tool/read :remove true}]}
                   {:patch [{:id :tool/read :remove true}]}])]
    (is (empty? (:rows composed)))
    (is (= 2 (:patches composed))))
  (testing "a config overlay on a removed row is a no-op"
    (let [composed (sklop/compose
                    [{:rows [{:id :tool/read :plugin 'sklop.test/read}]
                      :patch [{:id :tool/read :remove true}]}
                     {:patch [{:id :tool/read :config {:x 1}}]}])]
      (is (empty? (:rows composed)))))
  (testing "an id that was never there is still an error"
    (is (= :kmet.sklop/unknown-row
           (error-type #(sklop/compose
                         [{:patch [{:id :tool/nope :remove true}]}]))))))

(deftest layer-predicate
  (is (sklop/layer? {}) "both keys may be absent")
  (is (sklop/layer? {:rows [] :patch []}))
  (is (sklop/layer? {:rows (list {:id :tool/read :plugin 'sklop.test/read})})
      "a sequential collection is a layer, as the run reads it")
  (is (not (sklop/layer? {:rows [] :patch [] :schema 1}))
      "an extra top-level key is not a layer")
  (is (not (sklop/layer? {:rows 42})))
  (is (not (sklop/layer? [{:id :tool/read :plugin 'sklop.test/read}]))))

(deftest lenient-layers-drop-unknown-row-patches
  (testing "a stale remove/config patch is dropped and reported, not raised"
    (let [composed (sklop/compose
                    [{:rows [read-row]}
                     {:lenient? true :path "project/patch.edn"
                      :patch [{:id :tool/run_code :remove true}
                              {:id :tool/nope :config {:a 1}}]}])]
      (is (= [:tool/read] (ids composed)))
      (is (= [{:missing :tool/run_code
               :patch {:id :tool/run_code :remove true} :path "project/patch.edn"}
              {:missing :tool/nope
               :patch {:id :tool/nope :config {:a 1}} :path "project/patch.edn"}]
             (:dropped composed)))))
  (testing "an unknown insert anchor is dropped too"
    (let [composed (sklop/compose
                    [{:lenient? true :path "project/patch.edn"
                      :patch [{:id :tool/ls :plugin 'sklop.test/ls :after :tool/nope}]}])]
      (is (empty? (:rows composed)))
      (is (= [{:missing :tool/nope
               :patch {:id :tool/ls :plugin 'sklop.test/ls :after :tool/nope}
               :path "project/patch.edn"}]
             (:dropped composed)))))
  (testing "a strict layer keeps raising"
    (is (= :kmet.sklop/unknown-row
           (error-type #(sklop/compose
                         [{:patch [{:id :tool/nope :remove true}]}]))))))

(deftest bad-patches-throw
  (testing "an unknown row targeted by a config-only patch"
    (is (= :kmet.sklop/unknown-row
           (error-type #(sklop/compose
                         [{:patch [{:id :tool/nope :config {}}]}])))))
  (testing "an unknown insert anchor"
    (is (= :kmet.sklop/unknown-row
           (error-type #(sklop/compose
                         [{:patch [{:id :tool/ls :plugin 'x/y :after :tool/nope}]}])))))
  (testing "a no-op patch"
    (is (= :kmet.sklop/bad-patch
           (error-type #(sklop/compose [{:patch [{:id :tool/read}]}])))))
  (testing "an unknown patch key"
    (is (= :kmet.sklop/bad-patch
           (error-type #(sklop/compose
                         [{:patch [{:id :tool/read :config {} :nope 1}]}])))))
  (testing "removing a row and changing its config at once"
    (is (= :kmet.sklop/bad-patch
           (error-type #(sklop/compose
                         [{:patch [{:id :tool/read :remove true :config {}}]}])))))
  (testing "after and before together"
    (is (= :kmet.sklop/bad-patch
           (error-type #(sklop/compose
                         [{:patch [{:id :tool/ls :plugin 'x/y
                                    :after :tool/read :before :tool/write}]}])))))
  (testing "an anchor on a patch that replaces an existing row"
    (is (= :kmet.sklop/bad-patch
           (error-type #(sklop/compose
                         [{:rows [read-row]}
                          {:patch [{:id :tool/read :config {:a 1}
                                    :after :tool/write}]}])))))
  (testing "removing a row and replacing its source at once"
    (is (= :kmet.sklop/bad-patch
           (error-type #(sklop/compose
                         [{:patch [{:id :tool/read :remove true
                                    :plugin 'x/y}]}])))))
  (testing "a patch that names a nil plugin or config"
    (is (= :kmet.sklop/bad-patch
           (error-type #(sklop/compose [{:patch [{:id :x :plugin nil}]}]))))
    (is (= :kmet.sklop/bad-patch
           (error-type #(sklop/compose
                         [{:patch [{:id :x :plugin :y :config nil}]}])))))
  (testing "a patch entry with a nil :id"
    (is (= :kmet.sklop/bad-patch
           (error-type #(sklop/compose [{:patch [{:id nil :plugin :y}]}]))))))

(deftest remove-patches-take-only-an-id
  (doseq [patch [{:id :x :remove true :after :y}
                 {:id :x :remove true :before :y}
                 {:id :x :remove true :name :foo}
                 {:id :x :remove true :inject {}}
                 {:id :x :remove true :provide [:x]}]]
    (is (= :kmet.sklop/bad-patch
           (error-type #(sklop/compose
                         [{:rows [{:id :x :plugin :a}]
                           :patch [patch]}])))
        (pr-str patch))))

(deftest anchors-need-a-plugin
  (is (= :kmet.sklop/bad-patch
         (error-type #(sklop/compose
                       [{:patch [{:id :tool/ls :config {:x 1}
                                  :after :tool/read}]}])))
      "a config patch cannot carry an insertion anchor"))

(deftest composition-errors-throw
  (testing "duplicate ids across stacked bundles"
    (is (= :kmet.sklop/duplicate-row
           (error-type #(sklop/compose [{:rows [read-row]}
                                        {:rows [read-row]}])))))
  (testing "a duplicate is not hidden by a patch that removes one"
    (is (= :kmet.sklop/duplicate-row
           (error-type #(sklop/compose
                         [{:rows [read-row read-row]}
                          {:patch [{:id :tool/read :remove true}]}])))))
  (testing "a row without an id"
    (is (= :kmet.sklop/row-without-id
           (error-type #(sklop/compose [{:rows [{:plugin 'x/y}]}]))))))

(deftest layers-name-errors
  (is (= :kmet.sklop/unknown-profile
         (error-type #(sklop/layers {:profiles {}} :nope))))
  (is (= :kmet.sklop/unknown-bundle
         (error-type #(sklop/layers {:bundles {}
                                     :profiles {:p {:bundles [[:nope {}]]}}}
                                    :p))))
  (is (= :kmet.sklop/bad-bundle-entry
         (error-type #(sklop/layers {:bundles {:bundle/a {:rows []}}
                                     :profiles {:p {:bundles [:bundle/a]}}}
                                    :p)))
      "a bundle entry is [:bundle/name layer?], not a bare keyword")
  (is (= :kmet.sklop/bad-bundle-entry
         (error-type #(sklop/layers {:bundles {:bundle/a {:rows []}}
                                     :profiles {:p {:bundles [[:bundle/a
                                                               {:rows [] :typo 1}]]}}}
                                    :p)))
      "a bundle's extra layer must be a layer map"))

(deftest a-bundle-stack-can-patch-its-bundle
  (testing "the [:bundle/x extra] second element is a layer applied right after"
    (is (= {:shell {:args ["-c"]} :timeout 5}
           (:config (first (:rows
                            (sklop/compose
                             (sklop/layers
                              {:bundles {:bundle/a {:rows [bash-row]}}
                               :profiles {:p {:bundles [[:bundle/a
                                                         {:patch [{:id :tool/bash
                                                                   :config {:timeout 5}}]}]]}}}
                              :p)))))))))

(deftest render-prints-the-composition
  (let [text (sklop/render :tui
                           {:rows [bash-row
                                   {:id :ext/grep-tool :plugin :ext/grep-tool
                                    :name :ext/grep-tool}]
                            :patches 2})]
    (is (str/starts-with? text "profile :tui rows=2 patches=2\n"))
    (is (str/includes? text ":tool/bash"))
    (is (str/includes? text "sklop.test/bash"))
    (is (str/includes? text "inject={:tools nil} provide=[:tool/bash] config={:shell {:args [\"-c\"]}}"))
    (is (str/includes? text ":ext/grep-tool  :ext/grep-tool")
        "an :ext/… row prints its source and card like any other row")
    (is (not (str/includes? text "name=:tool/bash")) "the id is the name")
    (is (not (str/includes? text "name=nil")) "an unnamed row prints no name=")
    (is (str/ends-with? text "\n"))))

(deftest render-defaults-the-patch-count
  (is (str/starts-with? (sklop/render :plain {:rows []})
                        "profile :plain rows=0 patches=0\n")))

;; ── the engine without an application's source policy ──────────────────────

(def alpha-plugin
  "A plugin map a generic composition can name by a keyword source."
  {:name :sklop/alpha
   :apply (fn [_ _] nil)})

(def beta-plugin
  "A second plugin map, so the test has a two-row profile."
  {:name :sklop/beta
   :provide [:beta]
   :apply (fn [ctx _]
            (srce/provide! ctx :beta true {:in (:parent ctx)}))})

(defn- source-plugin
  "The caller's mount policy: map a row's source keyword to a plugin map."
  [row]
  (get {:alpha alpha-plugin :beta beta-plugin} (:plugin row)))

(defn- source-card
  "The caller's describe policy: the card a plugin map declares."
  [row]
  (select-keys (source-plugin row) [:name :inject :provide]))

(deftest a-caller-supplied-policy-composes-and-mounts
  ;; This is the second-consumer test: compose + srce only, no app runtime,
  ;; catalog, events or extension rows.
  (let [table {:bundles {:bundle/base {:rows [{:id :alpha :plugin :alpha}]}}
               :profiles {:demo {:bundles [[:bundle/base {}]]
                                 :rows [{:id :beta :plugin :beta :config {:n 2}}]
                                 :patch [{:id :alpha :config {:n 1}}]}}}
        layers (sklop/layers table :demo)
        described (mapv #(sklop/describe-layer % {:describe-source source-card})
                        layers)
        {:keys [rows patches]} (sklop/compose described)
        ctx (srce/root {:name :sklop-test})
        fibers (sklop/mount-rows! ctx rows {:resolve-source source-plugin
                                            :timeout-ms 1000})]
    (try
      (is (= [:sklop/alpha :sklop/beta]
             (mapv (comp :name deref) fibers)))
      (is (= 1 patches))
      (is (= {:n 1} (:config (first rows)))
          "the patch deep-merged the bundle row's config")
      (is (= {:n 2} (:config (second rows))))
      (is (= [] (sklop/inactive-rows rows fibers)))
      (is (true? (srce/get ctx :beta)) "the second row provided into the root")
      (finally (srce/dispose-subtree! ctx)))))

(deftest mount-does-not-await-an-unrelated-setup
  (let [ctx (srce/root {:name :sklop-test})
        slow (promise)
        slow-plugin {:name :sklop/slow
                     :apply (fn [_ _] {:srce/setup slow})}
        fast-plugin {:name :sklop/fast :apply (fn [_ _] nil)}
        awaited (atom [])]
    (try
      (sklop/mount-rows! ctx [{:id :slow :plugin :slow}]
                         {:resolve-source (fn [_] slow-plugin) :timeout-ms 0})
      (with-redefs [concurrent/await-all
                    (fn [handles _] (swap! awaited into handles) [])]
        (let [fibers (sklop/mount-rows!
                      ctx [{:id :fast :plugin :fast}]
                      {:resolve-source (fn [_] fast-plugin) :timeout-ms 1000})]
          (is (= :active (:state (srce/fiber-info (first fibers)))))
          (is (empty? @awaited)
              "an earlier unresolved setup is not this mount's to await")))
      (finally (srce/dispose-subtree! ctx)))))

(deftest mount-awaits-a-row-setup
  (let [ctx (srce/root {:name :sklop-test})
        setup (promise)
        plugin {:name :sklop/async
                :apply (fn [_ _] {:srce/setup setup})}
        original concurrent/await-all]
    (try
      (with-redefs [concurrent/await-all
                    (fn [handles timeout-ms]
                      (doseq [handle handles] (deliver handle :ok))
                      (original handles timeout-ms))]
        (let [fibers (sklop/mount-rows!
                      ctx [{:id :async :plugin :async}]
                      {:resolve-source (fn [_] plugin) :timeout-ms 1000})]
          (is (= :active (:state (srce/fiber-info (first fibers)))))))
      (finally (srce/dispose-subtree! ctx)))))

(deftest mount-rows-rolls-back-on-a-throw
  (let [ctx (srce/root {:name :sklop-test})
        first-plugin {:name :sklop/first
                      :provide [:first]
                      :apply (fn [fctx _]
                               (srce/provide! fctx :first true {:in (:parent fctx)})
                               (srce/plugin! fctx {:name :sklop/child
                                                   :apply (fn [_ _] nil)} nil)
                               nil)}]
    (try
      (let [thrown (try
                     (sklop/mount-rows!
                      ctx [{:id :first :plugin :first}
                           {:id :second :plugin :second}]
                      {:resolve-source (fn [row]
                                         (if (= :first (:plugin row))
                                           first-plugin
                                           (throw (ex-info "boom" {:type :test/boom}))))
                       :timeout-ms 1000})
                     nil
                     (catch Exception e e))]
        (is (= :test/boom (:type (ex-data thrown))))
        (is (nil? (srce/get ctx :first))
            "the provider from the first row is gone")
        (is (empty? (srce/fibers ctx))
            "the row and its child fiber are unwound"))
      (finally (srce/dispose-subtree! ctx)))))

(deftest mount-rows-rolls-back-a-fiber-registered-before-a-throw
  (let [ctx (srce/root {:name :sklop-test})
        real-plugin! srce/plugin!
        calls (atom 0)]
    (try
      (with-redefs [srce/plugin!
                    (fn [c source config]
                      (let [fiber (real-plugin! c source config)]
                        (when (= 2 (swap! calls inc))
                          (throw (ex-info "after mount" {:type :test/after})))
                        fiber))]
        (let [thrown (try
                       (sklop/mount-rows!
                        ctx [{:id :a :plugin :a}
                             {:id :b :plugin :b}]
                        {:resolve-source (fn [row]
                                           {:name (:plugin row)
                                            :apply (fn [_ _] nil)})
                         :timeout-ms 1000})
                       nil
                       (catch Exception e e))]
          (is (= :test/after (:type (ex-data thrown))))
          (is (empty? (srce/fibers ctx))
              "the fiber registered before the throw is unwound")))
      (finally (srce/dispose-subtree! ctx)))))

(deftest a-stalled-setup-wait-does-not-respin
  (let [ctx (srce/root {:name :sklop-test})
        slow (promise)
        plugin {:name :sklop/slow
                :apply (fn [_ _] {:srce/setup slow})}
        calls (atom 0)
        clock (atom 0)]
    (try
      (with-redefs [concurrent/monotonic-ms (fn [] (swap! clock inc))
                    concurrent/await-all (fn [_ _] (swap! calls inc) [])]
        (let [fibers (sklop/mount-rows!
                      ctx [{:id :slow :plugin :slow}]
                      {:resolve-source (fn [_] plugin) :timeout-ms 100000})]
          (is (= :starting (:state (srce/fiber-info (first fibers)))))
          (is (<= @calls 2)
              "the wait stops when settle makes no handle progress")))
      (finally (srce/dispose-subtree! ctx)))))

(deftest a-caller-supplied-policy-owns-the-card
  (let [card (sklop/describe {:plugin :alpha :config {:x 1}}
                             {:describe-source (fn [_]
                                                 {:name :sklop/alpha
                                                  :inject [:tools]})})]
    (is (= :sklop/alpha (:id card)))
    (is (= {:tools nil} (:inject card))
        "the generic card normalizes the caller's inject declaration")
    (is (= [] (:provide card))
        "an undeclared provide is an empty card list"))
  (is (= :row/alpha
         (:id (sklop/describe {:plugin :alpha}
                              {:describe-source (fn [_] {:name :sklop/alpha
                                                         :id :row/alpha})})))
      "a policy's card id wins over its name when the row names none")
  (is (= :kmet.sklop/bad-row
         (error-type #(sklop/describe {:plugin :alpha :name "not-a-keyword"}
                                      {:describe-source source-card})))
      "a row's :name must still be a keyword"))

(deftest describe-layer-validates-before-describing
  (doseq [patch [{:id :x :plugin :x :remove true}
                 {:id :x :plugin :x :nope 1}]]
    (let [called? (atom false)
          thrown (try
                   (sklop/describe-layer
                    {:patch [patch]}
                    {:describe-source (fn [_]
                                        (reset! called? true)
                                        {:name :x})})
                   nil
                   (catch Exception e e))]
      (is (= :kmet.sklop/bad-patch (:type (ex-data thrown))) (pr-str patch))
      (is (false? @called?) "the source policy did not run for a bad patch"))))

(deftest inactive-rows-needs-one-fiber-per-row
  (is (= :kmet.sklop/bad-mount
         (error-type #(sklop/inactive-rows [read-row] [])))))
