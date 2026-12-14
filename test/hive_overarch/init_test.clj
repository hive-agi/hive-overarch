(ns hive-overarch.init-test
  "Addon handler boundary: the arch-* command table reads its params in both
   key shapes and threads the scope into the stores it is bound to."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-addon.cli :as cli]
            [hive-dsl.result :as r]
            [hive-overarch.init :as init]
            [hive-overarch.orchestrator :as orch]
            [hive-overarch.protocols :as p]))

(defn- stub-system
  "OverarchSystem whose ports record every call into CALLS and return fixed values."
  [calls]
  (let [log! (fn [& entry] (swap! calls conj (vec entry)))]
    (orch/->OverarchSystem
     (reify p/IModelSource
       (derive-model [_ scope _] (log! :derive scope) (r/ok {:scope scope})))
     (reify p/IModelStore
       (put-snapshot [_ model] (log! :put (:scope model)) (r/ok {:scope (:scope model)}))
       (get-snapshot [_ id] (log! :get id) (r/ok nil))
       (list-snapshots [_ scope] (log! :list scope) (r/ok []))
       (latest [_ scope] (log! :latest scope) (r/ok {:scope scope})))
     (reify p/IViewProjection
       (project [_ model kind focus] (log! :project kind focus) (r/ok model)))
     (reify p/IRenderer
       (render-view [_ _ fmt] (log! :render fmt) (r/ok "diagram")))
     (reify p/IPersonaProjector
       (project-persona [_ model eid] (log! :persona (:scope model) eid)
         (r/ok {:prompt-fragment "persona"}))))))

(defn- invoke
  "Run command CMD of a table bound to a fresh stub system -> {:out :calls}."
  [cmd params]
  (let [calls   (atom [])
        handler (get-in (init/command-table (delay (stub-system calls))) [cmd :handler])]
    {:out (handler params) :calls @calls}))

(def ^:private key-shapes
  {"keyword keys" keyword
   "string keys"  name})

(defn- shaped [f m] (into {} (map (fn [[k v]] [(f k) v])) m))

(deftest snapshot-stamps-the-scope-into-the-store
  (doseq [[label f] key-shapes]
    (testing label
      (is (= [[:derive "hive-overarch"] [:put "hive-overarch"]]
             (:calls (invoke "arch-snapshot" (shaped f {:scope "hive-overarch"}))))))))

(deftest path-is-the-scope-fallback
  (doseq [[label f] key-shapes]
    (testing label
      (is (= [[:list "/abs/repo"]]
             (:calls (invoke "arch-list" (shaped f {:path "/abs/repo"}))))))))

(deftest render-reads-view-focus-and-format
  (doseq [[label f] key-shapes]
    (testing label
      (let [{:keys [out calls]} (invoke "arch-render"
                                        (shaped f {:scope "s" :view "container-view"
                                                   :focus "api" :format "plantuml"}))]
        (is (= "diagram" out))
        (is (= [[:latest "s"] [:project :container-view :api] [:render :plantuml]]
               calls))))))

(deftest persona-reads-element
  (doseq [[label f] key-shapes]
    (testing label
      (let [{:keys [out calls]} (invoke "arch-persona" (shaped f {:scope "s" :element "api"}))]
        (is (= "persona" out))
        (is (= [[:latest "s"] [:persona "s" :api]] calls))))))

(deftest host-cli-dispatch-reaches-the-handler-with-its-scope
  (testing "the CLI dispatcher hands contributed handlers keyword-keyed params"
    (let [calls (atom [])
          table (init/command-table (delay (stub-system calls)))
          h     (cli/make-handler {:arch-list (get-in table ["arch-list" :handler])})]
      (h {:command "arch-list" :scope "hive-overarch"})
      (is (= [[:list "hive-overarch"]] @calls)))))

;; ---- scope on the command table ----

(defn- tmp-dir []
  (str (java.nio.file.Files/createTempDirectory
        "ov-scope" (make-array java.nio.file.attribute.FileAttribute 0))))

(defn- monorepo!
  "Write a root with one deps.edn project dir per name -> the root path."
  [names]
  (let [root (tmp-dir)]
    (doseq [n names]
      (let [d (java.io.File. root n)]
        (.mkdirs d)
        (spit (java.io.File. d "deps.edn") "{:deps {}}")))
    root))

(defn- emitted-model-text [out]
  (slurp (str out "/ecosystem-full/model.edn")))

(deftest eco-emit-honours-scope
  (let [root (monorepo! ["alpha" "beta" "gamma"])]
    (testing "a scope restricts the emitted model to the named project"
      (let [out (tmp-dir)
            res (:out (invoke "arch-eco-emit" {:root root :out out :scope "alpha"}))
            txt (emitted-model-text out)]
        (is (not (re-find #"ERROR" res)) res)
        (is (re-find #"alpha" txt))
        (is (not (re-find #"beta|gamma" txt)))))
    (testing "a comma list names several projects"
      (let [out (tmp-dir)
            _   (invoke "arch-eco-emit" {:root root :out out :scope "alpha, gamma"})
            txt (emitted-model-text out)]
        (is (re-find #"alpha" txt))
        (is (re-find #"gamma" txt))
        (is (not (re-find #"beta" txt)))))
    (testing "no scope still emits the whole monorepo"
      (let [out (tmp-dir)
            _   (invoke "arch-eco-emit" {:root root :out out})
            txt (emitted-model-text out)]
        (is (every? #(re-find (re-pattern %) txt) ["alpha" "beta" "gamma"]))))
    (testing "string keys reach the handler too"
      (let [out (tmp-dir)
            _   (invoke "arch-eco-emit" {"root" root "out" out "scope" "beta"})
            txt (emitted-model-text out)]
        (is (re-find #"beta" txt))
        (is (not (re-find #"alpha|gamma" txt)))))))

(deftest eco-emit-refuses-a-scope-that-names-no-project
  (let [root (monorepo! ["alpha"])
        out  (tmp-dir)
        res  (:out (invoke "arch-eco-emit" {:root root :out out :scope "funeraria"}))]
    (is (re-find #"scope/no-projects" res))
    (is (re-find #"funeraria" res))
    (is (not (.exists (java.io.File. (str out "/ecosystem-full/model.edn"))))
        "nothing is written for an unmatched scope")))

(deftest scope-is-declared-on-both-commands
  (let [table (init/command-table (delay nil))]
    (is (contains? (get-in table ["arch-eco-emit" :params]) "scope"))
    (is (contains? (get-in table ["arch-snapshot" :params]) "scope"))
    (is (contains? (get-in table ["arch-snapshot" :params]) "subtree"))))

(deftest snapshot-passes-subtree-to-derivation
  (let [opts (atom nil)
        sys  (orch/->OverarchSystem
              (reify p/IModelSource
                (derive-model [_ scope o] (reset! opts o) (r/ok {:scope scope})))
              (reify p/IModelStore
                (put-snapshot [_ model] (r/ok {:scope (:scope model)})))
              nil nil nil)
        h    (get-in (init/command-table (delay sys)) ["arch-snapshot" :handler])]
    (h {:scope "funeraria" :subtree "true"})
    (is (= {:subtree? true} @opts))
    (h {:scope "funeraria"})
    (is (= {} @opts))))
