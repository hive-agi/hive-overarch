(ns hive-overarch.init
  "IAddon entry point for hive-overarch. Loaded BY hive-mcp via the
   META-INF/hive-addons classpath manifest; resolves the IAddon protocol and
   the command-contribution registry reflectively so production code never
   hard-depends on hive-mcp. Contributes the architecture subcommands
   (arch-snapshot|arch-render|arch-persona|arch-list) into the existing 'code'
   consolidated supertool at initialize! time. The code tool's merged handler
   re-resolves contributions per call, so commands surface live without a
   one-shot boot-time tool registration."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [hive-overarch.derive.ecosystem :as eco-source]
            [hive-overarch.ecosystem.emit :as eco-emit]
            [hive-overarch.orchestrator :as orch]
            [hive-overarch.hive :as hive]
            [hive-overarch.protocols :as p]
            [hive-addon.protocol :as addon]
            [hive-dsl.result :as r]
            [hive-addon.opaque.codec :as codec]))

(defn- try-resolve [sym] (r/rescue nil (requiring-resolve sym)))

(defonce ^:private system (delay (orch/make-system)))
(defonce ^:private addon-instance (atom nil))

(defn- result->str [res]
  (if (r/ok? res)
    (let [v (:ok res)] (if (string? v) v (pr-str v)))
    (str "ERROR: " (pr-str res))))

(defn- param-scope [params]
  (or (:scope params) (:path params)))

(defn- h-snapshot [sys params]
  (let [subtree? (contains? #{"true" "1" true} (:subtree params))]
    (result->str (orch/snapshot! sys (param-scope params)
                                 (cond-> {} subtree? (assoc :subtree? true))))))

(defn- h-render [sys params]
  (let [kind  (some-> (:view params) keyword)
        focus (some-> (:focus params) keyword)
        fmt   (or (some-> (:format params) keyword) :plantuml)]
    (result->str
      (orch/render! sys (param-scope params)
                    (cond-> {:format fmt}
                      kind  (assoc :view-kind kind)
                      focus (assoc :focus focus))))))

(defn- h-persona [sys params]
  (let [eid (some-> (or (:element params) (:function params)) keyword)]
    (result->str (r/map-ok (orch/persona! sys (param-scope params) eid)
                           :prompt-fragment))))

(defn- h-list [sys params]
  (result->str (orch/list-snapshots sys (param-scope params))))

(defn- eco-config [params]
  (if-let [inline (:config-edn params)]
    (r/rescue (r/err :ecosystem/config-invalid {:config-edn inline})
              (r/ok (edn/read-string inline)))
    (if-let [path (:config params)]
      (eco-source/load-config path)
      (r/ok {}))))

(defn- scope-names
  "Raw scope param -> vector of project names (comma separated), [] when blank."
  [scope]
  (if (and (string? scope) (not (str/blank? scope)))
    (into [] (comp (map str/trim) (remove str/blank?)) (str/split scope #","))
    []))

(defn- scope-members
  "Scope param -> set of project names the ecosystem model is restricted to,
   or nil when no scope was given (the whole monorepo). Each named project
   joins with its HCR descendants when the project tree is reachable."
  [scope]
  (when-let [names (seq (scope-names scope))]
    (into #{}
          (mapcat (fn [n]
                    (let [kids (hive/descendant-ids n)]
                      (cons n (when (r/ok? kids) (:ok kids))))))
          names)))

(defn- scope-out-dir
  "Output dir: the explicit `out`, else models/<scope> for a scoped emit so it
   never overwrites the unscoped ecosystem model in models/."
  [{:keys [out scope]}]
  (or out
      (if-let [names (seq (scope-names scope))]
        (str "models/" (str/join "+" names))
        "models")))

(defn- h-eco-emit [sys params]
  (result->str
   (r/let-ok [config  (eco-config params)
              :let    [members (scope-members (:scope params))]
              model   (p/derive-model (eco-source/ecosystem-source {:config config})
                                      (:root params)
                                      (cond-> {}
                                        members (assoc :members members
                                                       :scope   (:scope params))))
              emitted (eco-emit/emit! model (scope-out-dir params))]
     (if (contains? #{"true" "1" true} (:persist params))
       (r/map-ok (p/put-snapshot (:store sys) model)
                 (fn [ref] (assoc emitted :snapshot (into {} ref))))
       (r/ok emitted)))))

(defn- bind-handler
  "(sys params) -> String handler as the host's (params) -> String handler.
   Derefs SYSTEM-REF on each call and keywordizes PARAMS keys, so string- and
   keyword-keyed argument maps reach H in one shape."
  [system-ref h]
  (fn [params] (h @system-ref (codec/normalize-args params))))

(defn command-table
  "Subcommand contributions for the 'code' supertool, each handler bound to
   SYSTEM-REF (an IDeref yielding an OverarchSystem). Handlers accept params
   with string or keyword keys."
  [system-ref]
  (let [bind (partial bind-handler system-ref)]
    {"arch-snapshot" {:handler     (bind h-snapshot)
                      :params      {"scope" {:type "string"
                                             :description "Project scope/id (or path) to derive the model from"}
                                    "subtree" {:type "string"
                                               :description "\"true\" to include the scope's HCR descendant projects (a multi-repo product scope)"}}
                      :description "Derive a C4 architecture snapshot from carto and persist it"}
     "arch-render"   {:handler     (bind h-render)
                      :params      {"scope"  {:type "string" :description "Project scope (or path)"}
                                    "view"   {:type "string"
                                              :description "View kind: system-landscape-view|context-view|container-view|component-view"}
                                    "focus"  {:type "string" :description "Optional element id to focus the view"}
                                    "format" {:type "string" :description "Output format (plantuml)"}}
                      :description "Render the latest architecture snapshot to a diagram string"}
     "arch-persona"  {:handler     (bind h-persona)
                      :params      {"scope"   {:type "string" :description "Project scope (or path)"}
                                    "element" {:type "string" :description "C4 element id to build a persona for"}}
                      :description "Project a bounded-context persona prompt from the latest snapshot"}
     "arch-list"     {:handler     (bind h-list)
                      :params      {"scope" {:type "string" :description "Project scope (or path)"}}
                      :description "List persisted C4 architecture snapshots for a scope"}
     "arch-eco-emit" {:handler     (bind h-eco-emit)
                      :params      {"scope"      {:type "string"
                                                  :description "Project name(s), comma separated, to restrict the ecosystem model to (each joins its HCR descendants); omit for the whole monorepo. A scoped emit writes to models/<scope> unless out is given"}
                                    "root"       {:type "string"
                                                  :description "Monorepo root to probe (deps.edn graph, git remotes, addon manifests)"}
                                    "out"        {:type "string"
                                                  :description "Output dir for Overarch model dirs (default: models)"}
                                    "config"     {:type "string"
                                                  :description "Path to an EcoConfig EDN file (orgs, layer table, visibility rules)"}
                                    "config-edn" {:type "string"
                                                  :description "Inline EcoConfig EDN (overrides config path)"}
                                    "persist"    {:type "string"
                                                  :description "\"true\" to also persist the full model as a c4-snapshot via IModelStore"}}
                      :description "Derive ecosystem C4 model + mind-map from monorepo facts and emit full + open Overarch model dirs"}}))

(def ^:private commands (command-table system))

(defn- make-addon []
  (let [state (atom {:initialized? false})]
    (reify addon/IAddon
        (addon-id   [_] "hive.overarch")
        (addon-type [_] :native)
        (capabilities [_] #{:tools})
        (initialize! [_ _config]
          (if (:initialized? @state)
            {:success? true :already-initialized? true}
            (let [res (hive/contribute-commands! "code" :hive.overarch commands)]
              (if (r/ok? res)
                (do (reset! state {:initialized? true})
                    ;; C4 snapshots are stored as "c4-snapshot" memory entries
                    ;; fetched only by tag/id/project-id — declare them
                    ;; non-semantic so the write path skips embedding the
                    ;; (oversized) serialized-model content. Best-effort.
                    (hive/declare-non-semantic-type! "c4-snapshot")
                    {:success? true :errors [] :metadata {:tool "code" :commands (count commands)}})
                {:success? false :errors [res]}))))
        (shutdown! [_]
          (hive/retract-commands! :hive.overarch)
          (reset! state {:initialized? false})
          nil)
        (tools [_] [])
        (schema-extensions [_] {})
        (health [_]
          (if (:initialized? @state)
            {:status :ok   :details {:commands (count commands)}}
            {:status :down :details {:reason "not initialized"}}))
        (excluded-tools [_] #{})
        (hooks [_] {}))))

(defn init-as-addon!
  "Zero-arg loader entry point. Constructs the IAddon, self-registers it, runs
   the registration sweep, and contributes the arch-* subcommands into the
   'code' supertool. Returns {:registered [cmd...] :total N} reflecting the
   commands actually contributed (0 when hive-mcp is absent)."
  []
  (if-let [addon (make-addon)]
    (let [register! (try-resolve 'hive-mcp.addons.core/register-addon!)
          init!     (try-resolve 'hive-mcp.addons.core/init-addon!)
          contributed? (boolean
                        (when (and register! init!)
                          (register! addon)
                          (init! "hive.overarch" {})
                          (reset! addon-instance addon)
                          true))
          cmds (vec (sort (keys commands)))]
      (if contributed?
        {:registered cmds :total (count cmds) :tool "code"}
        {:registered [] :total 0}))
    {:registered [] :total 0}))

(defn addon-ctor
  "Pure constructor - (config -> IAddon | nil). Reifies the hive.overarch IAddon
   WITHOUT the register!/init! self-registration that `init-as-addon!` performs.
   Returns nil when the hive-mcp IAddon protocol is absent from the classpath
   (graceful). The mounter (hive-addon.mount) resolves this via :addon/init-fn
   and itself drives register!/initialize!. Additive: the self-registering
   `init-as-addon!` path remains for the current hive-mcp loader."
  [_config]
  (make-addon))