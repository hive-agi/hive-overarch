(ns hive-overarch.derive.nest
  "Pure C4 nesting over a flat model: group the forms an element carries
   into :container elements (one per namespace root) holding :component
   elements (one per namespace), joined by :c4/contains relations.

   The input is a C4Model whose elements carry :carto-refs (qualified
   names). The output is a new C4Model; the input is never mutated."
  (:require [clojure.string :as str]
            [hive-overarch.model :as m]))

(def contains-kind
  "Relation kind for architectural containment (parent -> child)."
  :c4/contains)

(defn qn->ns
  "The namespace part of a qualified name."
  [qn]
  (first (str/split (str qn) #"/" 2)))

(defn ns-root
  "The first `depth` dotted segments of namespace `nspace`."
  [nspace depth]
  (str/join "." (take depth (str/split nspace #"\."))))

(defn- slug [s] (str/replace s #"[./]" "-"))

(defn- component-of [parent-id nspace qns]
  (m/element (keyword "c4" (str (name parent-id) "--" (slug nspace)))
             :component nspace
             :tech "Clojure"
             :description (str (count qns) " form(s)")
             :carto-refs qns))

(defn- container-of [system nroot qns]
  (m/element (keyword "c4" (str (name (:id system)) "--" (slug nroot)))
             :container nroot
             :tech "Clojure"
             :description (str (count qns) " form(s) under " nroot)
             :carto-refs qns))

(defn- contains-rel [parent child]
  (m/relation (keyword "c4-contains" (str (name (:id parent)) ">" (name (:id child))))
              (:id parent) (:id child)
              :kind contains-kind :name "contains"))

(defn nest-element
  "Containers and components for one :system element, and the :c4/contains
   relations from the system to each container and from each container to
   each of its components. `depth` is the namespace-root depth of a container."
  [system depth]
  (let [by-root (group-by #(ns-root (qn->ns %) depth) (sort (:carto-refs system)))]
    (reduce
     (fn [acc [nroot qns]]
       (let [container  (container-of system nroot qns)
             components (map (fn [[nspace nqns]] (component-of (:id container) nspace nqns))
                             (sort-by key (group-by qn->ns qns)))]
         (-> acc
             (update :elements into (cons container components))
             (update :relations conj (contains-rel system container))
             (update :relations into (map #(contains-rel container %) components)))))
     {:elements [] :relations []}
     (sort-by key by-root))))

(defn nest
  "A new C4Model: `model`'s elements and relations, plus the containers,
   components and :c4/contains relations nested under every :system element.
   `opts` takes :depth (namespace-root depth of a container, default 2)."
  ([model] (nest model {}))
  ([model {:keys [depth] :or {depth 2}}]
   (let [nested (map #(nest-element % depth)
                     (filter #(= :system (:kind %)) (:elements model)))]
     (m/model (into (vec (:elements model)) (mapcat :elements) nested)
              (into (vec (:relations model)) (mapcat :relations) nested)
              (:provenance model)))))

(defn children
  "Ids `model` says `id` directly contains."
  [model id]
  (->> (m/out-relations model id)
       (filter #(= contains-kind (:kind %)))
       (mapv :to)))
