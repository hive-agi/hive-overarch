(ns hive-overarch.derive-nest-test
  "C4 nesting: a flat :system model gains containers and components joined
   by :c4/contains, and the original elements survive untouched."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-overarch.derive.nest :as nest]
            [hive-overarch.model :as m]
            [hive-test.trifecta :refer [deftrifecta]]))

(def qns
  ["acme.orders.core/place" "acme.orders.core/cancel"
   "acme.orders.db/save" "acme.billing.api/charge"])

(defn- flat-model [refs]
  (m/model [(m/element :c4/acme-0 :system "acme" :carto-refs refs)] [] nil))

(defn nest-summary
  "Kinds, names and containment edges of the nested model over `refs`."
  [refs]
  (let [nested (nest/nest (flat-model refs))]
    {:kinds (frequencies (map :kind (:elements nested)))
     :names (sort (map :name (remove #(= :system (:kind %)) (:elements nested))))
     :contains (count (filter #(= :c4/contains (:kind %)) (:relations nested)))}))

(deftrifecta nest-summary-contract
  hive-overarch.derive-nest-test/nest-summary
  {:golden-path "test/golden/derive/nest-summary.edn"
   :cases {:two-roots qns
           :one-ns ["a.b.c/x" "a.b.c/y"]
           :empty []}
   :gen (gen/vector (gen/elements qns) 0 6)
   :pred (fn [{:keys [kinds contains]}]
           (and (= 1 (:system kinds))
                (= contains (+ (get kinds :container 0) (get kinds :component 0)))))
   :num-tests 50
   :mutations [["flat" (fn [_] {:kinds {:system 1} :names [] :contains 1})]]})

(deftest a-system-contains-containers-which-contain-components
  (let [nested (nest/nest (flat-model qns))
        idx (m/index-by-id nested)
        containers (nest/children nested :c4/acme-0)]
    (is (= ["acme.billing" "acme.orders"] (mapv (comp :name idx) containers)))
    (is (every? #(= :container (:kind (idx %))) containers))
    (testing "components are one per namespace, under their root"
      (is (= ["acme.orders.core" "acme.orders.db"]
             (mapv (comp :name idx) (nest/children nested (second containers)))))
      (is (= #{"acme.orders.core/place" "acme.orders.core/cancel"}
             (:carto-refs (idx (first (nest/children nested (second containers))))))))))

(deftest nesting-keeps-the-flat-model
  (let [flat (update (flat-model qns) :relations conj
                     (m/relation :c4-rel/r0 :c4/acme-0 :c4/other))
        nested (nest/nest flat)]
    (is (= (:elements flat) (take (count (:elements flat)) (:elements nested))))
    (is (= (:relations flat) (take (count (:relations flat)) (:relations nested))))))

(deftest depth-picks-the-container-root
  (let [nested (nest/nest (flat-model qns) {:depth 1})]
    (is (= ["acme"] (mapv (comp :name (m/index-by-id nested))
                          (nest/children nested :c4/acme-0))))))
