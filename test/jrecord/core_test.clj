(ns jrecord.core-test
  (:require [clojure.test :refer [deftest is testing]]
            [jrecord.core :refer [defjrecord]]))

;; ---------------------------------------------------------------------------
;; Test Fixtures: Protocols & Records
;; ---------------------------------------------------------------------------

(defprotocol Measurable
  (measure-value [this])
  (scale-by [this factor] [this factor offset]))

(defjrecord Point [^double x ^double y ^long id ^String label]
  Measurable
  (measure-value [_]
    (+ x y))
  (scale-by [_ factor]
    (->Point (* x (double factor)) (* y (double factor)) id label))
  (scale-by [_ factor offset]
    (->Point
      (+ (* x (double factor)) (double offset))
      (+ (* y (double factor)) (double offset))
      id
      label))

  Comparable
  (compareTo [_ other]
    (Long/compare id (.id ^Point other))))

(defjrecord CustomStrRec [^String public-id ^String secret]
  Object
  (toString [_]
    (str "CustomStrRec[" public-id ", ***]")))

(defjrecord EmptyRec [])

;; ---------------------------------------------------------------------------
;; 1. JVM Record Reflection & Primitive Handling
;; ---------------------------------------------------------------------------

(deftest jvm-record-semantics-test
  (testing "Generated class is a genuine JVM java.lang.Record"
    (is (.isRecord Point))
    (is (record? (->Point 1.0 2.0 10 "origin")))
    (let [comps (.getRecordComponents Point)]
      (is (= ["x" "y" "id" "label"] (mapv #(.getName %) comps)))
      (is (= [Double/TYPE Double/TYPE Long/TYPE String]
             (mapv #(.getType %) comps)))))

  (testing "Direct Java accessor methods work without reflection"
    (let [^Point p (->Point 3.5 4.5 99 "pt")]
      (is (= 3.5 (.x p)))
      (is (= 4.5 (.y p)))
      (is (= 99 (.id p)))
      (is (= "pt" (.label p)))))

  (testing "Empty zero-component record works cleanly"
    (let [e (->EmptyRec)]
      (is (.isRecord EmptyRec))
      (is (record? e))
      (is (= 0 (count e)))
      (is (nil? (seq e)))
      (is (= e (map->EmptyRec {}))))))

;; ---------------------------------------------------------------------------
;; 2. ObjectMethods (equals, hashCode, toString) & Overrides
;; ---------------------------------------------------------------------------

(deftest object-methods-test
  (testing "Default ObjectMethods equals, hashCode, and toString"
    (let [p1 (->Point 1.0 2.0 7 "a")
          p2 (map->Point {:x 1.0 :y 2.0 :id 7 :label "a"})
          p3 (->Point 1.0 2.0 8 "a")]
      (is (= p1 p2))
      (is (= (.hashCode p1) (.hashCode p2)))
      (is (not= p1 p3))
      (is (= "Point[x=1.0, y=2.0, id=7, label=a]" (str p1)))))

  (testing "Custom Object method override replaces default ObjectMethods bootstrap"
    (let [r (->CustomStrRec "u-42" "hunter2")]
      (is (= "CustomStrRec[u-42, ***]" (str r))))))

;; ---------------------------------------------------------------------------
;; 3. ILookup, Destructuring, Counted & Seqable
;; ---------------------------------------------------------------------------

(deftest lookup-and-collections-test
  (let [p (->Point 10.0 20.0 5 "node")]
    (testing "Keyword lookup and get with fallback"
      (is (= 10.0 (:x p)))
      (is (= 5 (:id p)))
      (is (= "node" (get p :label)))
      (is (nil? (:missing p)))
      (is (= :default (:missing p :default))))

    (testing "Associative destructuring with :keys, :or, and :as"
      (let [{:keys [x label missing] :or {missing 999} :as all} p]
        (is (= 10.0 x))
        (is (= "node" label))
        (is (= 999 missing))
        (is (= p all))))

    (testing "Counted and Seqable operations"
      (is (= 4 (count p)))
      (is (= [[:x 10.0] [:y 20.0] [:id 5] [:label "node"]] (seq p)))
      (is (= [:x :y :id :label] (keys p)))
      (is (= [10.0 20.0 5 "node"] (vals p)))
      (is (= {:x 10.0 :y 20.0 :id 5 :label "node"} (into {} p))))))

;; ---------------------------------------------------------------------------
;; 4. Associative & IPersistentCollection
;; ---------------------------------------------------------------------------

(deftest associative-test
  (let [p (->Point 1.0 2.0 3 "init")]
    (testing "contains? and find (entryAt)"
      (is (true? (contains? p :x)))
      (is (false? (contains? p :unknown)))
      (is (= [:id 3] (find p :id)))
      (is (nil? (find p :unknown))))

    (testing "assoc and update return a new record instance"
      (let [p2 (assoc p :x 9.0 :label "updated")
            p3 (update p2 :id inc)]
        (is (instance? Point p2))
        (is (= 9.0 (:x p2)))
        (is (= "updated" (:label p2)))
        (is (= 4 (:id p3)))
        ;; Original remains immutable
        (is (= 1.0 (:x p)))))

    (testing "conj with MapEntry works; unknown keys throw"
      (let [p2 (conj p [:y 42.0])]
        (is (= 42.0 (:y p2))))
      (is (thrown? IllegalArgumentException (assoc p :non-existent 123)))
      (is (thrown? UnsupportedOperationException (empty p))))))

;; ---------------------------------------------------------------------------
;; 5. Metadata Support (IObj)
;; ---------------------------------------------------------------------------

(deftest metadata-iobj-test
  (let [p1 (->Point 1.0 2.0 3 "m")
        p2 (with-meta p1 {:version 1 :source :test})]
    (testing "with-meta attaches metadata without breaking value equality"
      (is (nil? (meta p1)))
      (is (= {:version 1 :source :test} (meta p2)))
      (is (= p1 p2))
      (is (= (.hashCode p1) (.hashCode p2))))

    (testing "assoc preserves existing metadata"
      (let [p3 (assoc p2 :id 99)]
        (is (= {:version 1 :source :test} (meta p3)))
        (is (= 99 (:id p3)))))))

;; ---------------------------------------------------------------------------
;; 6. Inline Protocols, Multi-Arity & Java Interfaces
;; ---------------------------------------------------------------------------

(deftest protocols-and-interfaces-test
  (let [p1 (->Point 3.0 4.0 1 "a")
        p2 (->Point 1.0 1.0 2 "b")]
    (testing "Single-arity and multi-arity protocol methods with direct field access"
      (is (satisfies? Measurable p1))
      (is (= 7.0 (measure-value p1)))
      (is (= (->Point 6.0 8.0 1 "a") (scale-by p1 2)))
      (is (= (->Point 7.0 9.0 1 "a") (scale-by p1 2 1))))

    (testing "Java interface implementation (Comparable)"
      (is (neg? (.compareTo p1 p2)))
      (is (= [p1 p2] (sort [p2 p1]))))))

;; ---------------------------------------------------------------------------
;; 7. EDN Printing & Reader Round-Trip (print-method + static create)
;; ---------------------------------------------------------------------------

(deftest edn-print-and-read-test
  (let [p1 (with-meta (->Point 1.5 2.5 42 "edn") {:tag :test})
        printed (pr-str p1)
        p2 (read-string printed)]
    (testing "pr-str formats as #fqcn{...} and read-string reconstructs the record"
      (is (= "#jrecord.core_test.Point{:x 1.5, :y 2.5, :id 42, :label \"edn\"}" printed))
      (is (instance? Point p2))
      (is (= p1 p2)))))
