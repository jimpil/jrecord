(ns jrecord.core-test
  (:require [clojure.test :refer [deftest is testing]]
            [jrecord.core :refer [defjrecord]])
  (:import [java.io ByteArrayInputStream ByteArrayOutputStream NotSerializableException ObjectInputStream ObjectOutputStream Serializable]
           [java.lang.reflect RecordComponent]
           [java.util HashMap HashSet]))

(set! *warn-on-reflection* true)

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
;; JVM Record Reflection & Primitive Handling
;; ---------------------------------------------------------------------------

(deftest jvm-record-semantics-test
  (testing "Generated class is a genuine JVM java.lang.Record"
    (is (.isRecord Point))
    (is (record? (->Point 1.0 2.0 10 "origin")))
    (let [comps (.getRecordComponents Point)]
      (is (= ["x" "y" "id" "label"] (mapv #(.getName ^RecordComponent %) comps)))
      (is (= [Double/TYPE Double/TYPE Long/TYPE String]
             (mapv #(.getType ^RecordComponent %) comps)))))

  (testing "Direct Java accessor methods work without reflection"
    (let [^Point p (->Point 3.5 4.5 99 "pt")]
      (is (= 3.5 (.x p)))
      (is (= 4.5 (.y p)))
      (is (= 99 (.id p)))
      (is (= "pt" (.label p)))))

  (testing "Empty zero-component record"
    (let [e (->EmptyRec)]
      (is (.isRecord EmptyRec))
      (is (record? e))
      (is (= 0 (count e)))
      (is (nil? (seq e)))
      (is (= e (map->EmptyRec {}))))))

;; ---------------------------------------------------------------------------
;; ObjectMethods (equals, hashCode, toString) & Overrides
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
;; ILookup, Destructuring, Counted & Seqable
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
;; Associative & IPersistentCollection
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
;; Metadata Support (IObj)
;; ---------------------------------------------------------------------------

(deftest metadata-iobj-test
  (let [p1 (->Point 1.0 2.0 3 "m")
        ^Point p2 (with-meta p1 {:version 1 :source :test})]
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
;; Inline Protocols, Multi-Arity & Java Interfaces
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
      (is (neg? (.compareTo ^Comparable p1 p2)))
      (is (= [p1 p2] (sort [p2 p1]))))))

;; ---------------------------------------------------------------------------
;; EDN Printing & Reader Round-Trip (print-method + static create)
;; ---------------------------------------------------------------------------

(deftest edn-print-and-read-test
  (let [p1 (with-meta (->Point 1.5 2.5 42 "edn") {:tag :test})
        printed (pr-str p1)
        p2 (read-string printed)]
    (testing "pr-str formats as #fqcn{...} and read-string reconstructs the record"
      (is (= "#jrecord.core_test.Point{:x 1.5, :y 2.5, :id 42, :label \"edn\"}" printed))
      (is (instance? Point p2))
      (is (= p1 p2)))))

;; --------------------------------------
(defjrecord Pair [a b])
(defjrecord OtherPair [a b])
(defjrecord PrimRec [^long l ^double d flag obj])

(deftest basic-equality-and-type-checks
  (testing "Same record type and values are equal (= and .equals)"
    (let [r1 (->Pair 1 :foo)
          r2 (->Pair 1 :foo)]
      (is (= r1 r1))
      (is (= r1 r2))
      (is (.equals r1 r2))
      (is (= (hash r1) (hash r2)))
      (is (= (.hashCode r1) (.hashCode r2)))))

  (testing "Different values are unequal"
    (is (not= (->Pair 1 :foo) (->Pair 2 :foo)))
    (is (not= (->Pair 1 :foo) (->Pair 1 :bar))))

  (testing "Different record types with identical fields are unequal"
    (let [p (->Pair 1 2)
          o (->OtherPair 1 2)]
      (is (not= p o))
      (is (not (.equals p o)))))

  (testing "Record is not equal to a plain map or nil"
    (let [p (->Pair 1 2)]
      (is (not= p {:a 1 :b 2}))
      (is (not= {:a 1 :b 2} p))
      (is (some? p))
      (is (not (.equals p nil)))))

  (testing "Zero-field records"
    (let [e1 (->EmptyRec)
          e2 (->EmptyRec)]
      (is (= e1 e2))
      (is (= (hash e1) (hash e2))))))

(deftest clojure-equivalence-and-hashing
  (testing "Numeric equivalence across Long and BigInt (1 vs 1N)"
    (let [r1 (->Pair 1 :x)
          r2 (->Pair 1N :x)]
      (is (= r1 r2))
      (is (.equals r1 r2))
      (is (= (hash r1) (hash r2)))
      (is (= (.hashCode r1) (.hashCode r2)))))

  (testing "Nested Clojure collections (vector vs list)"
    (let [r1 (->Pair [1 2 3] {:k "v"})
          r2 (->Pair '(1 2 3) (array-map :k "v"))]
      (is (= r1 r2))
      (is (= (hash r1) (hash r2)))))

  (testing "Works properly in Clojure sets and as map keys"
    (let [r1 (->Pair 1 [10 20])
          r2 (->Pair 1N '(10 20))
          s  #{r1}
          m  {r1 :found}]
      (is (contains? s r2))
      (is (= :found (get m r2)))
      (is (= 1 (count (conj s r2)))))))

(deftest primitive-fields-and-edge-cases
  (testing "Primitive boxing in equiv and hasheq"
    (let [p1 (->PrimRec 42 3.14 true "hi")
          p2 (->PrimRec 42 3.14 true "hi")
          p3 (->PrimRec 99 3.14 true "hi")]
      (is (= p1 p2))
      (is (= (hash p1) (hash p2)))
      (is (not= p1 p3))))

  (testing "Floating-point edge cases (-0.0 vs +0.0, NaN)"
    ;; In Clojure, (= -0.0 0.0) is true and (= ##NaN ##NaN) is false
    (let [z1 (->PrimRec 1 0.0 false nil)
          z2 (->PrimRec 1 -0.0 false nil)
          n1 (->PrimRec 1 ##NaN false nil)
          n2 (->PrimRec 1 ##NaN false nil)]
      (is (= z1 z2))
      (is (= (hash z1) (hash z2)))
      (is (not= n1 n2)))))

(deftest cached-hash-and-fast-reject
  (testing "Repeated hash calls return consistent results (exercises _hasheq cache)"
    (let [r1 (->Pair "alpha" [1 2 3])
          r2 (->Pair "alpha" '(1 2 3))
          r3 (->Pair "beta" [1 2 3])]
      ;; First call populates _hasheq; second call hits cache
      (is (= (hash r1) (hash r1)))
      (is (= (hash r1) (hash r2)))
      ;; Now that r1 and r3 have cached _hasheq, equality hits the fast-reject path
      (is (not= r1 r3))
      (is (= r1 r2))))

  (testing "Records with hash value 0 still work safely"
    ;; Empty string "" has hash 0 in Java/Clojure
    (let [r1 (->Pair "" nil)
          r2 (->Pair "" nil)]
      (is (= r1 r2))
      (is (= (hash r1) (hash r2))))))

(deftest java-collections-interop
  (testing "Java HashMap and HashSet stay consistent with Clojure collections"
    (let [r1    (->Pair 1 [1 2])
          r2    (->Pair 1N '(1 2))
          jmap  (HashMap.)
          jset  (HashSet.)]
      (.put jmap r1 :ok)
      (.add jset r1)
      (is (= :ok (.get jmap r2)))
      (is (.contains jset r2)))))

(defjrecord SampleJRecord [a b])

(defn- round-trip-java-serialize
  "Serializes an object to a byte array and deserializes it back."
  [obj]
  (let [baos (ByteArrayOutputStream.)]
    (with-open [oos (ObjectOutputStream. baos)]
      (.writeObject oos obj))
    (with-open [bais (ByteArrayInputStream. (.toByteArray baos))
                ois  (ObjectInputStream. bais)]
      (.readObject ois))))

(deftest jrecord-java-serialization-test
  (testing "JVM recognizes the class as a true Java Record and Serializable"
    (is (.isRecord SampleJRecord)
        "Class must carry the JVM Record attribute so ObjectInputStream uses canonical constructor")
    (is (isa? SampleJRecord Serializable)))

  (testing "Basic round-trip serialization preserves values, equality, and hashCode"
    (let [original (->SampleJRecord "hello" 42)
          ;; Force hashCode calculation before serializing to populate __hasheq
          orig-hash (.hashCode original)
          ^SampleJRecord restored  (round-trip-java-serialize original)]
      (is (not (identical? original restored)))
      (is (= original restored))
      (is (= "hello" (.a restored)))
      (is (= 42 (.b restored)))
      (is (= orig-hash (.hashCode restored))
          "__hasheq should lazily recompute cleanly after deserialization")))

  (testing "Metadata (__meta) is safely ignored during serialization and reset to nil"
    (let [;; Even with non-serializable metadata (like a function), record serialization should succeed
          with-fn-meta (with-meta (->SampleJRecord "hello" 42) {:fn (fn [] :not-serializable)})
          restored     (round-trip-java-serialize with-fn-meta)]
      (is (= with-fn-meta restored))
      (is (nil? (meta restored))
          "Canonical constructor should initialize __meta to nil")))

  (testing "Fails with NotSerializableException when a component value is not serializable"
    (let [bad-record (->SampleJRecord "ok" (Object.))]
      (is (thrown? NotSerializableException
                   (round-trip-java-serialize bad-record))))))

