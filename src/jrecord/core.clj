(ns jrecord.core
  (:require [clojure.string :as str])
  (:import [clojure.lang DynamicClassLoader RT]
           [java.lang.classfile ClassBuilder ClassElement ClassFile CodeBuilder TypeKind]
           [java.lang.classfile.attribute RecordAttribute RecordComponentInfo]
           [java.lang.constant ClassDesc ConstantDesc ConstantDescs DirectMethodHandleDesc
                               DirectMethodHandleDesc$Kind DynamicCallSiteDesc MethodHandleDesc MethodTypeDesc]
           [java.lang.reflect AccessFlag Method Modifier]
           [java.util List]))

(set! *warn-on-reflection* true)

(def ^:private ^ClassDesc cd-record (ClassDesc/of "java.lang.Record"))
(def ^:private ^ClassDesc cd-object-methods (ClassDesc/of "java.lang.runtime.ObjectMethods"))
(def ^:private ^ClassDesc cd-ifn (ClassDesc/of "clojure.lang.IFn"))
(def ^:private ^ClassDesc cd-keyword (ClassDesc/of "clojure.lang.Keyword"))
(def ^:private ^ClassDesc cd-irecord (ClassDesc/of "clojure.lang.IRecord"))
(def ^:private ^ClassDesc cd-rt  (ClassDesc/of "clojure.lang.RT"))
(def ^:private ^ClassDesc cd-var (ClassDesc/of "clojure.lang.Var"))
(def ^:private ^ClassDesc cd-counted (ClassDesc/of "clojure.lang.Counted"))
(def ^:private ^ClassDesc cd-seqable (ClassDesc/of "clojure.lang.Seqable"))
(def ^:private ^ClassDesc cd-iseq    (ClassDesc/of "clojure.lang.ISeq"))
(def ^:private ^ClassDesc cd-pam     (ClassDesc/of "clojure.lang.PersistentArrayMap"))
(def ^:private ^ClassDesc cd-associative (ClassDesc/of "clojure.lang.Associative"))
(def ^:private ^ClassDesc cd-ipcoll      (ClassDesc/of "clojure.lang.IPersistentCollection"))
(def ^:private ^ClassDesc cd-imape       (ClassDesc/of "clojure.lang.IMapEntry"))
(def ^:private ^ClassDesc cd-mape        (ClassDesc/of "clojure.lang.MapEntry"))
(def ^:private ^ClassDesc cd-iae         (ClassDesc/of "java.lang.IllegalArgumentException"))
(def ^:private ^ClassDesc cd-uoe         (ClassDesc/of "java.lang.UnsupportedOperationException"))
(def ^:private ^ClassDesc cd-iobj  (ClassDesc/of "clojure.lang.IObj"))
(def ^:private ^ClassDesc cd-ipmap (ClassDesc/of "clojure.lang.IPersistentMap"))
(def ^:private ^ClassDesc cd-ipvec (ClassDesc/of "clojure.lang.IPersistentVector"))
(def ^:private ^DirectMethodHandleDesc bootstrap-method-handle
  (MethodHandleDesc/ofMethod
    DirectMethodHandleDesc$Kind/STATIC
    cd-object-methods
    "bootstrap"
    (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
      ConstantDescs/CD_Object
      (into-array ClassDesc
                  [ConstantDescs/CD_MethodHandles_Lookup
                   ConstantDescs/CD_String
                   (ClassDesc/of "java.lang.invoke.TypeDescriptor")
                   ConstantDescs/CD_Class
                   ConstantDescs/CD_String
                   (.arrayType ConstantDescs/CD_MethodHandle)]))))

(def cd-util (ClassDesc/of "clojure.lang.Util"))
(def cd-ihasheq (ClassDesc/of "clojure.lang.IHashEq"))
(def mtd-util-equiv
  (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
    ConstantDescs/CD_boolean (into-array ClassDesc [ConstantDescs/CD_Object ConstantDescs/CD_Object])))

(def mtd-util-hasheq
  (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
    ConstantDescs/CD_int (into-array ClassDesc [ConstantDescs/CD_Object])))

(defn class->desc
  "Converts a java.lang.Class (primitive or reference) to a ClassDesc."
  ^ClassDesc [^Class cls]
  (ClassDesc/ofDescriptor (.descriptorString cls)))

(defn resolve-type-class
  "Resolves a Clojure type tag (symbol, Class, or protocol) to a java.lang.Class."
  ^Class [tag]
  (case tag
    (nil Object) Object
    byte    Byte/TYPE
    short   Short/TYPE
    int     Integer/TYPE
    long    Long/TYPE
    float   Float/TYPE
    double  Double/TYPE
    boolean Boolean/TYPE
    char    Character/TYPE
    (let [resolved (cond
                     (class? tag) tag
                     (symbol? tag) (resolve tag)
                     :else nil)]
      (cond
        (class? resolved) resolved
        (and (var? resolved) (map? @resolved) (class? (:on-interface @resolved)))
        (:on-interface @resolved)
        :else
        (throw
          (ex-info (str "Cannot resolve type tag: " tag) {:tag tag}))))))

(defn resolve-iface-or-proto
  "Resolves a symbol to a Java interface Class or a Clojure protocol's :on-interface Class."
  ^Class [sym]
  (let [cls (resolve-type-class sym)]
    (if (.isInterface cls)
      cls
      (throw (ex-info (str "Expected an interface or protocol, got class: " (.getName cls))
                      {:symbol sym :class cls})))))

(defn- return-for-typekind
  [^CodeBuilder code ^TypeKind tk]
  (case (.name tk)
    ("BYTE" "SHORT" "INT" "BOOLEAN" "CHAR") (.ireturn code)
    "LONG"   (.lreturn code)
    "FLOAT"  (.freturn code)
    "DOUBLE" (.dreturn code)
    (.areturn code)))

(defn- load-for-typekind
  [^CodeBuilder code ^TypeKind tk ^long slot]
  (case (.name tk)
    ("BYTE" "SHORT" "INT" "BOOLEAN" "CHAR") (.iload code slot)
    "LONG"   (.lload code slot)
    "FLOAT"  (.fload code slot)
    "DOUBLE" (.dload code slot)
    (.aload code slot)))

(defn- box-primitive-if-needed
  "Emits boxing bytecode if TypeKind is primitive so it can be passed to IFn.invoke(Object...)."
  [^CodeBuilder code ^TypeKind tk]
  (case (.name tk)
    "BYTE"    (.invokestatic code (ClassDesc/of "java.lang.Byte") "valueOf"
                             (^[ClassDesc ClassDesc/1] MethodTypeDesc/of (ClassDesc/of "java.lang.Byte") (into-array ClassDesc [ConstantDescs/CD_byte])))
    "SHORT"   (.invokestatic code (ClassDesc/of "java.lang.Short") "valueOf"
                             (^[ClassDesc ClassDesc/1] MethodTypeDesc/of (ClassDesc/of "java.lang.Short") (into-array ClassDesc [ConstantDescs/CD_short])))
    "INT"     (.invokestatic code (ClassDesc/of "java.lang.Integer") "valueOf"
                             (^[ClassDesc ClassDesc/1] MethodTypeDesc/of (ClassDesc/of "java.lang.Integer") (into-array ClassDesc [ConstantDescs/CD_int])))
    "LONG"    (.invokestatic code (ClassDesc/of "java.lang.Long") "valueOf"
                             (^[ClassDesc ClassDesc/1] MethodTypeDesc/of (ClassDesc/of "java.lang.Long") (into-array ClassDesc [ConstantDescs/CD_long])))
    "FLOAT"   (.invokestatic code (ClassDesc/of "java.lang.Float") "valueOf"
                             (^[ClassDesc ClassDesc/1] MethodTypeDesc/of (ClassDesc/of "java.lang.Float") (into-array ClassDesc [ConstantDescs/CD_float])))
    "DOUBLE"  (.invokestatic code (ClassDesc/of "java.lang.Double") "valueOf"
                             (^[ClassDesc ClassDesc/1] MethodTypeDesc/of (ClassDesc/of "java.lang.Double") (into-array ClassDesc [ConstantDescs/CD_double])))
    "BOOLEAN" (.invokestatic code (ClassDesc/of "java.lang.Boolean") "valueOf"
                             (^[ClassDesc ClassDesc/1] MethodTypeDesc/of (ClassDesc/of "java.lang.Boolean") (into-array ClassDesc [ConstantDescs/CD_boolean])))
    "CHAR"    (.invokestatic code (ClassDesc/of "java.lang.Character") "valueOf"
                             (^[ClassDesc ClassDesc/1] MethodTypeDesc/of (ClassDesc/of "java.lang.Character") (into-array ClassDesc [ConstantDescs/CD_char])))
    nil))

(defn- unbox-or-cast-arg
  "Converts an Object on top of the stack into the target Class (unboxing primitives or casting references)."
  [^CodeBuilder code ^Class target-cls]
  (let [tk (TypeKind/from (class->desc target-cls))]
    (case (.name tk)
      "BYTE"    (do (.checkcast code (ClassDesc/of "java.lang.Number"))
                    (.invokevirtual code (ClassDesc/of "java.lang.Number") "byteValue"
                                    (^[ClassDesc ClassDesc/1] MethodTypeDesc/of ConstantDescs/CD_byte (make-array ClassDesc 0))))
      "SHORT"   (do (.checkcast code (ClassDesc/of "java.lang.Number"))
                    (.invokevirtual code (ClassDesc/of "java.lang.Number") "shortValue"
                                    (^[ClassDesc ClassDesc/1] MethodTypeDesc/of ConstantDescs/CD_short (make-array ClassDesc 0))))
      "INT"     (do (.checkcast code (ClassDesc/of "java.lang.Number"))
                    (.invokevirtual code (ClassDesc/of "java.lang.Number") "intValue"
                                    (^[ClassDesc ClassDesc/1] MethodTypeDesc/of ConstantDescs/CD_int (make-array ClassDesc 0))))
      "LONG"    (do (.checkcast code (ClassDesc/of "java.lang.Number"))
                    (.invokevirtual code (ClassDesc/of "java.lang.Number") "longValue"
                                    (^[ClassDesc ClassDesc/1] MethodTypeDesc/of ConstantDescs/CD_long (make-array ClassDesc 0))))
      "FLOAT"   (do (.checkcast code (ClassDesc/of "java.lang.Number"))
                    (.invokevirtual code (ClassDesc/of "java.lang.Number") "floatValue"
                                    (^[ClassDesc ClassDesc/1] MethodTypeDesc/of ConstantDescs/CD_float (make-array ClassDesc 0))))
      "DOUBLE"  (do (.checkcast code (ClassDesc/of "java.lang.Number"))
                    (.invokevirtual code (ClassDesc/of "java.lang.Number") "doubleValue"
                                    (^[ClassDesc ClassDesc/1] MethodTypeDesc/of ConstantDescs/CD_double (make-array ClassDesc 0))))
      "BOOLEAN" (do (.checkcast code (ClassDesc/of "java.lang.Boolean"))
                    (.invokevirtual code (ClassDesc/of "java.lang.Boolean") "booleanValue"
                                    (^[ClassDesc ClassDesc/1] MethodTypeDesc/of ConstantDescs/CD_boolean (make-array ClassDesc 0))))
      "CHAR"    (do (.checkcast code (ClassDesc/of "java.lang.Character"))
                    (.invokevirtual code (ClassDesc/of "java.lang.Character") "charValue"
                                    (^[ClassDesc ClassDesc/1] MethodTypeDesc/of ConstantDescs/CD_char (make-array ClassDesc 0))))
      (when (not= target-cls Object)
        (.checkcast code (class->desc target-cls))))))

(defn- unbox-and-return
  "Unboxes or casts the Object returned by IFn.invoke and emits the proper return instruction."
  [^CodeBuilder code ^Class ret-cls]
  (if (= ret-cls Void/TYPE)
    (do (.pop code)
        (.return_ code))
    (do (unbox-or-cast-arg code ret-cls)
        (return-for-typekind code (TypeKind/from (class->desc ret-cls))))))

(defn find-interface-method
  "Finds the matching Method on the declared interfaces/protocols (or Object) by name and parameter count."
  ^Method [interfaces ^String mname ^long arg-count]
  (let [munged-name (munge mname)
        candidates  (-> (vec interfaces)
                        (conj Object)) ;; must be at the end!
        matches     (for [^Class iface candidates
                          ^Method m (.getMethods iface)
                          :when (and (= (.getName m) munged-name)
                                     (= (.getParameterCount m) arg-count)
                                     (not (Modifier/isStatic (.getModifiers m))))]
                      m)]
    (or (first matches)
        (throw (ex-info (str "No matching interface/protocol/Object method found for " mname
                             " (munged: " munged-name ") with " arg-count " args")
                        {:method mname :munged munged-name :arity arg-count :interfaces interfaces})))))

(defn- emit-object-method
  [^ClassBuilder cb ^ClassDesc this-cd ^String method-name ^MethodTypeDesc mtd ^ConstantDesc/1 bsm-args]
  (->> (fn [^CodeBuilder code]
         (.aload code 0) ;; push `this` onto the stack
         (case method-name
           "hashCode"
           (do
             (.invokevirtual code this-cd "hasheq"
                             (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                               ConstantDescs/CD_int (into-array ClassDesc [])))
             (.ireturn code))

           "equals"
           (do
             (.aload code 1) ;; push `obj` onto the stack
             (.invokevirtual code this-cd "equiv"
                             (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                               ConstantDescs/CD_boolean (into-array ClassDesc [ConstantDescs/CD_Object])))
             (.ireturn code))

           "toString"
           (let [indy-mtd (.insertParameterTypes mtd 0 (into-array ClassDesc [this-cd]))]
             (.invokedynamic code (DynamicCallSiteDesc/of bootstrap-method-handle method-name indy-mtd bsm-args))
             (.areturn code))))
       (.withMethodBody cb method-name mtd ClassFile/ACC_PUBLIC)))


#_(defn- emit-object-method
  [^ClassBuilder cb ^ClassDesc this-cd ^String method-name ^MethodTypeDesc mtd ^ConstantDesc/1 bsm-args]
  (let [indy-mtd (.insertParameterTypes mtd 0 (into-array ClassDesc [this-cd]))]
    (->> (fn [^CodeBuilder code]
           (.aload code 0)
           (when (= method-name "equals")
             (.aload code 1))
           (.invokedynamic code (DynamicCallSiteDesc/of bootstrap-method-handle method-name indy-mtd bsm-args))
           (case method-name
             "equals"   (.ireturn code)
             "hashCode" (.ireturn code)
             "toString" (.areturn code)))
         (.withMethodBody cb method-name mtd ClassFile/ACC_PUBLIC))))

(defn- emit-ilookup-methods
  [^ClassBuilder cb ^ClassDesc this-cd comp-list]
  ;; 1. Object valAt(Object key) -> this.valAt(key, null)
  (let [val-at-1 (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                   ConstantDescs/CD_Object (into-array ClassDesc [ConstantDescs/CD_Object]))
        val-at-2 (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                   ConstantDescs/CD_Object (into-array ClassDesc [ConstantDescs/CD_Object ConstantDescs/CD_Object]))]
    (->> (fn [^CodeBuilder code]
           (.aload code 0)
           (.aload code 1)
           (.aconst_null code)
           (.invokevirtual code this-cd "valAt" val-at-2)
           (.areturn code))
         (.withMethodBody cb "valAt" val-at-1 ClassFile/ACC_PUBLIC))

    ;; 2. Object valAt(Object key, Object notFound)
    (->> (fn [^CodeBuilder code]
           (doseq [{:keys [^String name ^ClassDesc cd ^TypeKind tk]} comp-list
                   :let [next-label (.newLabel code)]]
             (.aload code 1)
             (.getstatic code this-cd (str "__kw_" name) cd-keyword)
             (.if_acmpne code next-label)
             (.aload code 0)
             (.getfield code this-cd name cd)
             (box-primitive-if-needed code tk)
             (.areturn code)
             (.labelBinding code next-label))
           (.aload code 2)
           (.areturn code))
         (.withMethodBody cb "valAt" val-at-2 ClassFile/ACC_PUBLIC))))

(defn- emit-associative-methods
  [^ClassBuilder cb ^ClassDesc this-cd comp-list ^MethodTypeDesc full-ctor-mtd]
  (let [contains-mtd (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                       ConstantDescs/CD_boolean (into-array ClassDesc [ConstantDescs/CD_Object]))
        entry-mtd    (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                       cd-imape (into-array ClassDesc [ConstantDescs/CD_Object]))
        assoc-mtd    (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                       cd-associative (into-array ClassDesc [ConstantDescs/CD_Object ConstantDescs/CD_Object]))
        mape-of-mtd  (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                       cd-mape (into-array ClassDesc [ConstantDescs/CD_Object ConstantDescs/CD_Object]))]
    ;;  boolean containsKey(Object key)
    (->> (fn [^CodeBuilder code]
           (doseq [{:keys [^String name]} comp-list
                   :let [next-label (.newLabel code)]]
             (.aload code 1)
             (.getstatic code this-cd (str "__kw_" name) cd-keyword)
             (.if_acmpne code next-label)
             (.iconst_1 code)
             (.ireturn code)
             (.labelBinding code next-label))
           (.iconst_0 code)
           (.ireturn code))
         (.withMethodBody cb "containsKey" contains-mtd ClassFile/ACC_PUBLIC))

    ;; IMapEntry entryAt(Object key)
    (->> (fn [^CodeBuilder code]
           (doseq [{:keys [^String name ^ClassDesc cd tk]} comp-list
                   :let [next-label (.newLabel code)
                         kw-name (str "__kw_" name)]]
             (.aload code 1)
             (.getstatic code this-cd kw-name cd-keyword)
             (.if_acmpne code next-label)
             (.getstatic code this-cd kw-name cd-keyword)
             (.aload code 0)
             (.getfield code this-cd name cd)
             (box-primitive-if-needed code tk)
             (.invokestatic code cd-mape "create" mape-of-mtd)
             (.areturn code)
             (.labelBinding code next-label))
           (.aconst_null code)
           (.areturn code))
         (.withMethodBody cb "entryAt" entry-mtd ClassFile/ACC_PUBLIC))

    ;; Associative assoc(Object key, Object val)
    (->> (fn [^CodeBuilder code]
           (doseq [[target-idx {:keys [^String name]}] (map-indexed vector comp-list)
                   :let [next-label (.newLabel code)]]
             (.aload code 1)
             (.getstatic code this-cd (str "__kw_" name) cd-keyword)
             (.if_acmpne code next-label)
             ;; Instantiate new ThisRecord(field0, ..., newVal, ..., fieldN, this.__meta)
             (.new_ code this-cd)
             (.dup code)
             (doseq [[idx {:keys [^String name ^Class cls ^ClassDesc cd]}] (map-indexed vector comp-list)]
               (if (= idx target-idx)
                 (do (.aload code 2)
                     (unbox-or-cast-arg code cls))
                 (do (.aload code 0)
                     (.getfield code this-cd name cd))))
             ;; Push existing __meta field as final constructor arg
             (.aload code 0)
             (.getfield code this-cd "__meta" cd-ipmap)
             (.invokespecial code this-cd ConstantDescs/INIT_NAME full-ctor-mtd)
             (.areturn code)
             (.labelBinding code next-label))
           ;; Unknown key -> throw IllegalArgumentException
           (.new_ code cd-iae)
           (.dup code)
           (.loadConstant code "Cannot assoc unknown key onto fixed-field record")
           (.invokespecial code cd-iae ConstantDescs/INIT_NAME
                           (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                             ConstantDescs/CD_void (into-array ClassDesc [ConstantDescs/CD_String])))
           (.athrow code))
         (.withMethodBody cb "assoc" assoc-mtd ClassFile/ACC_PUBLIC))

    ;; IPersistentCollection.cons(Object o) -> delegate to RT/conj or MapEntry
    ;;  supports IMapEntry and 2-element IPersistentVector
    (->> (fn [^CodeBuilder code]
           (let [check-vec (.newLabel code)
                 throw-uoe (.newLabel code)]
             ;; Branch 1: IMapEntry
             (.aload code 1)
             (.instanceOf code cd-imape)
             (.ifeq code check-vec)
             (.aload code 0)
             (.aload code 1)
             (.checkcast code cd-imape)
             (.invokeinterface code cd-imape "key"
                               (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                                 ConstantDescs/CD_Object (make-array ClassDesc 0)))
             (.aload code 1)
             (.checkcast code cd-imape)
             (.invokeinterface code cd-imape "val"
                               (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                                 ConstantDescs/CD_Object (make-array ClassDesc 0)))
             (.invokevirtual code this-cd "assoc" assoc-mtd)
             (.areturn code)

             ;; Branch 2: 2-element IPersistentVector (e.g. [:y 42.0])
             (.labelBinding code check-vec)
             (.aload code 1)
             (.instanceOf code cd-ipvec)
             (.ifeq code throw-uoe)
             (.aload code 1)
             (.checkcast code cd-ipvec)
             (.invokeinterface code cd-ipvec "count"
                               (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                                 ConstantDescs/CD_int (make-array ClassDesc 0)))
             (.iconst_2 code)
             (.if_icmpne code throw-uoe)
             (.aload code 0)
             (.aload code 1)
             (.checkcast code cd-ipvec)
             (.iconst_0 code)
             (.invokeinterface code cd-ipvec "nth"
                               (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                                 ConstantDescs/CD_Object (into-array ClassDesc [ConstantDescs/CD_int])))
             (.aload code 1)
             (.checkcast code cd-ipvec)
             (.iconst_1 code)
             (.invokeinterface code cd-ipvec "nth"
                               (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                                 ConstantDescs/CD_Object (into-array ClassDesc [ConstantDescs/CD_int])))
             (.invokevirtual code this-cd "assoc" assoc-mtd)
             (.areturn code)

             ;; Fallback: throw UnsupportedOperationException
             (.labelBinding code throw-uoe)
             (.new_ code cd-uoe)
             (.dup code)
             (.loadConstant code "conj on fixed-field record requires a MapEntry or 2-element vector")
             (.invokespecial code cd-uoe ConstantDescs/INIT_NAME
                             (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                               ConstantDescs/CD_void (into-array ClassDesc [ConstantDescs/CD_String])))
             (.athrow code)))
         (.withMethodBody cb "cons"
                          (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                            cd-ipcoll (into-array ClassDesc [ConstantDescs/CD_Object]))
                          ClassFile/ACC_PUBLIC))


    ;; 5. IPersistentCollection.empty() -> UnsupportedOperationException (fixed-field records cannot be emptied)
    (->> (fn [^CodeBuilder code]
           (.new_ code cd-uoe)
           (.dup code)
           (.loadConstant code "Cannot call empty on a fixed-field record")
           (.invokespecial code cd-uoe ConstantDescs/INIT_NAME
                           (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                             ConstantDescs/CD_void (into-array ClassDesc [ConstantDescs/CD_String])))
           (.athrow code))
         (.withMethodBody cb "empty"
                     (^[ClassDesc ClassDesc/1] MethodTypeDesc/of cd-ipcoll (make-array ClassDesc 0))
                     ClassFile/ACC_PUBLIC))

    ;; 6. IPersistentCollection.equiv(Object o) -> delegate to this.equals(o)
    (.withMethodBody cb "equiv"
                     (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                       ConstantDescs/CD_boolean (into-array ClassDesc [ConstantDescs/CD_Object]))
                     ClassFile/ACC_PUBLIC
                     (fn [^CodeBuilder code]
                       (let [not-same-ref   (.newLabel code)
                             is-instance    (.newLabel code)
                             compare-fields (.newLabel code)
                             return-false   (.newLabel code)
                             other-slot     2   ;; slot 0 = this, slot 1 = obj (Object), slot 2 = other (this-cd)
                             h1-slot        3   ;; int this._hasheq
                             h2-slot        4]  ;; int other._hasheq

                         ;; 1. Fast path: if (this == obj) return true;
                         (.aload code 0)
                         (.aload code 1)
                         (.if_acmpne code not-same-ref)
                         (.iconst_1 code)
                         (.ireturn code)

                         ;; 2. Type check: if (!(obj instanceof ThisRecord)) return false;
                         (.labelBinding code not-same-ref)
                         (.aload code 1)
                         (.instanceOf code this-cd)
                         (.ifne code is-instance)
                         (.iconst_0 code)
                         (.ireturn code)

                         ;; 3. Cast obj to ThisRecord and store in slot 2
                         (.labelBinding code is-instance)
                         (.aload code 1)
                         (.checkcast code this-cd)
                         (.astore code other-slot)

                         ;; 4. Fast-path reject: if both _hasheq != 0 and h1 != h2 -> return false
                         (.aload code 0)
                         (.getfield code this-cd "_hasheq" ConstantDescs/CD_int)
                         (.istore code h1-slot)

                         (.iload code h1-slot)
                         (.ifeq code compare-fields) ;; if h1 == 0, skip straight to field comparison

                         (.aload code other-slot)
                         (.getfield code this-cd "_hasheq" ConstantDescs/CD_int)
                         (.istore code h2-slot)

                         (.iload code h2-slot)
                         (.ifeq code compare-fields) ;; if h2 == 0, skip straight to field comparison

                         (.iload code h1-slot)
                         (.iload code h2-slot)
                         (.if_icmpne code return-false) ;; both non-zero and unequal -> return false!

                         ;; 5. Compare every field using clojure.lang.Util.equiv(a, b)
                         (.labelBinding code compare-fields)
                         (doseq [{:keys [name cd tk]} comp-list] ;; assuming `desc` is ClassDesc for each field
                           (.aload code 0)
                           (.getfield code this-cd name cd)
                           (box-primitive-if-needed code tk)

                           (.aload code other-slot)
                           (.getfield code this-cd name cd)
                           (box-primitive-if-needed code tk)

                           (.invokestatic code cd-util "equiv" mtd-util-equiv)
                           (.ifeq code return-false))

                         ;; All fields matched -> return true
                         (.iconst_1 code)
                         (.ireturn code)

                         ;; Any mismatch -> return false
                         (.labelBinding code return-false)
                         (.iconst_0 code)
                         (.ireturn code))))
    ))

(defn- emit-hasheq-methods [])


(defn- emit-counted-and-seqable-methods
  [^ClassBuilder cb ^ClassDesc this-cd comp-list]
  (let [n (count comp-list)]
    ;; 1. int count()
    (.withMethodBody cb "count"
                     (^[ClassDesc ClassDesc/1] MethodTypeDesc/of ConstantDescs/CD_int (make-array ClassDesc 0))
                     ClassFile/ACC_PUBLIC
                     (fn [^CodeBuilder code]
                       (.loadConstant code (int n))
                       (.ireturn code)))

    ;; 2. ISeq seq()
    (.withMethodBody cb "seq"
                     (^[ClassDesc ClassDesc/1] MethodTypeDesc/of cd-iseq (make-array ClassDesc 0))
                     ClassFile/ACC_PUBLIC
                     (fn [^CodeBuilder code]
                       (if (zero? n)
                         (do (.aconst_null code)
                             (.areturn code))
                         (let [create-mtd (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                                            cd-pam
                                            (into-array ClassDesc [(.arrayType ConstantDescs/CD_Object)]))
                               seq-mtd    (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                                            cd-iseq (make-array ClassDesc 0))]
                           ;; Allocate Object[2 * n]
                           (.loadConstant code (int (* 2 n)))
                           (.anewarray code ConstantDescs/CD_Object)
                           ;; Populate [kw0, val0, kw1, val1, ...]
                           (doseq [[idx {:keys [^String name ^ClassDesc cd ^TypeKind tk]}] (map-indexed vector comp-list)]
                             (let [base (* 2 idx)]
                               ;; arr[2*idx] = __kw_<name>
                               (.dup code)
                               (.loadConstant code (int base))
                               (.getstatic code this-cd (str "__kw_" name) cd-keyword)
                               (.aastore code)
                               ;; arr[2*idx + 1] = boxed(this.<name>)
                               (.dup code)
                               (.loadConstant code (int (inc base)))
                               (.aload code 0)
                               (.getfield code this-cd name cd)
                               (box-primitive-if-needed code tk)
                               (.aastore code)))
                           ;; Return PersistentArrayMap.createAsIfByAssoc(arr).seq()
                           (.invokestatic code cd-pam "createAsIfByAssoc" create-mtd)
                           (.invokevirtual code cd-pam "seq" seq-mtd)
                           (.areturn code)))))))

(defn- emit-iobj-methods
  [^ClassBuilder cb ^ClassDesc this-cd comp-list ^MethodTypeDesc full-ctor-mtd]
  ;; 1. IPersistentMap meta()
  (.withMethodBody cb "meta"
                   (^[ClassDesc ClassDesc/1] MethodTypeDesc/of cd-ipmap (make-array ClassDesc 0))
                   ClassFile/ACC_PUBLIC
                   (fn [^CodeBuilder code]
                     (.aload code 0)
                     (.getfield code this-cd "__meta" cd-ipmap)
                     (.areturn code)))

  ;; 2. IObj withMeta(IPersistentMap meta)
  (.withMethodBody cb "withMeta"
                   (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                     cd-iobj (into-array ClassDesc [cd-ipmap]))
                   ClassFile/ACC_PUBLIC
                   (fn [^CodeBuilder code]
                     (.new_ code this-cd)
                     (.dup code)
                     (doseq [{:keys [^String name ^ClassDesc cd]} comp-list]
                       (.aload code 0)
                       (.getfield code this-cd name cd))
                     (.aload code 1)
                     (.invokespecial code this-cd ConstantDescs/INIT_NAME full-ctor-mtd)
                     (.areturn code))))

(defn- emit-static-create-method
  "Emits `public static ThisRecord create(IPersistentMap m)` for Clojure #Record{...} reader round-tripping."
  [^ClassBuilder cb ^ClassDesc this-cd comp-list ^MethodTypeDesc full-ctor-mtd]
  (let [create-mtd (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                     this-cd (into-array ClassDesc [cd-ipmap]))
        val-at-mtd (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                     ConstantDescs/CD_Object (into-array ClassDesc [ConstantDescs/CD_Object]))
        rt-meta-mtd (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                      cd-ipmap (into-array ClassDesc [ConstantDescs/CD_Object]))]
    (.withMethodBody cb "create" create-mtd (bit-or ClassFile/ACC_PUBLIC ClassFile/ACC_STATIC)
                     (fn [^CodeBuilder code]
                       (.new_ code this-cd)
                       (.dup code)
                       ;; Extract each component from `m` (slot 0) via ILookup.valAt(__kw_<name>)
                       (doseq [{:keys [^String name ^Class cls]} comp-list]
                         (.aload code 0)
                         (.getstatic code this-cd (str "__kw_" name) cd-keyword)
                         (.invokeinterface code cd-ipmap "valAt" val-at-mtd)
                         (unbox-or-cast-arg code cls))
                       ;; Preserve map metadata: RT/meta(m)
                       (.aload code 0)
                       (.invokestatic code cd-rt "meta" rt-meta-mtd)
                       (.invokespecial code this-cd ConstantDescs/INIT_NAME full-ctor-mtd)
                       (.areturn code)))))



(defn build-record-bytes
  "Generates JVM bytecode for a Java record implementing optional interfaces."
  ^bytes [^String fqcn components interfaces methods]
  (let [this-cd (ClassDesc/of fqcn)
        comp-list (mapv (fn [{:keys [name cls]}]
                          (let [cd (class->desc cls)]
                            {:name ^String name
                             :cls  ^Class cls
                             :cd   cd
                             :tk   (TypeKind/from cd)}))
                        components)
        names-str (str/join ";" (map :name comp-list))
        getter-handles (into-array ConstantDesc
                                   (map (fn [{:keys [name cd]}]
                                          (MethodHandleDesc/ofField
                                            DirectMethodHandleDesc$Kind/GETTER
                                            this-cd name cd))
                                        comp-list))
        bsm-args (into-array ConstantDesc (concat [this-cd names-str] getter-handles))]
    (-> (ClassFile/of)
        (.build
          this-cd
          (fn [^ClassBuilder cb]
            (let [^AccessFlag/1 flags (into-array AccessFlag [AccessFlag/PUBLIC AccessFlag/FINAL])
                  all-ifaces (into [cd-irecord cd-associative cd-counted cd-seqable cd-iobj cd-ihasheq]
                                   (map class->desc interfaces))
                  ctor-mtd (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                             ConstantDescs/CD_void
                             (into-array ClassDesc (map :cd comp-list)))
                  full-ctor-mtd (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                                  ConstantDescs/CD_void
                                  (into-array ClassDesc (conj (mapv :cd comp-list) cd-ipmap)))]
              ;; 1. Class header + interfaces
              (.withFlags cb flags)
              (.withSuperclass cb cd-record)
              (.withInterfaceSymbols cb ^List all-ifaces)
              ;; 1. Hidden __meta field (NOT added to RecordAttribute or bsm-args!)
              (.withField cb "__meta" cd-ipmap (bit-or ClassFile/ACC_PRIVATE ClassFile/ACC_FINAL))
              (.withField cb "_hasheq" ConstantDescs/CD_int ClassFile/ACC_PRIVATE)

              ;; 2. RecordAttribute
              (.with cb
                     ^ClassElement
                     (RecordAttribute/of
                       ^List (mapv (fn [{:keys [name cd]}]
                                     (RecordComponentInfo/of ^String name ^ClassDesc cd (List/of)))
                                   comp-list)))

              ;; 3. Record component backing fields
              (doseq [{:keys [^String name ^ClassDesc cd]} comp-list]
                (.withField cb name cd (bit-or ClassFile/ACC_PRIVATE ClassFile/ACC_FINAL)))

              ;; 4. Static IFn backing fields for interface methods
              (doseq [{:keys [field-name]} methods]
                (.withField cb ^String field-name cd-ifn (bit-or ClassFile/ACC_PRIVATE ClassFile/ACC_STATIC ClassFile/ACC_FINAL)))

              ;; Static Keyword fields: __kw_<name>
              (doseq [{:keys [^String name]} comp-list]
                (.withField cb (str "__kw_" name) cd-keyword (bit-or ClassFile/ACC_PRIVATE ClassFile/ACC_STATIC ClassFile/ACC_FINAL)))

              ;; Static initializer <clinit>
              (->> (fn [^CodeBuilder code]
                     (let [intern-mtd (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                                        cd-keyword
                                        (into-array ClassDesc [ConstantDescs/CD_String]))]
                       (doseq [{:keys [^String name]} comp-list]
                         (.loadConstant code name)
                         (.invokestatic code cd-keyword "intern" intern-mtd)
                         (.putstatic code this-cd (str "__kw_" name) cd-keyword))

                       ;; look up each Var via clojure.lang.RT/var and dereference it,
                       ;; then store it into the record's private static final IFn field
                       (let [rt-var-mtd (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                                          cd-var
                                          (into-array ClassDesc [ConstantDescs/CD_String ConstantDescs/CD_String]))
                             var-get-mtd (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                                           ConstantDescs/CD_Object (make-array ClassDesc 0))]
                         (doseq [{:keys [^String field-name ^String ns-str ^String var-name]} methods]
                           (.loadConstant code ns-str)
                           (.loadConstant code var-name)
                           (.invokestatic code cd-rt "var" rt-var-mtd)
                           (.invokevirtual code cd-var "get" var-get-mtd)
                           (.checkcast code cd-ifn)
                           (.putstatic code this-cd field-name cd-ifn)))
                       (.return_ code)))
                   (.withMethodBody cb ConstantDescs/CLASS_INIT_NAME
                                    (^[ClassDesc ClassDesc/1] MethodTypeDesc/of ConstantDescs/CD_void (make-array ClassDesc 0))
                                    ClassFile/ACC_STATIC))

              ;; Full constructor: (comp0, ..., compN, IPersistentMap __meta)
              (->> (fn [^CodeBuilder code]
                     (.aload code 0)
                     (.invokespecial code cd-record ConstantDescs/INIT_NAME
                                     (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                                       ConstantDescs/CD_void (make-array ClassDesc 0)))
                     (let [meta-slot (loop [slot 1
                                            [comp & more] comp-list]
                                       (if comp
                                         (let [{:keys [^String name ^ClassDesc cd ^TypeKind tk]} comp]
                                           (.aload code 0)
                                           (load-for-typekind code tk slot)
                                           (.putfield code this-cd name cd)
                                           (recur (+ slot (.slotSize tk)) more))
                                         slot))]
                       (.aload code 0)
                       (.aload code meta-slot)
                       (.putfield code this-cd "__meta" cd-ipmap))
                     (.return_ code))
                   (.withMethodBody cb ConstantDescs/INIT_NAME full-ctor-mtd ClassFile/ACC_PUBLIC))

              ;;  Canonical constructor: (comp0, ..., compN) -> delegates to full constructor with null __meta
              (->> (fn [^CodeBuilder code]
                     (.aload code 0)
                     (loop [slot 1
                            [comp & more] comp-list]
                       (when comp
                         (let [{:keys [^TypeKind tk]} comp]
                           (load-for-typekind code tk slot)
                           (recur (+ slot (.slotSize tk)) more))))
                     (.aconst_null code)
                     (.invokespecial code this-cd ConstantDescs/INIT_NAME full-ctor-mtd)
                     (.return_ code))
                   (.withMethodBody cb ConstantDescs/INIT_NAME ctor-mtd ClassFile/ACC_PUBLIC))

              ;; Record component accessors
              (doseq [{:keys [^String name ^ClassDesc cd ^TypeKind tk]} comp-list
                      :let [acc-mtd (^[ClassDesc ClassDesc/1] MethodTypeDesc/of cd (make-array ClassDesc 0))]]
                (->> (fn [^CodeBuilder code]
                       (.aload code 0)
                       (.getfield code this-cd name cd)
                       (return-for-typekind code tk))
                     (.withMethodBody cb name acc-mtd ClassFile/ACC_PUBLIC)))

              ;; 7. Clojure-related methods
              (emit-ilookup-methods cb this-cd comp-list)
              (emit-counted-and-seqable-methods cb this-cd comp-list)
              (emit-associative-methods cb this-cd comp-list full-ctor-mtd)
              ;;(emit-hasheq-methods cb this-cd comp-list)
              (emit-iobj-methods cb this-cd comp-list full-ctor-mtd)
              (emit-static-create-method cb this-cd comp-list full-ctor-mtd)

              (.withMethodBody cb "hasheq"
                               (^[ClassDesc ClassDesc/1] MethodTypeDesc/of ConstantDescs/CD_int (into-array ClassDesc []))
                               ClassFile/ACC_PUBLIC
                               (fn [^CodeBuilder code]
                                 (let [compute-label (.newLabel code)
                                       hash-slot     1] ;; slot 0 = this, slot 1 = cached int h

                                   ;; 1. int h = this._hasheq;
                                   (.aload code 0)
                                   (.getfield code this-cd "_hasheq" ConstantDescs/CD_int)
                                   (.istore code hash-slot)

                                   ;; 2. if (h == 0) goto compute;
                                   (.iload code hash-slot)
                                   (.ifeq code compute-label)

                                   ;; 3. return h;
                                   (.iload code hash-slot)
                                   (.ireturn code)

                                   ;; 4. Compute hash
                                   (.labelBinding code compute-label)
                                   (.iconst_1 code)
                                   (doseq [{:keys [name cd tk]} comp-list]
                                     (.bipush code 31)
                                     (.imul code)     ;; result * 31
                                     (.aload code 0)
                                     (.getfield code this-cd name cd)
                                     (box-primitive-if-needed code tk)
                                     (.invokestatic code cd-util "hasheq" mtd-util-hasheq)
                                     (.iadd code))    ;; (result * 31) + Util.hasheq(field)
                                   (.istore code hash-slot)

                                   ;; 5. this._hasheq = h; return h;
                                   (.aload code 0)
                                   (.iload code hash-slot)
                                   (.putfield code this-cd "_hasheq" ConstantDescs/CD_int)
                                   (.iload code hash-slot)
                                   (.ireturn code))))


              ;; Object methods (equals, hashCode, toString)
              (let [overridden (into #{} (map :name) methods)]
                (when-not (contains? overridden "equals")
                  (emit-object-method cb this-cd "equals"
                                      (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                                        ConstantDescs/CD_boolean (into-array ClassDesc [ConstantDescs/CD_Object]))
                                      bsm-args))
                (when-not (contains? overridden "hashCode")
                  (emit-object-method cb this-cd "hashCode"
                                      (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                                        ConstantDescs/CD_int (make-array ClassDesc 0))
                                      bsm-args))
                (when-not (contains? overridden "toString")
                  (emit-object-method cb this-cd "toString"
                                      (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                                        ConstantDescs/CD_String (make-array ClassDesc 0))
                                      bsm-args)))

              ;; Interface method bridges
              (doseq [{:keys [^String field-name ^Method java-method]} methods
                      :let [mname (.getName java-method)
                            param-classes (.getParameterTypes java-method)
                            param-cds (into-array ClassDesc (map class->desc param-classes))
                            ret-cls (.getReturnType java-method)
                            mtd (^[ClassDesc ClassDesc/1] MethodTypeDesc/of (class->desc ret-cls) param-cds)
                            invoke-params (into-array ClassDesc (repeat (inc (count param-classes)) ConstantDescs/CD_Object))
                            invoke-mtd (^[ClassDesc ClassDesc/1] MethodTypeDesc/of ConstantDescs/CD_Object invoke-params)]]
                (->> (fn [^CodeBuilder code]
                       (.getstatic code this-cd field-name cd-ifn)
                       (.aload code 0)
                       (loop [slot 1
                              [pcls & more] param-classes]
                         (when pcls
                           (let [tk (TypeKind/from (class->desc pcls))]
                             (load-for-typekind code tk slot)
                             (box-primitive-if-needed code tk)
                             (recur (+ slot (.slotSize tk)) more))))
                       (.invokeinterface code cd-ifn "invoke" invoke-mtd)
                       (unbox-and-return code ret-cls))
                     (.withMethodBody cb mname mtd ClassFile/ACC_PUBLIC)))))))))

(defmacro defjrecord
  "Defines a true JVM record class with optional interface/protocol implementations."
  [rec-name fields & specs]
  (let [ns-sym     (ns-name *ns*)
        ns-str     (str ns-sym)
        ns-part    (str/replace ns-str "-" "_")
        fqcn       (str ns-part "." rec-name)
        fqcn-sym   (symbol fqcn)
        pos-ctor   (symbol (str "->" rec-name))
        map-ctor   (symbol (str "map->" rec-name))
        field-kws  (mapv keyword fields)
        comp-specs (mapv (fn [f]
                           {:name (munge (str f))
                            :kw   (str f)
                            :tag  (list 'quote (:tag (meta f) 'Object))})
                         fields)
        {:keys [interfaces methods]}
        (reduce (fn [acc item]
                  (if (symbol? item)
                    (update acc :interfaces conj item)
                    (let [[mname params & body] item
                          idx        (count (:methods acc))
                          field-name (str "__fn_" (munge (str mname)) "_" idx)
                          var-sym    (symbol (str rec-name field-name))]
                      (update acc :methods conj
                              {:name       (str mname)
                               :params     params
                               :body       body
                               :field-name field-name
                               :var-sym    var-sym
                               :ns-str     ns-str
                               :var-name   (str var-sym)}))))
                {:interfaces []
                 :methods []}
                specs)
        interfaces (vec (remove #{'Object 'java.lang.Object} interfaces))]
    `(do
       ;; 1. Generate bytecode, write .class if AOT-compiling, and define class in DynamicClassLoader
       (let [resolved-comps#   (mapv (fn [c#] {:name (:name c#)
                                               :cls  (resolve-type-class (:tag c#))})
                                     ~comp-specs)
             resolved-ifaces#  (mapv resolve-iface-or-proto '~interfaces)
             method-specs#     ~(mapv
                                  (fn [{:keys [name params field-name ns-str var-name]}]
                                    {:name       name
                                     :arity      (dec (count params))
                                     :field-name field-name
                                     :ns-str     ns-str
                                     :var-name   var-name})
                                  methods)
             resolved-methods# (mapv
                                 (fn [m#]
                                   (->> (find-interface-method resolved-ifaces# (:name m#) (:arity m#))
                                        (assoc m# :java-method)))
                                 method-specs#)
             bytecode#         (build-record-bytes ~fqcn resolved-comps# resolved-ifaces# resolved-methods#)
             internal-name#    ~(str/replace fqcn "." "/")
             base-cl#          (RT/baseLoader)
             ^DynamicClassLoader cl# (if (instance? DynamicClassLoader base-cl#)
                                       base-cl#
                                       (DynamicClassLoader. base-cl#))]
         (when *compile-files*
           (Compiler/writeClassFile internal-name# bytecode#))

         (.defineClass cl# ~fqcn bytecode# nil))

       ;; Import the newly defined record class so method bodies & constructors can type-hint it
       (import (quote ~fqcn-sym))

       ;; Forward-declare positional and map constructors so inline method bodies can call them
       (declare ~pos-ctor ~map-ctor)

       ;; Emit top-level private Vars for each interface/protocol method (compiled normally during AOT)
       ~@(for [{:keys [params body var-sym]} methods
               :let [this-sym     (with-meta (first params) {:tag fqcn-sym})
                     typed-params (into [this-sym] (rest params))
                     param-set    (set (map name params))
                     field-binds  (mapcat (fn [f]
                                            (when-not (contains? param-set (name f))
                                              (let [clean-f (with-meta f nil)]
                                                [clean-f `(. ~this-sym ~clean-f)])))
                                          fields)]]
           `(def ~(with-meta var-sym {:private true})
              (fn ~typed-params
                (let [~@field-binds]
                  ~@body))))


       ;; 4. Emit positional and map constructors
       (defn ~(with-meta pos-ctor {:tag rec-name}) [~@fields] (new ~fqcn-sym ~@fields))
       (defn ~(with-meta map-ctor {:tag rec-name}) [~'m] (new ~fqcn-sym ~@(map (fn [kw] `(~kw ~'m)) field-kws)))

       (defmethod clojure.core/print-method ~fqcn-sym [~'rec  ~(with-meta 'w {:tag 'java.io.Writer})]
         (.write ~'w ~(str "#" fqcn))
         (clojure.core/print-method (into {} ~'rec) ~'w))

       (defmethod clojure.core/print-dup ~fqcn-sym [~'rec ~(with-meta 'w {:tag 'java.io.Writer})]
         (.write ~'w ~(str "#" fqcn))
         (clojure.core/print-dup (into {} ~'rec) ~'w))

       ~fqcn-sym)))

(comment

  (defprotocol Describable
    (describe [this tag]))

  (defjrecord Item [^String title ^long qty]
    Describable
    (describe [this tag] (str tag ": " title " x" qty))
    Object
    (toString [this] (str title "(" qty ")")))

  (let [a (->Item "Widget" 3)
        b (assoc a :qty 5)
        {:keys [title qty]} b]
    {:is-record?   (record? b)
     :java-record? (.isRecord (class b))
     :lookup       (:title b)
     :destructured [title qty]
     :count        (count b)
     :seq          (seq b)
     :protocol     (describe b "STOCK")
     :custom-str   (str b)})

  (def r1 (with-meta (->Item "Widget" 3) {:source :db}))
  (def r2 (read-string (pr-str r1)))

  (pr-str r1)
  ;; => "#your_ns.Item{:title \"Widget\", :qty 3}"


  (= r1 r2)        ;; => true
  (instance? Item r2) ;; => true



  )

