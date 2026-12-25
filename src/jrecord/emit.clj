(ns jrecord.emit
  (:require [jrecord.descriptors :as desc])
  (:import [java.lang.classfile ClassBuilder ClassFile CodeBuilder TypeKind]
           [java.lang.constant ClassDesc ConstantDesc ConstantDescs DynamicCallSiteDesc MethodTypeDesc]
           [java.lang.reflect Method]))

(set! *warn-on-reflection* true)

(defn return-for-typekind
  [^CodeBuilder code ^TypeKind tk]
  (case (.name tk)
    ("BYTE" "SHORT" "INT" "BOOLEAN" "CHAR") (.ireturn code)
    "LONG"   (.lreturn code)
    "FLOAT"  (.freturn code)
    "DOUBLE" (.dreturn code)
    (.areturn code)))

(defn load-for-typekind
  [^CodeBuilder code ^TypeKind tk ^long slot]
  (case (.name tk)
    ("BYTE" "SHORT" "INT" "BOOLEAN" "CHAR") (.iload code slot)
    "LONG"   (.lload code slot)
    "FLOAT"  (.fload code slot)
    "DOUBLE" (.dload code slot)
    (.aload code slot)))

(defn autobox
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

(defn unbox-or-cast
  "Converts an Object on top of the stack into the target Class (unboxing primitives or casting references)."
  [^CodeBuilder code ^Class target-cls]
  (let [cl-desc (desc/of-class target-cls)
        tk (TypeKind/from cl-desc)]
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
        (.checkcast code cl-desc)))))

(defn unbox-and-return
  "Unboxes or casts the Object returned by IFn.invoke and emits the proper return instruction."
  [^CodeBuilder code ^Class ret-cls]
  (if (= ret-cls Void/TYPE)
    (do (.pop code)
        (.return_ code))
    (do (unbox-or-cast code ret-cls)
        (return-for-typekind code (TypeKind/from (desc/of-class ret-cls))))))
;; --------------------------------------------------------------------------
(defn with-component-fields
  ^ClassBuilder [cb ^ClassDesc this-cd comp-list]
  (let [priv-final        (bit-or ClassFile/ACC_PRIVATE ClassFile/ACC_FINAL)
        priv-static-final (bit-or ClassFile/ACC_PRIVATE ClassFile/ACC_STATIC ClassFile/ACC_FINAL)]
    (reduce
      (fn [^ClassBuilder cb {:keys [^String name ^ClassDesc cd ^TypeKind tk]}]
        (let [acc-mtd (^[ClassDesc ClassDesc/1] MethodTypeDesc/of cd (make-array ClassDesc 0))]
          (-> cb
              ;; Record component backing fields
              (.withField name cd priv-final)
              ;; Static Keyword fields: __kw_<name>
              (.withField (str "__kw_" name) desc/cd-keyword priv-static-final)
              ;; Component accessor
              (->> (fn [^CodeBuilder code]
                     (.aload code 0)
                     (.getfield code this-cd name cd)
                     (return-for-typekind code tk))
                   (.withMethodBody cb name acc-mtd ClassFile/ACC_PUBLIC)))))
      cb
      comp-list)))

(defn with-methods
  ^ClassBuilder [cb ^ClassDesc this-cd methods]
  (let [flags (bit-or ClassFile/ACC_PRIVATE ClassFile/ACC_STATIC ClassFile/ACC_FINAL)]
    (reduce
      (fn [^ClassBuilder cb {:keys [^String field-name ^Method java-method]}]
        (let [mname (.getName java-method)
              param-classes (.getParameterTypes java-method)
              param-cds (into-array ClassDesc (map desc/of-class param-classes))
              ret-cls (.getReturnType java-method)
              mtd (^[ClassDesc ClassDesc/1] MethodTypeDesc/of (desc/of-class ret-cls) param-cds)
              invoke-params (into-array ClassDesc (repeat (inc (count param-classes)) ConstantDescs/CD_Object))
              invoke-mtd (^[ClassDesc ClassDesc/1] MethodTypeDesc/of ConstantDescs/CD_Object invoke-params)]
          (-> cb
            ;; Static IFn backing fields for interface methods
            (.withField field-name desc/cd-var flags)
              ;; Interface method bridges
            (.withMethodBody
              mname mtd ClassFile/ACC_PUBLIC
              (fn [^CodeBuilder code]
                (.getstatic code this-cd field-name desc/cd-var)
                (.invokevirtual code desc/cd-var "fn"
                                (^[ClassDesc ClassDesc/1] MethodTypeDesc/of desc/cd-ifn (make-array ClassDesc 0)))
                (.aload code 0)
                (loop [slot (int 1)
                       [pcls & more] param-classes]
                  (when-some [cl-desc (some-> pcls desc/of-class)]
                    (let [tk (TypeKind/from cl-desc)]
                      (load-for-typekind code tk slot)
                      (autobox code tk)
                      (recur (unchecked-add-int slot (.slotSize tk)) more))))
                (.invokeinterface code desc/cd-ifn "invoke" invoke-mtd)
                (unbox-and-return code ret-cls))))))
      cb
      methods)))

(defn clinit
  ^ClassBuilder [^ClassBuilder cb ^ClassDesc this-cd comp-list methods]
  (->> (fn [^CodeBuilder code]
         (let [intern-mtd (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                            desc/cd-keyword
                            (into-array ClassDesc [ConstantDescs/CD_String]))]
           (doseq [{:keys [^String name]} comp-list]
             (.loadConstant code name)
             (.invokestatic code desc/cd-keyword "intern" intern-mtd)
             (.putstatic code this-cd (str "__kw_" name) desc/cd-keyword))

           ;; look up each Var via clojure.lang.RT/var and dereference it,
           ;; then store it into the record's private static final IFn field
           (let [rt-var-mtd (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                              desc/cd-var
                              (into-array ClassDesc [ConstantDescs/CD_String ConstantDescs/CD_String]))
                 var-get-mtd (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                               ConstantDescs/CD_Object (make-array ClassDesc 0))]
             (doseq [{:keys [^String field-name ^String ns-str ^String var-name]} methods]
               (.loadConstant code ns-str)
               (.loadConstant code var-name)
               (.invokestatic code desc/cd-rt "var" rt-var-mtd)
               (.putstatic code this-cd field-name desc/cd-var) ;; <-- field type is Var, not IFn
               ;(.invokevirtual code desc/cd-var "get" var-get-mtd)
               ;(.checkcast code desc/cd-ifn)
               ;(.putstatic code this-cd field-name desc/cd-ifn)
               ))
           (.return_ code)))
       (.withMethodBody cb ConstantDescs/CLASS_INIT_NAME
                        (^[ClassDesc ClassDesc/1] MethodTypeDesc/of ConstantDescs/CD_void (make-array ClassDesc 0))
                        ClassFile/ACC_STATIC)))

(defn full-ctor
  [^ClassBuilder cb ^ClassDesc this-cd comp-list ^MethodTypeDesc mtd-full-ctor]
  (->> (fn [^CodeBuilder code]
         (.aload code 0)
         (.invokespecial code desc/cd-record ConstantDescs/INIT_NAME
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
           (.putfield code this-cd "__meta" desc/cd-ipmap))
         (.return_ code))
       (.withMethodBody cb ConstantDescs/INIT_NAME mtd-full-ctor ClassFile/ACC_PUBLIC)))

(defn canon-ctor
  [^ClassBuilder cb ^ClassDesc this-cd comp-list ^MethodTypeDesc mtd-ctor ^MethodTypeDesc mtd-full-ctor]
  (->> (fn [^CodeBuilder code]
         (.aload code 0)
         (loop [slot 1
                [comp & more] comp-list]
           (when comp
             (let [{:keys [^TypeKind tk]} comp]
               (load-for-typekind code tk slot)
               (recur (+ slot (.slotSize tk)) more))))
         (.aconst_null code)
         (.invokespecial code this-cd ConstantDescs/INIT_NAME mtd-full-ctor)
         (.return_ code))
       (.withMethodBody cb ConstantDescs/INIT_NAME mtd-ctor ClassFile/ACC_PUBLIC)))

(defn object-method
  ^ClassBuilder [^ClassBuilder cb ^ClassDesc this-cd ^String method-name ^MethodTypeDesc mtd ^ConstantDesc/1 bsm-args]
  (->> (fn [^CodeBuilder code]
         (.aload code 0) ;; push `this` onto the stack
         (case method-name
           "hashCode"
           (do
             (.invokevirtual code this-cd "hasheq"
                             (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                               ConstantDescs/CD_int (make-array ClassDesc 0)))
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
             (.invokedynamic code (DynamicCallSiteDesc/of desc/bootstrap-method-handle method-name indy-mtd bsm-args))
             (.areturn code))))
       (.withMethodBody cb method-name mtd ClassFile/ACC_PUBLIC)))

(defn ilookup-methods
  ^ClassBuilder [^ClassBuilder cb ^ClassDesc this-cd comp-list]

  (let [val-at-1 (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                   ConstantDescs/CD_Object (into-array ClassDesc [ConstantDescs/CD_Object]))
        val-at-2 (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                   ConstantDescs/CD_Object (into-array ClassDesc [ConstantDescs/CD_Object ConstantDescs/CD_Object]))]
    (-> cb
        ;; Object valAt(Object key) -> this.valAt(key, null)
        (.withMethodBody
          "valAt" val-at-1 ClassFile/ACC_PUBLIC
          (fn [^CodeBuilder code]
            (.aload code 0)
            (.aload code 1)
            (.aconst_null code)
            (.invokevirtual code this-cd "valAt" val-at-2)
            (.areturn code)))
        ;; Object valAt(Object key, Object notFound)
        (.withMethodBody
          "valAt" val-at-2 ClassFile/ACC_PUBLIC
          (fn [^CodeBuilder code]
            (doseq [{:keys [^String name ^ClassDesc cd ^TypeKind tk]} comp-list
                    :let [next-label (.newLabel code)]]
              (.aload code 1)
              (.getstatic code this-cd (str "__kw_" name) desc/cd-keyword)
              (.if_acmpne code next-label)
              (.aload code 0)
              (.getfield code this-cd name cd)
              (autobox code tk)
              (.areturn code)
              (.labelBinding code next-label))
            (.aload code 2)
            (.areturn code))))))

(defn associative-methods
  [^ClassBuilder cb ^ClassDesc this-cd comp-list ^MethodTypeDesc full-ctor-mtd]
  (let [contains-mtd (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                       ConstantDescs/CD_boolean (into-array ClassDesc [ConstantDescs/CD_Object]))
        entry-mtd    (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                       desc/cd-imape (into-array ClassDesc [ConstantDescs/CD_Object]))
        assoc-mtd    (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                       desc/cd-associative (into-array ClassDesc [ConstantDescs/CD_Object ConstantDescs/CD_Object]))
        mape-of-mtd  (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                       desc/cd-mape (into-array ClassDesc [ConstantDescs/CD_Object ConstantDescs/CD_Object]))]
    (-> cb
        ;;  boolean containsKey(Object key)
        (.withMethodBody
          "containsKey" contains-mtd ClassFile/ACC_PUBLIC
          (fn [^CodeBuilder code]
            (doseq [{:keys [^String name]} comp-list
                    :let [next-label (.newLabel code)]]
              (.aload code 1)
              (.getstatic code this-cd (str "__kw_" name) desc/cd-keyword)
              (.if_acmpne code next-label)
              (.iconst_1 code)
              (.ireturn code)
              (.labelBinding code next-label))
            (.iconst_0 code)
            (.ireturn code)))
        ;; IMapEntry entryAt(Object key)
        (.withMethodBody
          "entryAt" entry-mtd ClassFile/ACC_PUBLIC
          (fn [^CodeBuilder code]
            (doseq [{:keys [^String name ^ClassDesc cd tk]} comp-list
                    :let [next-label (.newLabel code)
                          kw-name (str "__kw_" name)]]
              (.aload code 1)
              (.getstatic code this-cd kw-name desc/cd-keyword)
              (.if_acmpne code next-label)
              (.getstatic code this-cd kw-name desc/cd-keyword)
              (.aload code 0)
              (.getfield code this-cd name cd)
              (autobox code tk)
              (.invokestatic code desc/cd-mape "create" mape-of-mtd)
              (.areturn code)
              (.labelBinding code next-label))
            (.aconst_null code)
            (.areturn code)))
        ;; Associative assoc(Object key, Object val)
        (.withMethodBody
          "assoc" assoc-mtd ClassFile/ACC_PUBLIC
          (fn [^CodeBuilder code]
            (doseq [[target-idx {:keys [^String name]}] (map-indexed vector comp-list)
                    :let [next-label (.newLabel code)]]
              (.aload code 1)
              (.getstatic code this-cd (str "__kw_" name) desc/cd-keyword)
              (.if_acmpne code next-label)
              ;; Instantiate new ThisRecord(field0, ..., newVal, ..., fieldN, this.__meta)
              (.new_ code this-cd)
              (.dup code)
              (doseq [[idx {:keys [^String name ^Class cls ^ClassDesc cd]}] (map-indexed vector comp-list)]
                (if (= idx target-idx)
                  (do (.aload code 2)
                      (unbox-or-cast code cls))
                  (do (.aload code 0)
                      (.getfield code this-cd name cd))))
              ;; Push existing __meta field as final constructor arg
              (.aload code 0)
              (.getfield code this-cd "__meta" desc/cd-ipmap)
              (.invokespecial code this-cd ConstantDescs/INIT_NAME full-ctor-mtd)
              (.areturn code)
              (.labelBinding code next-label))
            ;; Unknown key -> throw IllegalArgumentException
            (.new_ code desc/cd-iae)
            (.dup code)
            (.loadConstant code "Cannot assoc unknown key onto fixed-field record")
            (.invokespecial code desc/cd-iae ConstantDescs/INIT_NAME
                            (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                              ConstantDescs/CD_void (into-array ClassDesc [ConstantDescs/CD_String])))
            (.athrow code)))
        ;; IPersistentCollection.cons(Object o) -> delegate to RT/conj or MapEntry
        ;;  supports IMapEntry and 2-element IPersistentVector
        (.withMethodBody
          "cons" (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                   desc/cd-ipcoll (into-array ClassDesc [ConstantDescs/CD_Object]))
          ClassFile/ACC_PUBLIC
          (fn [^CodeBuilder code]
            (let [check-vec (.newLabel code)
                  throw-uoe (.newLabel code)]
              ;; Branch 1: IMapEntry
              (.aload code 1)
              (.instanceOf code desc/cd-imape)
              (.ifeq code check-vec)
              (.aload code 0)
              (.aload code 1)
              (.checkcast code desc/cd-imape)
              (.invokeinterface code desc/cd-imape "key"
                                (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                                  ConstantDescs/CD_Object (make-array ClassDesc 0)))
              (.aload code 1)
              (.checkcast code desc/cd-imape)
              (.invokeinterface code desc/cd-imape "val"
                                (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                                  ConstantDescs/CD_Object (make-array ClassDesc 0)))
              (.invokevirtual code this-cd "assoc" assoc-mtd)
              (.areturn code)

              ;; Branch 2: 2-element IPersistentVector (e.g. [:y 42.0])
              (.labelBinding code check-vec)
              (.aload code 1)
              (.instanceOf code desc/cd-ipvec)
              (.ifeq code throw-uoe)
              (.aload code 1)
              (.checkcast code desc/cd-ipvec)
              (.invokeinterface code desc/cd-ipvec "count"
                                (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                                  ConstantDescs/CD_int (make-array ClassDesc 0)))
              (.iconst_2 code)
              (.if_icmpne code throw-uoe)
              (.aload code 0)
              (.aload code 1)
              (.checkcast code desc/cd-ipvec)
              (.iconst_0 code)
              (.invokeinterface code desc/cd-ipvec "nth"
                                (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                                  ConstantDescs/CD_Object (into-array ClassDesc [ConstantDescs/CD_int])))
              (.aload code 1)
              (.checkcast code desc/cd-ipvec)
              (.iconst_1 code)
              (.invokeinterface code desc/cd-ipvec "nth"
                                (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                                  ConstantDescs/CD_Object (into-array ClassDesc [ConstantDescs/CD_int])))
              (.invokevirtual code this-cd "assoc" assoc-mtd)
              (.areturn code)

              ;; Fallback: throw UnsupportedOperationException
              (.labelBinding code throw-uoe)
              (.new_ code desc/cd-uoe)
              (.dup code)
              (.loadConstant code "conj on fixed-field record requires a MapEntry or 2-element vector")
              (.invokespecial code desc/cd-uoe ConstantDescs/INIT_NAME
                              (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                                ConstantDescs/CD_void (into-array ClassDesc [ConstantDescs/CD_String])))
              (.athrow code))))
        ;; 5. IPersistentCollection.empty() -> UnsupportedOperationException (fixed-field records cannot be emptied)
        (.withMethodBody
          "empty" (^[ClassDesc ClassDesc/1] MethodTypeDesc/of desc/cd-ipcoll (make-array ClassDesc 0))
          ClassFile/ACC_PUBLIC
          (fn [^CodeBuilder code]
            (.new_ code desc/cd-uoe)
            (.dup code)
            (.loadConstant code "Cannot call empty on a fixed-field record")
            (.invokespecial code desc/cd-uoe ConstantDescs/INIT_NAME
                            (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                              ConstantDescs/CD_void (into-array ClassDesc [ConstantDescs/CD_String])))
            (.athrow code)))
        ;; 6. IPersistentCollection.equiv(Object o) -> delegate to this.equals(o)
        (.withMethodBody
          "equiv" (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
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
                (autobox code tk)

                (.aload code other-slot)
                (.getfield code this-cd name cd)
                (autobox code tk)

                (.invokestatic code desc/cd-util "equiv" desc/mtd-util-equiv)
                (.ifeq code return-false))

              ;; All fields matched -> return true
              (.iconst_1 code)
              (.ireturn code)

              ;; Any mismatch -> return false
              (.labelBinding code return-false)
              (.iconst_0 code)
              (.ireturn code)))))))

(defn iobj-methods
  [^ClassBuilder cb ^ClassDesc this-cd comp-list ^MethodTypeDesc full-ctor-mtd]
  (-> cb
      ;; IPersistentMap meta()
      (.withMethodBody
        "meta"
        (^[ClassDesc ClassDesc/1] MethodTypeDesc/of desc/cd-ipmap (make-array ClassDesc 0))
        ClassFile/ACC_PUBLIC
        (fn [^CodeBuilder code]
          (.aload code 0)
          (.getfield code this-cd "__meta" desc/cd-ipmap)
          (.areturn code)))
      ;; IObj withMeta(IPersistentMap meta)
      (.withMethodBody
        "withMeta"
        (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
          desc/cd-iobj (into-array ClassDesc [desc/cd-ipmap]))
        ClassFile/ACC_PUBLIC
        (fn [^CodeBuilder code]
          (.new_ code this-cd)
          (.dup code)
          (doseq [{:keys [^String name ^ClassDesc cd]} comp-list]
            (.aload code 0)
            (.getfield code this-cd name cd))
          (.aload code 1)
          (.invokespecial code this-cd ConstantDescs/INIT_NAME full-ctor-mtd)
          (.areturn code)))))

(defn create-method
  "Emits `public static ThisRecord create(IPersistentMap m)` for Clojure #Record{...} reader round-tripping."
  [^ClassBuilder cb ^ClassDesc this-cd comp-list ^MethodTypeDesc full-ctor-mtd]
  (let [create-mtd (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                     this-cd (into-array ClassDesc [desc/cd-ipmap]))
        val-at-mtd (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                     ConstantDescs/CD_Object (into-array ClassDesc [ConstantDescs/CD_Object]))
        rt-meta-mtd (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                      desc/cd-ipmap (into-array ClassDesc [ConstantDescs/CD_Object]))]
    (->> (fn [^CodeBuilder code]
           (.new_ code this-cd)
           (.dup code)
           ;; Extract each component from `m` (slot 0) via ILookup.valAt(__kw_<name>)
           (doseq [{:keys [^String name ^Class cls]} comp-list]
             (.aload code 0)
             (.getstatic code this-cd (str "__kw_" name) desc/cd-keyword)
             (.invokeinterface code desc/cd-ipmap "valAt" val-at-mtd)
             (unbox-or-cast code cls))
           ;; Preserve map metadata: RT/meta(m)
           (.aload code 0)
           (.invokestatic code desc/cd-rt "meta" rt-meta-mtd)
           (.invokespecial code this-cd ConstantDescs/INIT_NAME full-ctor-mtd)
           (.areturn code))
         (.withMethodBody cb "create" create-mtd (bit-or ClassFile/ACC_PUBLIC ClassFile/ACC_STATIC)))))

(defn counted-and-seqable-methods
  [^ClassBuilder cb ^ClassDesc this-cd comp-list]
  (let [n (count comp-list)]
    (-> cb
        ;; int count()
        (.withMethodBody
          "count"
          (^[ClassDesc ClassDesc/1] MethodTypeDesc/of ConstantDescs/CD_int (make-array ClassDesc 0))
          ClassFile/ACC_PUBLIC
          (fn [^CodeBuilder code]
            (.loadConstant code (int n))
            (.ireturn code)))
        ;; ISeq seq()
        (.withMethodBody
          "seq"
          (^[ClassDesc ClassDesc/1] MethodTypeDesc/of desc/cd-iseq (make-array ClassDesc 0))
          ClassFile/ACC_PUBLIC
          (fn [^CodeBuilder code]
            (if (zero? n)
              (do (.aconst_null code)
                  (.areturn code))
              (let [create-mtd (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                                 desc/cd-pam
                                 (into-array ClassDesc [(.arrayType ConstantDescs/CD_Object)]))
                    seq-mtd    (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                                 desc/cd-iseq (make-array ClassDesc 0))]
                ;; Allocate Object[2 * n]
                (.loadConstant code (int (* 2 n)))
                (.anewarray code ConstantDescs/CD_Object)
                ;; Populate [kw0, val0, kw1, val1, ...]
                (doseq [[idx {:keys [^String name ^ClassDesc cd ^TypeKind tk]}] (map-indexed vector comp-list)]
                  (let [base (* 2 idx)]
                    ;; arr[2*idx] = __kw_<name>
                    (.dup code)
                    (.loadConstant code (int base))
                    (.getstatic code this-cd (str "__kw_" name) desc/cd-keyword)
                    (.aastore code)
                    ;; arr[2*idx + 1] = boxed(this.<name>)
                    (.dup code)
                    (.loadConstant code (int (inc base)))
                    (.aload code 0)
                    (.getfield code this-cd name cd)
                    (autobox code tk)
                    (.aastore code)))
                ;; Return PersistentArrayMap.createAsIfByAssoc(arr).seq()
                (.invokestatic code desc/cd-pam "createAsIfByAssoc" create-mtd)
                (.invokevirtual code desc/cd-pam "seq" seq-mtd)
                (.areturn code))))))))

(defn hasheq-method
  ^ClassBuilder [^ClassBuilder cb ^ClassDesc this-cd comp-list]
  (->> (fn [^CodeBuilder code]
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
             (autobox code tk)
             (.invokestatic code desc/cd-util "hasheq" desc/mtd-util-hasheq)
             (.iadd code))    ;; (result * 31) + Util.hasheq(field)
           (.istore code hash-slot)

           ;; 5. this._hasheq = h; return h;
           (.aload code 0)
           (.iload code hash-slot)
           (.putfield code this-cd "_hasheq" ConstantDescs/CD_int)
           (.iload code hash-slot)
           (.ireturn code)))
       (.withMethodBody cb "hasheq"
         (^[ClassDesc ClassDesc/1] MethodTypeDesc/of ConstantDescs/CD_int (make-array ClassDesc 0))
         ClassFile/ACC_PUBLIC)))
