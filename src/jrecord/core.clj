(ns jrecord.core
  (:require [clojure.string :as str]
            [jrecord.descriptors :as desc]
            [jrecord.resolve :as res]
            [jrecord.emit :as emit])
  (:import [clojure.lang DynamicClassLoader RT]
           [java.lang.classfile ClassBuilder ClassElement ClassFile CodeBuilder TypeKind]
           [java.lang.classfile.attribute RecordAttribute RecordComponentInfo]
           [java.lang.constant ClassDesc ConstantDesc ConstantDescs DirectMethodHandleDesc
                               DirectMethodHandleDesc$Kind DynamicCallSiteDesc MethodHandleDesc MethodTypeDesc]
           [java.lang.reflect AccessFlag Method Modifier]
           [java.util List]))

(set! *warn-on-reflection* true)

(defn find-iface-method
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

(defn build-record-bytes
  "Generates JVM bytecode for a Java record implementing optional interfaces."
  ^bytes [^String fqcn components interfaces methods]
  (let [this-cd (ClassDesc/of fqcn)
        comp-list (mapv (fn [{:keys [name cls]}]
                          (let [cd (desc/of-class cls)]
                            {:name name
                             :cls  cls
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
                  all-ifaces (into [desc/cd-irecord
                                    desc/cd-associative
                                    desc/cd-counted
                                    desc/cd-seqable
                                    desc/cd-iobj
                                    desc/cd-ihasheq]
                                   (map desc/of-class interfaces))
                  ctor-mtd (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                             ConstantDescs/CD_void
                             (into-array ClassDesc (map :cd comp-list)))
                  full-ctor-mtd (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                                  ConstantDescs/CD_void
                                  (into-array ClassDesc (conj (mapv :cd comp-list) desc/cd-ipmap)))]
              ;; Class header + interfaces
              (.withFlags cb flags)
              (.withSuperclass cb desc/cd-record)
              (.withInterfaceSymbols cb ^List all-ifaces)
              ;; Hidden __meta field (NOT added to RecordAttribute or bsm-args!)
              (.withField cb "__meta" desc/cd-ipmap (bit-or ClassFile/ACC_PRIVATE ClassFile/ACC_FINAL))
              (.withField cb "_hasheq" ConstantDescs/CD_int ClassFile/ACC_PRIVATE)

              ;; RecordAttribute
              (.with cb
                     ^ClassElement
                     (RecordAttribute/of
                       ^List (mapv (fn [{:keys [name cd]}]
                                     (RecordComponentInfo/of ^String name ^ClassDesc cd (List/of)))
                                   comp-list)))

              ;; Record component backing fields
              (doseq [{:keys [^String name ^ClassDesc cd]} comp-list]
                (.withField cb name cd (bit-or ClassFile/ACC_PRIVATE ClassFile/ACC_FINAL)))

              ;; Static IFn backing fields for interface methods
              (doseq [{:keys [field-name]} methods]
                (.withField cb ^String field-name desc/cd-ifn (bit-or ClassFile/ACC_PRIVATE ClassFile/ACC_STATIC ClassFile/ACC_FINAL)))

              ;; Static Keyword fields: __kw_<name>
              (doseq [{:keys [^String name]} comp-list]
                (.withField cb (str "__kw_" name) desc/cd-keyword (bit-or ClassFile/ACC_PRIVATE ClassFile/ACC_STATIC ClassFile/ACC_FINAL)))

              ;; Static initializer <clinit>
              (emit/clinit cb this-cd comp-list methods)
              ;; Full constructor: (comp0, ..., compN, IPersistentMap __meta)
              (emit/full-ctor cb this-cd comp-list full-ctor-mtd)
              ;; Canonical constructor: (comp0, ..., compN) -> delegates to full constructor with null __meta
              (emit/canon-ctor cb this-cd comp-list ctor-mtd full-ctor-mtd)

              ;; Record component accessors
              (doseq [{:keys [^String name ^ClassDesc cd ^TypeKind tk]} comp-list
                      :let [acc-mtd (^[ClassDesc ClassDesc/1] MethodTypeDesc/of cd (make-array ClassDesc 0))]]
                (->> (fn [^CodeBuilder code]
                       (.aload code 0)
                       (.getfield code this-cd name cd)
                       (emit/return-for-typekind code tk))
                     (.withMethodBody cb name acc-mtd ClassFile/ACC_PUBLIC)))

              ;; Clojure-related methods
              (emit/ilookup-methods cb this-cd comp-list)
              (emit/counted-and-seqable-methods cb this-cd comp-list)
              (emit/associative-methods cb this-cd comp-list full-ctor-mtd)
              (emit/hasheq-methods cb this-cd comp-list)
              (emit/iobj-methods cb this-cd comp-list full-ctor-mtd)
              (emit/static-create-method cb this-cd comp-list full-ctor-mtd)

              ;; Object methods (equals, hashCode, toString)
              (let [overridden (into #{} (map :name) methods)]
                (when-not (contains? overridden "equals")
                  (emit/object-method cb this-cd "equals"
                                      (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                                        ConstantDescs/CD_boolean (into-array ClassDesc [ConstantDescs/CD_Object]))
                                      bsm-args))
                (when-not (contains? overridden "hashCode")
                  (emit/object-method cb this-cd "hashCode"
                                      (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                                        ConstantDescs/CD_int (make-array ClassDesc 0))
                                      bsm-args))
                (when-not (contains? overridden "toString")
                  (emit/object-method cb this-cd "toString"
                                      (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                                        ConstantDescs/CD_String (make-array ClassDesc 0))
                                      bsm-args)))

              ;; Interface method bridges
              (doseq [{:keys [^String field-name ^Method java-method]} methods
                      :let [mname (.getName java-method)
                            param-classes (.getParameterTypes java-method)
                            param-cds (into-array ClassDesc (map desc/of-class param-classes))
                            ret-cls (.getReturnType java-method)
                            mtd (^[ClassDesc ClassDesc/1] MethodTypeDesc/of (desc/of-class ret-cls) param-cds)
                            invoke-params (into-array ClassDesc (repeat (inc (count param-classes)) ConstantDescs/CD_Object))
                            invoke-mtd (^[ClassDesc ClassDesc/1] MethodTypeDesc/of ConstantDescs/CD_Object invoke-params)]]
                (->> (fn [^CodeBuilder code]
                       (.getstatic code this-cd field-name desc/cd-ifn)
                       (.aload code 0)
                       (loop [slot 1
                              [pcls & more] param-classes]
                         (when pcls
                           (let [tk (TypeKind/from (desc/of-class pcls))]
                             (emit/load-for-typekind code tk slot)
                             (emit/box-primitive code tk)
                             (recur (+ slot (.slotSize tk)) more))))
                       (.invokeinterface code desc/cd-ifn "invoke" invoke-mtd)
                       (emit/unbox-and-return code ret-cls))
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
        (reduce
          (fn [acc item]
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
                                               :cls  (res/type-class (:tag c#))})
                                     ~comp-specs)
             resolved-ifaces#  (mapv res/iface-or-proto '~interfaces)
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
                                   (->> (find-iface-method resolved-ifaces# (:name m#) (:arity m#))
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

