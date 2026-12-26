(ns jrecord.core
  (:require [clojure.string :as str]
            [jrecord.descriptors :as desc]
            [jrecord.resolve :as res]
            [jrecord.emit :as emit])
  (:import [clojure.lang DynamicClassLoader IPersistentMap PersistentArrayMap RT]
           [java.io Writer]
           [java.lang.classfile ClassBuilder ClassElement ClassFile TypeKind]
           [java.lang.classfile.attribute RecordAttribute RecordComponentInfo]
           [java.lang.constant ClassDesc ConstantDesc ConstantDescs DirectMethodHandleDesc$Kind MethodHandleDesc MethodTypeDesc]
           [java.lang.reflect AccessFlag Method Modifier]
           [java.util List Map$Entry]))

(set! *warn-on-reflection* true)

(defonce ^:dynamic ^ClassFile *default-classfile* (ClassFile/of))

(defonce ^:private primitive-tags
  #{'long 'double 'int 'float 'boolean 'byte 'short 'char
    Long/TYPE Double/TYPE Integer/TYPE Float/TYPE
    Boolean/TYPE Byte/TYPE Short/TYPE Character/TYPE})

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
                              " with " arg-count " args")
                        {:method mname
                         :munged munged-name
                         :arity arg-count
                         :interfaces interfaces})))))

(defn print-jrecord
  "Prints a jrecord instance in #ns.Record{:k v} format w/o allocating an intermediate map."
  [rec ^Writer w print-fn]
  (.write w "#")
  (.write w (.getName (class rec)))
  (.write w "{")
  (when-some [s (seq rec)]
    (loop [entries s]
      (let [^Map$Entry e (first entries)]
        (print-fn (.getKey e) w)
        (.write w " ")
        (print-fn (.getValue e) w))
      (when-some [more (next entries)]
        (.write w ", ")
        (recur more))))
  (.write w "}"))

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
        names-str (str/join \; (map :name comp-list))
        getter-handles (into-array ConstantDesc
                                   (map (fn [{:keys [name cd]}]
                                          (MethodHandleDesc/ofField
                                            DirectMethodHandleDesc$Kind/GETTER
                                            this-cd name cd))
                                        comp-list))
        bsm-args (into-array ConstantDesc (concat [this-cd names-str] getter-handles))]
    (->> (fn [^ClassBuilder cb]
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
             (-> cb
                 ;; Class header + interfaces
                 (.withFlags flags)
                 (.withSuperclass desc/cd-record)
                 (.withInterfaceSymbols ^List all-ifaces)
                 ;; Hidden __meta field (NOT added to RecordAttribute or bsm-args!)
                 (.withField "__meta" desc/cd-ipmap (bit-or ClassFile/ACC_PRIVATE ClassFile/ACC_FINAL))
                 (.withField "_hasheq" ConstantDescs/CD_int ClassFile/ACC_PRIVATE)
                 ;; RecordAttribute
                 (.with
                   ^ClassElement
                   (RecordAttribute/of
                     ^List (mapv (fn [{:keys [name ^ClassDesc cd]}]
                                   (RecordComponentInfo/of ^String name cd (List/of)))
                                 comp-list)))
                 ;; All the component fields and their accessors
                 (emit/with-component-fields this-cd comp-list)
                 (emit/with-methods this-cd methods)
                 ;; Static initializer <clinit>
                 (emit/clinit this-cd comp-list methods)
                 ;; Full constructor: (comp0, ..., compN, IPersistentMap __meta)
                 (emit/full-ctor this-cd comp-list full-ctor-mtd)
                 ;; Canonical constructor: (comp0, ..., compN) -> delegates to full constructor with null __meta
                 (emit/canon-ctor this-cd comp-list ctor-mtd full-ctor-mtd)
                 ;; Clojure-related methods
                 (emit/ilookup-methods this-cd comp-list)
                 (emit/counted-and-seqable-methods this-cd comp-list)
                 (emit/associative-methods this-cd comp-list full-ctor-mtd)
                 (emit/hasheq-method this-cd comp-list)
                 (emit/iobj-methods this-cd comp-list full-ctor-mtd)
                 (emit/create-method this-cd comp-list full-ctor-mtd))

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
                                     bsm-args)))))
         (.build *default-classfile* this-cd))))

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
                    mname-str (str mname)
                    idx        (count (:methods acc))
                    field-name (str "__fn_" (munge mname-str) "_" idx)
                    var-sym    (symbol (str rec-name field-name))]
                (update acc :methods conj
                        {:name       mname-str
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
       ;; Generate bytecode, write .class if AOT-compiling, and define class in DynamicClassLoader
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

       ;; Top-level private Vars for each interface/protocol method (compiled normally during AOT)
       ~@(for [{:keys [params body var-sym]} methods
               :let [this-sym     (with-meta (first params) {:tag fqcn-sym})
                     typed-params (into [this-sym] (rest params))
                     param-set    (set (map name params))
                     field-binds  (mapcat (fn [f]
                                            (when-not (contains? param-set (name f))
                                              (let [tag     (:tag (meta f))
                                                    clean-f (with-meta f nil)
                                                    bound-f (if (primitive-tags tag)
                                                              clean-f
                                                              (with-meta clean-f {:tag tag}))]
                                                [bound-f `(. ~this-sym ~clean-f)])))
                                          fields)]]
           `(def ~(with-meta var-sym {:private true})
              (fn ~typed-params
                (let [~@field-binds]
                  ~@body))))

       ;; Positional and map constructors
       (defn ~(with-meta pos-ctor {:tag rec-name}) [~@fields] (new ~fqcn-sym ~@fields))
       (defn ~(with-meta map-ctor {:tag rec-name}) [~'m]
         ;; delegate to .create(m)
         (. ~fqcn-sym create (if (instance? IPersistentMap ~'m) ~'m (PersistentArrayMap/create ~'m))))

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

