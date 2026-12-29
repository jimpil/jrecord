(ns jrecord.core
  (:require [clojure.string :as str]
            [jrecord.descriptors :as desc]
            [jrecord.resolve :as res]
            [jrecord.emit :as emit])
  (:import [clojure.lang DynamicClassLoader IPersistentMap PersistentArrayMap RT]
           [java.lang.classfile ClassBuilder ClassElement ClassFile TypeKind]
           [java.lang.classfile.attribute RecordAttribute RecordComponentInfo]
           [java.lang.constant ClassDesc ConstantDesc ConstantDescs DirectMethodHandleDesc$Kind MethodHandleDesc MethodTypeDesc]
           [java.lang.reflect AccessFlag Method Modifier]
           [java.util List]))

(set! *warn-on-reflection* true)

(defonce ^:dynamic ^ClassFile *default-classfile* (ClassFile/of))
(defonce ^:private object-tags #{'Object 'java.lang.Object})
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

(defonce base-ifaces
  [desc/cd-irecord
   desc/cd-associative
   desc/cd-counted
   desc/cd-seqable
   desc/cd-iobj
   desc/cd-ihasheq
   desc/cd-serializable])

(defonce ^AccessFlag/1 PUBLIC-FINAL (into-array AccessFlag [AccessFlag/PUBLIC AccessFlag/FINAL]))

(defn build-record-bytes
  "Generates JVM bytecode for a Java record implementing optional interfaces."
  ^bytes [^String fqcn components interfaces methods]
  (let [this-cd (ClassDesc/of fqcn)
        comp-list (map
                    (fn [{:keys [^String name cls]}]
                      (let [cd (desc/of-class cls)]
                        {:name name
                         :cls  cls
                         :cd   cd
                         :tk   (TypeKind/from cd)
                         :info (RecordComponentInfo/of name cd (List/of))}))
                    components)
        names-str (str/join \; (map :name comp-list))
        getter-handles (into-array ConstantDesc
                                   (map (fn [{:keys [name cd]}]
                                          (MethodHandleDesc/ofField
                                            DirectMethodHandleDesc$Kind/GETTER
                                            this-cd name cd))
                                        comp-list))
        bsm-args (into-array ConstantDesc (into [this-cd names-str] getter-handles))]
    (->> (fn [^ClassBuilder cb]
           (let [^AccessFlag/1 access-flags PUBLIC-FINAL
                 all-ifaces (into base-ifaces (map desc/of-class) interfaces)
                 comp-cds (mapv :cd comp-list)
                 ctor-mtd (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                            ConstantDescs/CD_void
                            (into-array ClassDesc comp-cds))
                 full-ctor-mtd (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                                 ConstantDescs/CD_void
                                 (into-array ClassDesc (conj comp-cds desc/cd-ipmap)))]
             (-> cb
                 ;; Class header + interfaces
                 (.withFlags access-flags)
                 (.withSuperclass desc/cd-record)
                 (.withInterfaceSymbols ^List all-ifaces)
                 ;; Hidden __meta field (NOT added to RecordAttribute or bsm-args!)
                 (.withField "__meta" desc/cd-ipmap (bit-or ClassFile/ACC_PRIVATE ClassFile/ACC_FINAL ClassFile/ACC_TRANSIENT))
                 (.withField "_hasheq" ConstantDescs/CD_int (bit-or ClassFile/ACC_PRIVATE ClassFile/ACC_TRANSIENT))
                 ;; RecordAttribute
                 (.with ^ClassElement (RecordAttribute/of ^List (mapv :info comp-list)))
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
             (let [overridden (set (map :name methods))]
               (when-not (contains? overridden "equals")
                 (emit/object-method cb this-cd "equals"
                                     (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                                       ConstantDescs/CD_boolean desc/objects1)
                                     bsm-args))
               (when-not (contains? overridden "hashCode")
                 (emit/object-method cb this-cd "hashCode"
                                     (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                                       ConstantDescs/CD_int desc/objects0)
                                     bsm-args))
               (when-not (contains? overridden "toString")
                 (emit/object-method cb this-cd "toString"
                                     (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
                                       ConstantDescs/CD_String desc/objects0)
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
        comp-specs (map
                     (fn [f]
                       {:name (munge (str f))
                        :kw   (str f)
                        :cls  (res/type-class (:tag (meta f) 'Object))})
                         fields)

        {:keys [interfaces methods]}
        (reduce
          (fn [acc item]
            (if (symbol? item)
              (update acc :interfaces conj item)
              (let [[mname params & body] item
                    mname-str  (name (symbol mname))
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
        resolved-ifaces  (into []
                               (keep
                                 #(when-not (contains? object-tags %)
                                    (res/iface-or-proto %)))
                               interfaces)
        resolved-methods (map (fn [{:keys [name params field-name ns-str var-name]}]
                                (let [arity (unchecked-dec (count params))]
                                  {:name       name
                                   :arity      arity
                                   :field-name field-name
                                   :ns-str     ns-str
                                   :var-name   var-name
                                   :java-method (find-iface-method resolved-ifaces name arity)}))
                              methods)
        ;; Generate bytecode & define the class at macro-expansion time
        bytecode         (build-record-bytes fqcn comp-specs resolved-ifaces resolved-methods)
        internal-name    (str/replace fqcn "." "/")
        ^DynamicClassLoader cl (RT/makeClassLoader)]
    (when *compile-files*
      (Compiler/writeClassFile internal-name bytecode))
    (.defineClass cl fqcn bytecode &form)

    ;; Now that the class is registered in DynamicClassLoader's cache, emit the Clojure forms
    `(do
       ;; Import the newly defined record class so method bodies & constructors can type-hint it
       (import '~fqcn-sym)

       ;; Forward-declare positional and map constructors so inline method bodies can call them
       (declare ~pos-ctor ~map-ctor)

       ;; Top-level private Vars for each interface/protocol method (compiled normally during AOT)
       ~@(for [{:keys [params body var-sym]} methods
               :let [this-sym     (with-meta (first params) {:tag fqcn-sym})
                     typed-params (into [this-sym] (rest params))
                     param-set    (set (map name params))
                     field-binds  (mapcat
                                    (fn [f]
                                      (when-not (contains? param-set (name f))
                                        (let [tag     (:tag (meta f))
                                              clean-f (with-meta f nil)
                                              bound-f (if (primitive-tags tag)
                                                        clean-f
                                                        (with-meta clean-f {:tag tag}))]
                                          [bound-f `(. ~this-sym ~clean-f)])))
                                    fields)]]
           `(defn- ~var-sym ~typed-params
              (let [~@field-binds]
                ~@body)))

       ;; Positional and map constructors
       (defn ~(with-meta pos-ctor {:tag rec-name}) [~@fields]
         (new ~fqcn-sym ~@fields))
       (defn ~(with-meta map-ctor {:tag rec-name}) [~'m]
         (. ~fqcn-sym create (if (instance? IPersistentMap ~'m) ~'m (PersistentArrayMap/create ~'m))))

       ~fqcn-sym)))

(comment

  (defprotocol Describable
    (describe [this tag]))

  (defjrecord Item [^String title ^long qty]
    Describable
    (describe [_ tag] (str tag ": " title " x" qty))
    Object
    (toString [_] (str title "(" qty ")")))

  (let [a (map->Item {:title "Widget" :qty 3})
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
  ;; => "#jrecord.core.Item{:title \"Widget\", :qty 3}"


  (= r1 r2)        ;; => true
  (instance? Item r2) ;; => true

  ;; BENCHMARKS
  ;; ==========
  (defn- time-compile [label f n]
    ;; Warmup (500 classes)
    (dotimes [_ 500] (f))
    ;; Measure (1,000 classes)
    (let [t0 (System/nanoTime)]
      (dotimes [_ n] (f))
      (let [elapsed-ms (/ (- (System/nanoTime) t0) 1e6)]
        (printf "%s: %.2f ms total (%.3f ms / record)\n"
                label elapsed-ms (/ elapsed-ms n))
        (flush))))

  (time-compile "defrecord"
                #(let [s (gensym "CljRec")]
                   (eval `(defrecord ~s [~(with-meta 'a {:tag String})
                                           ~(with-meta 'b {:tag 'long})
                                           ~(with-meta 'c {:tag 'double})
                                           ~(with-meta 'd {:tag 'Object})])))
                1000)

  (time-compile "defjrecord"
                #(let [s (gensym "JavaRec")]
                   (eval `(defjrecord ~s [~(with-meta 'a {:tag String})
                                            ~(with-meta 'b {:tag 'long})
                                            ~(with-meta 'c {:tag 'double})
                                            ~(with-meta 'd {:tag 'Object})])))
                1000)
  (time-compile
    "defrecord (with protocols)"
    #(let [s (gensym "CljRec")]
       (eval `(defrecord ~s [~'a ~'b ~'c ~'d]
                Describable
                (describe [~'_ ~'tag]
                  (str ~'tag ": " ~'a " (" ~'b ")"))
                Object
                (toString [~'_]
                  (str ~'a ":" ~'b)))))
    1000)

  (time-compile
    "defjrecord (with protocols)"
    #(let [s (gensym "JavaRec")]
       (eval `(defjrecord ~s [~'a ~'b ~'c ~'d]
                Describable
                (describe [~'_ ~'tag]
                  (str ~'tag ": " ~'a " (" ~'b ")"))
                Object
                (toString [~'_]
                  (str ~'a ":" ~'b)))))
    1000)

  )

