(ns jrecord.resolve)

(defn type-class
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

(defn iface-or-proto
  "Resolves a symbol to a Java interface Class or a Clojure protocol's :on-interface Class."
  ^Class [sym]
  (let [cls (type-class sym)]
    (if (.isInterface cls)
      cls
      (throw
        (ex-info (str "Expected an interface or protocol, got class: " (.getName cls))
                 {:symbol sym :class cls})))))
