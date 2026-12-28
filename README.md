# jrecord

## What

An alternative (but *not* a drop-in replacement) to Clojure's `defrecord`, backed by a native Java record.
The JVM bytecode is generated on the fly using the class-file api (introduced in JDK-24).

It's worth noting that, although the generated class is valid JVM bytecode, it could NOT have been written in Java source!
In other words, `javac` forbids declaring instance fields (like `__meta` & `__hasheq`) inside a `java.lang.Record`.
However, the JVM specification itself allows extra private fields in a record class-file, as long as the Record attribute 
only lists the true components. Therefore, attempting to decompile the `.class` file back to Java source (i.e. `.java`), 
is unlikely to be particularly helpful.

## Why 
Java records were not around back when Clojure introduced `defrecord`. If they had been, I suspect they would have been
preferred, simply because they share the same *transparent data carrier* philosophy. Moreover, there are some 'trust', 
and interop benefits on the table - i.e. several modern Java features depend on native records (via `Class.isRecord`), 
so being able to define them from Clojure does have some value. Not to mention that the names match... ;) 
 
### Features

Long story short, `defjrecord` will produce a Java record implementing the following Clojure interfaces:

- `clojure.lang.ILookup` - enables member lookup via keywords
- `clojure.lang.Counted` - enables `count`
- `clojure.lang.Seqable` - enables `seq` - enables `keys`/`vals`
- `clojure.lang.IPersistentCollection` - enables `cons`/`equiv`
- `clojure.lang.Associative` - enables `assoc`/`contains?`
- `clojure.lang.IHashEq` - enables `hash` & stable equality
- `clojure.lang.IObj` - enables `meta`/`with-meta`
- `clojure.lang.IRecord` - enables `record?` - enables compatibility with `clojure.walk`, `nippy` etc. 

It will also define a static `.create(IPersistentMap m)` method. 
Optimised keyword accessors, and cached `_hasheq` are included as well. 

## How
 
There is no api really - just a single macro (i.e. `defjrecord`), so I like to refer to it w/o alias:

```clj
(require '[jrecord.core :refer [defjrecord])

;; define dummy protocol 
(defprotocol Describable 
  (describe [this tag]))
 
;; define Java record with inline protocol impl  
(defjrecord Item [^String title ^long qty]
  Describable
  (describe [this tag] 
    (str tag ": " title " x" qty))
  Object
  (toString [this] 
    (str title "(" qty ")")))  
    
;; Observe the following:
(let [a (->Item "Widget" 3)              ;; positional ctor
        {:keys [title qty]} a]           ;; destructuring
    {:record?      (record? a)           ;; true
     :java-record? (.isRecord (class a)) ;; true
     :lookup       (:title a)            ;; "Widget"
     :destructured [title qty]           ;; ["Widget" 3] 
     :counted      (count a)             ;; 2
     :seq          (seq a)               ;; ([:title "Widget"] [:qty 3])
     :protocol     (describe a "STOCK")  ;; "STOCK: Widget x3"
     :custom-str   (str a)}              ;; "Widget(3)"
    
    (let [b (assoc a :qty 5)               ;; works as long as the key exists
          {:keys [title qty]} b]
      {:record?      (record? b)           ;; true
       :java-record? (.isRecord (class b)) ;; true
       :lookup       (:title b)            ;; "Widget"
       :destructured [title qty]           ;; ["Widget" 5]
       :counted      (count b)             ;; 2
       :seq          (seq b)               ;; ([:title "Widget"] [:qty 5])
       :protocol     (describe b "STOCK")  ;; "STOCK: Widget x5"
       :custom-str   (str b)}))            ;; "Widget(5)"    
```

## `defjrecord` VS `defrecord`

The main difference is essentially the fact that standard `defrecord` will produce a class implementing `IPersistentMap`, 
whereas `defjrecord` will NOT. As a result, the following don't work quite the same (or don't work at all).

### `assoc`/`conj`
These will work the same across both constructs, as long as the key being associated already exists. If it doesn't, the Java record (per `defjrecord`) will throw. In other words, Java records have fixed members, and `defjrecord` does **NOT** 
declare an `__extmap` field.

### `dissoc`
Since new members cannot be added to a Java record, it follows that existing members cannot be removed either. 
Therefore, avoid calling `dissoc` (even if they key doesn't exist), as it will throw.

### `empty`
Same as `dissoc` - i.e. not supported.

### Serialization
The class produced by `defjrecord` does implement `java.io.Serializable`. However, there are some key differences
from `defrecord`, which boil down to how standard Class VS Record serialization works. Basically, 
the former reflects over non-transient fields, whereas the latter strictly reads the Record components, 
and calls the canonical constructor. As a consequence, hidden instance fields (e.g. `__meta` & `__hasheq`) are *NOT* 
preserved across serialization (i.e. you will get `null` & `0` respectively).  

## But why not have parity? 
The way I see it, open records are counter-intuitive. If I want an associative data-structure (with open semantics), 
I use a map, and if I need a nominal type with *specific* members, I use `deftype`/`defrecord` -
mixing the two feels like crossing a line (i.e. too much magic). Simply put, a record which can hold 
arbitrary data (via a hidden `__extmap`) cannot be called a *transparent* data carrier. 
Metadata is somewhat different, as they really don't participate in anything.

## Requirements 

- JDK 24+ (hard requirement due to the Class-File api)
- Clojure 1.12+ (ideally)

## License

Copyright © 2026 Dimitrios Piliouras

This program and the accompanying materials are made available under the
terms of the Eclipse Public License 2.0 which is available at
https://www.eclipse.org/legal/epl-2.0.

This Source Code may also be made available under the following Secondary
Licenses when the conditions for such availability set forth in the Eclipse
Public License, v. 2.0 are satisfied: GNU General Public License as published by
the Free Software Foundation, either version 2 of the License, or (at your
option) any later version, with the GNU Classpath Exception which is available
at https://www.gnu.org/software/classpath/license.html.
