# jrecord

## What

An alternative (but *not* a drop-in replacement) to Clojure's `defrecord`, backed by a native Java record.
The JVM bytecode is generated on the fly using the class-file api (introduced in JDK-24).

It's worth noting that, although the generated class is valid JVM bytecode, it could NOT have been written in Java source!
In other words, `javac` forbids declaring instance fields (like `__meta` & `_hasheq`) inside a `java.lang.Record`.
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
- `clojure.lang.IRecord` - enables `record?` - enables compatibility with `clojure.walk` (value transformations only),`nippy` etc. 

It will also define a static `.create(IPersistentMap m)` method. 
Optimised keyword accessors, and cached `_hasheq` are included as well. 

## How

The API consists of a single macro, `defjrecord`:

```clj
(require '[jrecord.core :refer [defjrecord])

(defprotocol Describable 
  (describe [this tag]))
 
;; Define a Java record with inline protocol & interface implementations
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

## `defjrecord` vs. `defrecord`

Unlike `defrecord`, `defjrecord` does **not** implement `IPersistentMap` or maintain a hidden `__extmap` for extra keys. 
Java records have fixed components, leading to a few intentional differences:

| Operation | `defrecord` | `defjrecord` |
| :--- | :--- | :--- |
| **Unknown key `assoc`** | Stores key in `__extmap` | Throws (`UnsupportedOperationException`) |
| **`dissoc`** | Downgrades to a plain map | Throws (`UnsupportedOperationException`) |
| **Serialization** | Serializes all non-transient fields | Serializes record components only (`__meta` & `_hasheq` reset to `null`/`0`) |


## But why closed semantics?

Standard `defrecord` prioritizes full `IPersistentMap` compatibility, allowing arbitrary keys via a hidden `__extmap`, 
so records can flow through generic map-transforming pipelines. `defjrecord` makes a different trade-off to honor Java's
*transparent data carrier* contract. If a record silently stores extra state in a hidden `__extmap`, 
its state is no longer fully described by its record components (per `Class.getRecordComponents()`), breaking the 
guarantees that Java reflection, serialization, and pattern matching rely on. 

In short: use a plain map when you want open, extensible data, and prefer `defjrecord` when you want a strict, 
nominal value type.

## Compile-Time performance
This is fairly tricky to measure, but for what it's worth, here is what I am seeing on this laptop:

### Average time per record (`eval` + classloading across 1,000 warmed definitions on JDK 26):

| Definition Type | `defrecord` | `defjrecord` | Speedup |
| :--- | :--- | :--- | :--- |
| **4 type-hinted fields (no impls)** | 5.75 ms | **1.95 ms** | **~2.9x faster** |
| **4 fields + 1 protocol (1 method) + `toString`** | 6.05 ms | **3.36 ms** | **~1.8x faster** |

It may well be, that these performance gains start disappearing, as the number of inline impls grows, 
simply because there is more and more looping in Clojure (as opposed to Java). Nonetheless, this is clearly usable.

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
