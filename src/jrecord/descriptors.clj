(ns jrecord.descriptors
  (:import [clojure.lang Associative Counted IFn IHashEq IMapEntry IObj IPersistentCollection IPersistentMap IPersistentVector
                         IRecord ISeq Keyword MapEntry PersistentArrayMap RT Seqable Util Var]
           [java.io Serializable]
           [java.lang Record]
           [java.lang.constant ClassDesc ConstantDescs DirectMethodHandleDesc DirectMethodHandleDesc$Kind MethodHandleDesc MethodTypeDesc]
           [java.lang.invoke TypeDescriptor]
           [java.lang.runtime ObjectMethods]))

(defn of-class ^ClassDesc [^Class cls] (-> cls .descriptorString ClassDesc/ofDescriptor))

(def ^ClassDesc cd-record      (of-class Record))
(def ^ClassDesc cd-obj-methods (of-class ObjectMethods))
(def ^ClassDesc cd-ifn         (of-class IFn))
(def ^ClassDesc cd-keyword     (of-class Keyword))
(def ^ClassDesc cd-irecord     (of-class IRecord))
(def ^ClassDesc cd-rt          (of-class RT))
(def ^ClassDesc cd-var         (of-class Var))
(def ^ClassDesc cd-counted     (of-class Counted))
(def ^ClassDesc cd-seqable     (of-class Seqable))
(def ^ClassDesc cd-iseq        (of-class ISeq))
(def ^ClassDesc cd-pam         (of-class PersistentArrayMap))
(def ^ClassDesc cd-associative (of-class Associative))
(def ^ClassDesc cd-ipcoll      (of-class IPersistentCollection))
(def ^ClassDesc cd-imape       (of-class IMapEntry))
(def ^ClassDesc cd-mape        (of-class MapEntry))
(def ^ClassDesc cd-iae         (of-class IllegalArgumentException))
(def ^ClassDesc cd-uoe         (of-class UnsupportedOperationException))
(def ^ClassDesc cd-iobj        (of-class IObj))
(def ^ClassDesc cd-ipmap       (of-class IPersistentMap))
(def ^ClassDesc cd-ipvec       (of-class IPersistentVector))
(def ^ClassDesc cd-util        (of-class Util))
(def ^ClassDesc cd-ihasheq     (of-class IHashEq))
(def ^ClassDesc cd-serializable (of-class Serializable))
(def ^ClassDesc/1 objects0     (make-array ClassDesc 0))
(def ^ClassDesc/1 objects1     (into-array ClassDesc [ConstantDescs/CD_Object]))
(def ^ClassDesc/1 objects2     (into-array ClassDesc (repeat 2 ConstantDescs/CD_Object)))

(def ^DirectMethodHandleDesc bootstrap-method-handle
  (MethodHandleDesc/ofMethod
    DirectMethodHandleDesc$Kind/STATIC
    cd-obj-methods
    "bootstrap"
    (^[ClassDesc ClassDesc/1] MethodTypeDesc/of
      ConstantDescs/CD_Object
      (into-array ClassDesc
                  [ConstantDescs/CD_MethodHandles_Lookup
                   ConstantDescs/CD_String
                   (of-class TypeDescriptor)
                   ConstantDescs/CD_Class
                   ConstantDescs/CD_String
                   (.arrayType ConstantDescs/CD_MethodHandle)]))))

(def ^MethodTypeDesc mtd-util-equiv
  (^[ClassDesc ClassDesc/1] MethodTypeDesc/of ConstantDescs/CD_boolean objects2))

(def ^MethodTypeDesc mtd-util-hasheq
  (^[ClassDesc ClassDesc/1] MethodTypeDesc/of ConstantDescs/CD_int objects1))
