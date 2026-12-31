(ns selmer.accessor
  "Gets and sets the values for the names in a template. A name like foo.bar.0 is turned
  into the path [:foo :bar 0] by selmer.util/parse-accessor. The keys in the data don't
  have to be the same as the ones in the path:

  - :foo can also be the string \"foo\"
  - 0 can be the index of a list, or one of the keys 0, :0 and \"0\"
  - a string can be a keyword or a number too, it's from a name like foo.007 or from the
    argument of a filter"
  (:require
   [selmer.util :as u]))

(defn- lookup
  "Same as get, except that a sorted map can have keys that can't be compared with k. That's
  an error for get, but it only means that k isn't one of them."
  [m k not-found]
  (try
    (get m k not-found)
    (catch ClassCastException e
      (if (or (sorted? m) (instance? java.util.SortedMap m))
        not-found
        (throw e)))))

(defn- string-key [k]
  (if-let [n (namespace k)]
    (str n "/" (name k))
    (name k)))

(defn- list-like?
  "Checks for anything that has its items in order, like a lazy sequence or an ArrayList."
  [x]
  (or (sequential? x) (instance? java.util.List x)))

(defn java-map?
  "Checks for a map that isn't one of Clojure's."
  [x]
  (and (instance? java.util.Map x) (not (map? x))))

(defn entry->vector
  "An entry of a Java map isn't a list with the key and the value, like it is in Clojure.
  Anything else is returned as is."
  [x]
  (if (and (not (vector? x)) (instance? java.util.Map$Entry x))
    [(key x) (val x)]
    x))

(defn- lookup-number
  "Looks up a number, it's the index if m is a list."
  [m n not-found]
  (let [m    (entry->vector m)
        int? (<= Integer/MIN_VALUE n Integer/MAX_VALUE)]
    (cond
      (vector? m)
      (get m n not-found)

      (list-like? m)
      (if int? (nth (seq m) n not-found) not-found)

      :else
      (let [s     (str n)
            other (lookup m (keyword s) (lookup m s not-found))]
        (lookup m n (if (and int? (java-map? m))
                      ;; 1 isn't the same key as (int 1) there
                      (lookup m (int n) other)
                      other))))))

(defn- starts-with-digit? [^String s]
  (and (pos? (.length s))
       (Character/isDigit (.charAt s 0))))

(defn- lookup-string [m s not-found]
  (let [v (lookup m (keyword s) not-found)]
    (if-let [n (and (identical? not-found v)
                    (starts-with-digit? s)
                    (u/parse-index s))]
      (lookup-number m n not-found)
      v)))

(defn- lookup-other
  "Looks for the other keys that k can have in the data."
  [m k not-found]
  (cond
    (nil? m)     not-found
    (keyword? k) (lookup m (string-key k) not-found)
    ;; get has already looked in a vector
    (integer? k) (if (vector? m) not-found (lookup-number m k not-found))
    (string? k)  (lookup-string m k not-found)
    :else        not-found))

(defn get-accessor
  "Returns the value for a part of a path, or not-found if there isn't one."
  ([m k]
   (let [v (lookup m k nil)]
     (if (nil? v)
       (lookup-other m k nil)
       v)))
  ([m k not-found]
   ;; not-found can be the same as one of the values, so it's only used at the end
   (let [v (lookup m k ::missing)
         v (if (or (nil? v) (identical? ::missing v))
             ;; nil is a value too, unless there's another one
             (let [other (lookup-other m k ::missing)]
               (if (identical? ::missing other) v other))
             v)]
     (if (identical? ::missing v) not-found v))))

(defn- has-key? [m k]
  (not (identical? ::missing (lookup m k ::missing))))

(defn- replace-key [m k v]
  (if (has-key? m k)
    (assoc m k v)
    m))

(defn- assoc-any
  "Same as assoc, except that k can be any key. A Java map is copied, and a sorted map loses
  its order if k can't be compared with the keys in it."
  [m k v]
  (cond
    (not (map? m))
    (assoc (u/unsorted-map m) k v)

    (sorted? m)
    (try
      (assoc m k v)
      (catch ClassCastException _
        (assoc (into {} m) k v)))

    :else
    (assoc m k v)))

(defn- array? [x]
  (and (some? x) (not (coll? x)) (-> ^Object x .getClass .isArray)))

(defn- assoc-key
  "Same as assoc, except that the other keys that k can have are set too if they're there."
  [m k v]
  (cond
    (keyword? k)
    (-> (assoc-any m k v)
        (replace-key (string-key k) v))

    ;; k is a string if it has leading zeros
    (or (list-like? m) (array? m))
    (assoc (if (vector? m) m (vec m))
           (if (string? k) (u/parse-index k) k)
           v)

    (integer? k)
    (-> (assoc-any m k v)
        (replace-key (keyword (str k)) v)
        (replace-key (str k) v))

    ;; 007 is the same as 7 if it's not one of the keys
    (string? k)
    (if-let [n (when-not (or (has-key? m k) (has-key? m (keyword k)))
                 (u/parse-index k))]
      (assoc-key m n v)
      (-> (assoc-any m k v)
          (replace-key (keyword k) v)))

    ;; there's no k if the name is only a dot
    :else
    (assoc-any m k v)))

(defn- assoc-path [m path i v]
  (let [k    (nth path i nil)
        i    (inc i)
        more (< i (count path))]
    (assoc-key m k (if more
                     (assoc-path (get-accessor m k) path i v)
                     v))))

(defn assoc-accessor
  "Sets the value for a path, so that it's found by get-accessor. The values next to it are
  kept, the same as with assoc-in."
  [m path v]
  (assoc-path m path 0 v))
