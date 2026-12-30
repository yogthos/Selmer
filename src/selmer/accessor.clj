(ns selmer.accessor
  "Gets and sets the values for the names in a template. A name like foo.bar.0 is turned
  into the path [:foo :bar 0] by selmer.util/parse-accessor. The keys in the data don't
  have to be the same as the ones in the path:

  - :foo can also be the string \"foo\"
  - 0 can be the index of a list, or one of the keys 0, :0 and \"0\"

  An argument of a filter is always a string, so \"foo\" and \"0\" can be any of these too."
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

(defn- number-key [k]
  (keyword (str k)))

(defn- list-like?
  "Checks for anything that has its items in order, like a lazy sequence or an ArrayList."
  [x]
  (or (sequential? x) (instance? java.util.List x)))

(defn entry->vector
  "An entry of a Java map isn't a list with the key and the value, like it is in Clojure.
  Anything else is returned as is."
  [x]
  (if (and (not (vector? x)) (instance? java.util.Map$Entry x))
    [(key x) (val x)]
    x))

(defn- starts-with-digit? [^String s]
  (and (pos? (.length s))
       (Character/isDigit (.charAt s 0))))

(declare get-accessor)

(defn- lookup-other
  "Looks for the other keys that k can have in the data."
  [m k not-found]
  (cond
    (nil? m)
    not-found

    (keyword? k)
    (lookup m (string-key k) not-found)

    (string? k)
    (if (starts-with-digit? k)
      (get-accessor m (first (u/fix-accessor [k])) not-found)
      (lookup m (keyword k) not-found))

    ;; get has already looked in a vector
    (or (vector? m) (not (integer? k)))
    not-found

    (list-like? m)
    ;; nth only takes an int
    (if (<= k Integer/MAX_VALUE)
      (nth (seq m) k not-found)
      not-found)

    (instance? java.util.Map$Entry m)
    (get (entry->vector m) k not-found)

    :else
    (get-accessor m (number-key k) not-found)))

(defn get-accessor
  "Returns the value for a part of a path, or not-found if there isn't one."
  ([m k]
   (let [v (lookup m k nil)]
     (if (nil? v)
       (lookup-other m k nil)
       v)))
  ([m k not-found]
   (let [v (lookup m k not-found)]
     (if (or (nil? v) (identical? not-found v))
       ;; nil is a value too, unless there's another one
       (let [other (lookup-other m k not-found)]
         (if (identical? not-found other) v other))
       v))))

(defn- replace-key [m k v]
  (if (identical? ::missing (lookup m k ::missing))
    m
    (assoc m k v)))

(defn- assoc-key
  "Same as assoc, except that the other keys that k can have are set too if they're there."
  [m k v]
  (cond
    (keyword? k)
    (-> (u/unsorted-map m)
        (assoc k v)
        (replace-key (string-key k) v))

    (not (integer? k))
    (assoc (u/unsorted-map m) k v)

    (list-like? m)
    (assoc (if (vector? m) m (vec m)) k v)

    :else
    (-> (u/unsorted-map m)
        (assoc k v)
        (replace-key (number-key k) v)
        (replace-key (str k) v))))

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
