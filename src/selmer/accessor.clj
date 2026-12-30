(ns selmer.accessor
  "Gets and sets the values for the names in a template. A name like foo.bar.0 is turned
  into the path [:foo :bar 0] by selmer.util/parse-accessor. The keys in the data don't
  have to be the same as the ones in the path, so :foo can also be the string \"foo\"."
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

(defn- string-key
  "Returns the string for a keyword, or nil for any other key."
  [k]
  (when (keyword? k)
    (if-let [n (namespace k)]
      (str n "/" (name k))
      (name k))))

(defn get-accessor
  "Returns the value of `k` from map `m`, either as a keyword or string lookup."
  [m k]
  (let [v (lookup m k nil)]
    (if (nil? v)
      (when-let [s (string-key k)]
        (lookup m s nil))
      v)))

(defn assoc-accessor
  "Sets the value for a path, so that it's found by get-accessor. It's the same as assoc-in,
  except that a key that's a string in the map is set too, and the values next to it are kept."
  [m [k & path] v]
  (let [v (if path
            (assoc-accessor (get-accessor m k) path v)
            v)
        m (assoc (u/unsorted-map m) k v)
        s (string-key k)]
    (if (and s (not= ::missing (lookup m s ::missing)))
      (assoc m s v)
      m)))

(defn has-nil?
  "Checks if `k` is in the map with nil as the value, either as a keyword or a string."
  [m k]
  (or (nil? (lookup m k ::missing))
      (when-let [s (string-key k)]
        (nil? (lookup m s ::missing)))))
