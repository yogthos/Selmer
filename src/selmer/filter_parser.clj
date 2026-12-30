(ns selmer.filter-parser
  "Accessors are separated by dots like {{ foo.bar.0 }}
  which gets translated into (get-in context-map [:foo :bar 0]). So you
  can nest vectors and maps in your context-map.

  Filters can be applied by separating then from the accessor
  with pipes: {{ foo|lower|capitalize }}. They are applied one after
  the other from left to right. Arguments can be passed to a filter
  separated by colons: {{ foo|pluralize:y:ies }}. If an argument includes
  spaces you can enclose it with doublequotes or colons: {{ foo|join:\", \" }}.

  You can escape doublequotes inside doublequotes. And you can put colons
  inside doublequotes which will be ignored for the purpose of separating
  arguments."
  (:require
   [selmer.filters :refer [get-filter]]
   [selmer.util :as u :refer [parse-accessor]]
   [clojure.string :as str]))

;;; More Utils
(def ^{:arglists '([s])} escape-html*
  "HTML-escapes the given string. Escapes the same characters as django's escape."
  u/html-escape)

(defn strip-doublequotes
  "Removes doublequotes from the start and end of a string if any."
  [^String s]
  (if (and (> (count s) 1)
           (= \" (first s) (.charAt s (dec (count s)))))
    (.substring s 1 (dec (count s)))
    s))

(defn- safe-value?
  "True for values marked as [:safe value]."
  [x]
  (and (vector? x) (= :safe (first x))))

(defn unwrap-safe
  "Returns the value inside [:safe value], anything else is returned as is."
  [x]
  (if (safe-value? x) (second x) x))

(defn- safe-output
  "Returns a value that shouldn't be escaped. If it's false then it's converted to a
  string, because the renderer takes false for a missing value."
  [x]
  (let [x (unwrap-safe x)]
    (if (false? x) "false" x)))

(defn escape-html
  "Must have the form [:safe safe-string] to prevent escaping. Alternatively,
  you can call selmer.util/turn-off-escaping! to turn it off completely.

  If it is marked as :safe, the value will be returned as-is, otherwise it
  will be converted to a string even if it is not escaped."
  [x]
  (if (safe-value? x)
    (safe-output x)
    (let [s (str x)]
      (escape-html* s))))

;;; Compile filters

(defn fix-filter-args
  "Map any sort of needed fixes to the arguments before passing them
to the filters. Only strips enclosing doublequotes for now."
  [args]
  ;; TODO - figure out what kind of extra args filters can take
  (map (fn [^String s]
         (strip-doublequotes s))
       args))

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
  "Sets the value for a path, so that it's found by get-accessor. It's the same as assoc-in
  for maps with keywords. For strings, it keeps the values that are next to the new one."
  [m [k & path] v]
  (let [v (if path
            (assoc-accessor (get-accessor m k) path v)
            v)
        m (assoc (u/unsorted-map m) k v)
        s (string-key k)]
    ;; it would be used instead of the nil
    (if (and s (nil? v) (some? (lookup m s nil)))
      (assoc m s nil)
      m)))

(defn- has-nil?
  "Checks if `k` is in the map with nil as the value, either as a keyword or a string."
  [m k]
  (or (nil? (lookup m k ::missing))
      (when-let [s (string-key k)]
        (nil? (lookup m s ::missing)))))

(defn- reference-path
  "Returns the path for an argument like @foo.bar, or nil if it's a literal."
  [^String arg]
  (when (and (> (count arg) 1) (.startsWith arg "@"))
    (parse-accessor (subs arg 1))))

(defn lookup-args
  "Given a context map, return a function that accepts a filter
  argument and if it begins with @, return the value from the
  context map instead of treating it as a literal."
  [context-map]
  (fn [arg]
    (if-let [accessor (reference-path arg)]
      (let [parent (reduce get-accessor context-map (butlast accessor))
            value  (get-accessor parent (last accessor))]
        ;; nil can be the value too, it's only a literal if there's nothing there
        (if (and (nil? value) (not (has-nil? parent (last accessor))))
          arg
          value))
      arg)))

(defn- escape-filter-input
  "Escapes a value passed to a filter that adds HTML, unless it's marked as safe."
  [x]
  (cond
    (nil? x)        nil
    (safe-value? x) (str (second x))
    :else           (escape-html* (str x))))

(defn- split-filter
  "Splits a string like \"pluralize:y:ies\" into the name of a filter and its
  arguments."
  [s]
  ;; Ignore colons inside doublequotes
  (let [[filter-name & args] (re-seq #"(?:[^:\"]|\"[^\"]*\")+" s)]
    (cons filter-name (fix-filter-args args))))

(defn filter-str->fn
  "Turns a filter string like \"pluralize:y:ies\" into a function that
expects a value obtained from a context map or from a previously
applied filter.

Filters get the plain value when it's marked as [:safe value]. Filters that
add HTML get their input escaped, unless it's marked as safe, and their
result is marked as safe."
  [s]
  (let [[filter-name & args] (split-filter s)
        filter (get-filter filter-name)]
    (if filter
      (if (:selmer/adds-html (meta filter))
        (fn [x context-map]
          [:safe (apply filter
                        (escape-filter-input x)
                        (map (comp escape-filter-input (lookup-args context-map)) args))])
        (fn [x context-map]
          (apply filter (unwrap-safe x) (map (lookup-args context-map) args))))
      (throw (ex-info (str "No filter defined with the name '" filter-name "'")
                      {:filter-name filter-name})))))

(defn- compile-filter
  "Returns a fn that looks up the filter for a string like \"pluralize:y:ies\". It waits
  until the filter is used, because a filter can be added after the template is parsed."
  [s]
  (let [filter (atom nil)]
    (fn []
      (or @filter
          (reset! filter (filter-str->fn s))))))

(def safe-filter ::selmer-safe-filter)

(defn literal? [^String val]
  (or
    (and (.startsWith val "\"") (.endsWith val "\""))
    (re-matches #"-?(?:[0-9]*\.)?[0-9]+" val)))

(defn parse-literal [^String val]
  (if (.startsWith val "\"")
    (subs val 1 (dec (count val)))
    val))

(defn arg-values
  "Returns the parts of a tag argument that can be looked up in the context map.
  It's what's inside of the variables like {{ foo|upper }}, or the argument itself
  when it doesn't have any."
  [arg]
  (or (when-not (literal? arg)
        (seq (keep :tag-value (u/variable-tags arg))))
      [arg]))

(defn- apply-filters [val s filter-strs filters context-map]
  (reduce
    (fn [acc [filter-str lookup]]
      (let [filter (lookup)]
        (try (filter acc context-map)
             (catch Exception e
               (throw (ex-info (str "On filter body '" s "' and filter '" filter-str "' this error occurred:" (.getMessage e))
                               {:filters filters
                                :filter-str filter-str
                                :body s}
                               e))))))
    val
    (map vector filter-strs filters)))

(defn split-value [s]
  (->> s
       ;; Ignore pipes and allow escaped doublequotes inside doublequotes
       (re-seq #"\w*(?:[^|\"]|\"[^\"]*\")+")
       (map str/trim)))

(defn- context-args
  "Returns the paths of the filter arguments that are taken from the context map,
  e.g. add:@foo."
  [filter-strs]
  (->> filter-strs
       (mapcat (comp rest split-filter))
       (keep reference-path)))

(defn variable-paths
  "Returns the paths that a string like foo.bar|filter:@baz looks up in the
  context map, which are [:foo :bar] and [:baz]. The result is the same for
  {{foo.bar|filter:@baz}}."
  [s]
  (if (str/starts-with? (str s) (str u/*tag-open* u/*filter-open*))
    (mapcat (comp variable-paths :tag-value) (u/variable-tags s))
    (let [[val & filter-strs] (some-> s split-value)
          paths               (context-args filter-strs)]
      ;; a tag can also have keywords like :foo and numbers like \5
      (if (or (nil? val) (literal? val) (re-matches #"[:\\].*" val))
        paths
        (cons (parse-accessor val) paths)))))

(defn compile-filter-body
  "Turns a string like foo|filter1:x|filter2:y into a fn that expects a
 context-map and will apply the filters one after the other to the value
 from the map. It will escape the end result unless the last
 filter is \"safe\" or when it's called with escape? equal to true,
 which is the default behavior.

 String and number literals come from the template, so they're only escaped
 when a filter is passed an argument from the context map.

 The function f gets the result of the filters before it's escaped. It isn't
 called for missing values."
  ([s] (compile-filter-body s true))
  ([s escape?] (compile-filter-body s escape? identity))
  ([s escape? f]
   (let [[val & filter-strs] (split-value s)
         accessor (parse-accessor val)
         filters  (mapv compile-filter filter-strs)]
     (if (literal? val)
       (let [escape-literal? (boolean (seq (context-args filter-strs)))]
         (fn [context-map]
           (let [x (f (apply-filters
                        (parse-literal val)
                        s
                        filter-strs
                        filters
                        context-map))]
             (cond
               (not escape?) x
               (and escape-literal? (not (safe-filter context-map))) (escape-html x)
               :else (safe-output x)))))
       (fn runtime-test [context-map]
         (let [val (reduce get-accessor context-map accessor)]
           (when (or (not (nil? val)) (and selmer.util/*filter-missing-values* (seq filters)))
             (let [x (f (apply-filters
                          val
                          s
                          filter-strs
                          filters
                          context-map))]
               ;; Escape by default unless the last filter is 'safe' or safe-filter is set in the context-map
               (cond
                 (not escape?) x
                 (safe-filter context-map) (safe-output x)
                 :else (escape-html x))))))))))

(defn- default-check
  "Returns a fn that checks if there's a value for a filter like default:@foo in the
  context map, or nil if the filter isn't a default. It has to be a list, so false is
  the same as nil."
  [filter-str]
  (let [[filter-name arg] (split-filter filter-str)]
    (when (#{"default" "default-if-empty"} filter-name)
      (if-let [path (reference-path arg)]
        #(boolean (reduce get-accessor % path))
        (constantly true)))))

(defn- unwrap-list
  "Returns the list that was marked by the safe filter. One from the context map can look
  the same, as in [:safe :draft], so this goes by the metadata."
  [x]
  (if (:selmer/safe (meta x)) (unwrap-safe x) x))

(defn compile-items
  "Turns the items of a for tag, like foo|filter1:x|filter2:y, into a fn that expects a
  context-map and returns the list to loop over, or nil if it's missing.

  Most filters need a list. If it's missing then they're skipped up to the first default
  or default-if-empty. A default like default:@bar is skipped when bar is missing as
  well, because it would be the text @bar. With a default, false is the same as a missing
  list."
  [s]
  (let [[val & filter-strs] (split-value s)
        lookup   (compile-filter-body val false)
        filters  (mapv (fn [filter-str]
                         {:text       filter-str
                          :lookup     (compile-filter filter-str)
                          :has-value? (default-check filter-str)})
                       filter-strs)
        default? (some :has-value? filters)]
    (fn [context-map]
      (let [value   (lookup context-map)
            unset?  (and default? (false? (unwrap-list value)))
            items   (when-not unset? value)
            filters (remove (fn [{:keys [has-value?]}]
                              (and has-value? (not (has-value? context-map))))
                            filters)
            filters (cond
                      (some? (unwrap-list items))           filters
                      (or unset? u/*filter-missing-values*) (drop-while (complement :has-value?) filters))]
        (if (empty? filters)
          (unwrap-list items)
          (let [items (unwrap-list (apply-filters items s (map :text filters) (map :lookup filters) context-map))]
            ;; nil is for a missing list, and there was something to filter
            (if (nil? items) [] items)))))))
