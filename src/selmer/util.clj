(ns selmer.util
  (:require
    [clojure.java.io :as io]
    [clojure.string :as string])
  (:import java.io.StringReader
           java.util.regex.Pattern
           java.security.MessageDigest))

(defmacro exception [& [param & more :as params]]
  (if (class? param)
    `(throw (new ~param (str ~@more)))
    `(throw (Exception. (str ~@params)))))

(def ^:dynamic *custom-resource-path* nil)

(defn set-custom-resource-path!
  [path]
  (alter-var-root #'*custom-resource-path* (constantly path))
  (when (thread-bound? #'*custom-resource-path*)
    (set! *custom-resource-path* path)))

(def ^:dynamic *url-stream-handler* nil)

(defn set-url-stream-handler!
  [path]
  (alter-var-root #'*url-stream-handler* (constantly path))
  (when (thread-bound? #'*url-stream-handler*)
    (set! *url-stream-handler* path)))

(def ^:dynamic *escape-variables* true)

(defn turn-off-escaping! []
  (alter-var-root #'*escape-variables*
                  (constantly false)))

(defn turn-on-escaping! []
  (alter-var-root #'*escape-variables*
                  (constantly true)))

(defmacro with-escaping [& body]
  `(binding [*escape-variables* true]
     ~@body))

(defmacro without-escaping [& body]
  `(binding [*escape-variables* false]
     ~@body))

(defn html-escape
  "HTML-escapes the given string. Escapes the same characters as django's escape."
  [^String s]
  ;; This method is "Java in Clojure" for serious speedups.
  ;; Stolen from davidsantiago/quoin and modified.
  (if *escape-variables*
    (let [slength (count s)
          sb      (StringBuilder. slength)]
      (loop [idx 0]
        (if (>= idx slength)
          (.toString sb)
          (let [c (char (.charAt s idx))]
            (case c
              \& (.append sb "&amp;")
              \< (.append sb "&lt;")
              \> (.append sb "&gt;")
              \" (.append sb "&quot;")
              \' (.append sb "&#39;")
              (.append sb c))
            (recur (inc idx))))))
    s))

(defn pattern [& content]
  (re-pattern (string/join content)))

(defn read-char [^java.io.Reader rdr]
  (let [ch (.read rdr)]
    (if-not (== -1 ch) (char ch))))

(defn unsorted-map
  "Keywords can't be added to a sorted map with other keys, because they can't be compared,
  or to a Java map. Returns a map without an order in that case."
  [m]
  (cond
    (map? m)
    (if (and (sorted? m) (not-every? keyword? (take 1 (keys m))))
      (into {} m)
      m)

    (and (instance? java.util.Map m) (not (associative? m)))
    (into {} m)

    :else
    m))

(defn assoc-in*
  "Works best for small collections seemingly."
  [m ks v]
  (let [k (first ks)]
    (if (zero? (count ks))
      (assoc m k (assoc-in* (get m k) (next ks) v))
      (assoc m k v))))

;; default tag characters
(def ^:dynamic ^Character *tag-open* \{)
(def ^:dynamic ^Character *tag-close* \})
(def ^:dynamic ^Character *filter-open* \{)
(def ^:dynamic ^Character *filter-close* \})
(def ^:dynamic ^Character *tag-second* \%)
(def ^:dynamic ^Character *short-comment-second* \#)

;; tag regex patterns
(def ^:dynamic ^Pattern *tag-second-pattern* nil)
(def ^:dynamic ^Pattern *filter-open-pattern* nil)
(def ^:dynamic ^Pattern *filter-close-pattern* nil)
(def ^:dynamic ^Pattern *filter-pattern* nil)
(def ^:dynamic ^Pattern *tag-open-pattern* nil)
(def ^:dynamic ^Pattern *tag-close-pattern* nil)
(def ^:dynamic ^Pattern *tag-pattern* nil)
(def ^:dynamic ^Pattern *include-pattern* nil)
(def ^:dynamic ^Pattern *extends-pattern* nil)
(def ^:dynamic ^Pattern *block-pattern* nil)
(def ^:dynamic ^Pattern *block-super-pattern* nil)
(def ^:dynamic ^Pattern *endblock-pattern* nil)
(def ^:dynamic ^Pattern *embed-pattern* nil)
(def ^:dynamic ^Pattern *endembed-pattern* nil)

(def ^:dynamic *tags* nil)

;; when true, lines that only have tags without any output on them are dropped
(def ^:dynamic *trim-tag-lines* false)

;; The tags that come with Selmer, any other tag is a custom one.
(def built-in-tags
  #{:if :elif :else :endif
    :ifequal :endifequal
    :ifunequal :endifunequal
    :for :empty :endfor
    :block :endblock
    :with :endwith
    :safe :endsafe
    :comment :endcomment
    :verbatim :endverbatim
    :embed :endembed
    :extends :include
    :sum :cycle :now :firstof :script :style :debug})

(defn check-tag-args [args]
  (if (even? (count (filter #{\"} args)))
    args (throw (ex-info (str "malformed tag arguments in " args) {:args args}))))

(defn- trim-dashes
  "Separates the text between the delimiters of a tag from the dashes used for
  whitespace control. Returns [left? text right?], so the text in {%- if x %}
  gives [true \" if x \" false].

  A dash that's a part of something else is left in the text. It can be the end
  of a filter argument, as in {{xs|join:-}}, or of a line in a comment, as in
  {#---- comment ----#}."
  [^String text]
  (let [left?  (and (.startsWith text "-")
                    (some? (re-find #"\A-[^-]" text)))
        right? (and (.endsWith text "-")
                    (some? (re-find #"[^-]-\z" text))
                    (nil? (re-find #":[^\s\":|]*-\z" text)))]
    [left?
     (if (or left? right?)
       (subs text (if left? 1 0) (if right? (dec (count text)) (count text)))
       text)
     right?]))

(defn split-dashes
  "Same as trim-dashes, but for the source of a tag."
  [^String tag-str]
  (let [end (- (count tag-str) 2)]
    (if (< end 2)
      [false tag-str false]
      (let [[left? text right? :as split] (trim-dashes (subs tag-str 2 end))]
        (if (or left? right?)
          [left? (str (subs tag-str 0 2) text (subs tag-str end)) right?]
          (assoc split 1 tag-str))))))

(defn- variable-pattern
  "Matches a variable along with the delimiters, e.g. {{ foo|upper }}."
  []
  (pattern "\\" *tag-open* "\\" *filter-open* "[\\s\\S]*?\\" *filter-close* "\\" *tag-close*))

(defn- has-variable? [s]
  (string/includes? s (str *tag-open* *filter-open*)))

(defn- content-pattern
  "The args of a tag are separated by whitespace that's outside of doublequotes.
  Custom tags can take variables like {{ foo }}, so these aren't split either."
  [tag-type text]
  (cond
    (= :filter tag-type)
    #"(?:[^\"]|\"[^\"]*\")+"

    (and (has-variable? text)
         (not (built-in-tags (keyword (re-find #"[^\s\"]+" text)))))
    (pattern "(?:" (variable-pattern) "|[^\\s\"]|\"[^\"]*\")+")

    :else
    #"(?:[^\s\"]|\"[^\"]*\")+"))

(defn- spaced-pipe?
  "Checks for a pipe with whitespace next to it. It's called for each tag, and a regex would
  take much longer."
  [^String s]
  (loop [i (.indexOf s "|")]
    (cond
      (neg? i)
      false

      (or (and (pos? i)
               (Character/isWhitespace (.charAt s (dec i))))
          (and (< (inc i) (.length s))
               (Character/isWhitespace (.charAt s (inc i)))))
      true

      :else
      (recur (.indexOf s "|" (inc i))))))

(defn join-filters
  "Removes the whitespace around the pipes in the args of a tag. They are separated by
  whitespace, so foo | upper would be three of them. A pipe in doublequotes isn't changed, or
  one that doesn't have something on both sides. With filter? it also has to be true for the
  name behind the pipe."
  ([args]
   (join-filters args (constantly true)))
  ([args filter?]
   (string/replace args #"\"[^\"]*\"|(?<=[^\s|])\s*\|\s*(?=[^\s|])(?=([^\s|:]*))"
                   (fn [[match filter-name]]
                     ;; text in doublequotes doesn't have one
                     (if (and filter-name (filter? filter-name)) "|" match)))))

(def ^:private tags-with-filters
  #{"if" "elif" "ifequal" "ifunequal" "for" "with" "script" "style"})

(defn- join-tag-filters
  "The spaces around a pipe don't matter in tags that can have filters. In cycle and now a
  pipe is text, and custom tags get their args the way they're written. For firstof it depends
  on the filters, see selmer.tags/firstof-args."
  [tag-type text]
  (let [[_ tag-name args] (when (and (= :expr tag-type) (spaced-pipe? text))
                            (re-matches #"(?s)\s*([^\s\"]+)(.*)" text))]
    (if (contains? tags-with-filters tag-name)
      (str tag-name (join-filters args))
      text)))

(defn- tag-info [tag-type text]
  (let [[_ text] (trim-dashes text)
        content  (->> text
                      (check-tag-args)
                      (join-tag-filters tag-type)
                      (re-seq (content-pattern tag-type text))
                      (remove empty?)
                      (map (fn [^String s] (.trim s))))]
    (merge {:tag-type tag-type}
           (if (= :filter tag-type)
             {:tag-value (first content)}
             {:tag-name (keyword (first content))
              :args     (next content)}))))

(defn read-tag-info [rdr]
  (let [buf      (StringBuilder.)
        tag-type (if (= *filter-open* (read-char rdr)) :filter :expr)
        filter? (identical? :filter tag-type )]
    (loop [ch1 (read-char rdr)
           ch2 (read-char rdr)]
      (when-not (or (nil? ch1)
                    (and (if filter? (= *filter-close* ch1) (= *tag-second* ch1))
                         (= *tag-close* ch2)))
        (.append buf ch1)
        (recur ch2 (read-char rdr))))
    (let [tag (tag-info tag-type (.toString buf))]
      (when *tags*
        (swap! *tags* conj tag))
      tag)))

(defn parse-tag-info
  "Same as read-tag-info, for a tag that has already been read. It isn't added to
  the tags of the template."
  [^String tag-str]
  (tag-info (if (= *filter-open* (.charAt tag-str 1)) :filter :expr)
            (subs tag-str 2 (- (count tag-str) 2))))

(defn variable-tags
  "Returns the tags for all the variables like {{ foo|upper }} in a string."
  [s]
  (when (has-variable? s)
    (mapv parse-tag-info (re-seq (variable-pattern) s))))

(defn peek-rdr [^java.io.Reader rdr]
  (.mark rdr 1)
  (let [result (read-char rdr)]
    (.reset rdr)
    result))

(defmacro ->buf [[buf] & body]
  `(let [~buf (StringBuilder.)]
     (do ~@body)
     (.toString ~buf)))

(defn read-tag-content
  "Reads the rest of a tag or a short comment, after the character that opens it.
  Returns all of it, including the delimiters."
  [^java.io.Reader rdr]
  (let [second-char (read-char rdr)
        comment?    (= *short-comment-second* second-char)
        closing     (int (cond
                           comment?                      *short-comment-second*
                           (= *filter-open* second-char) *filter-close*
                           :else                         *tag-second*))
        tag-close   (int *tag-close*)
        buf         (StringBuilder. (str *tag-open* second-char))]
    ;; {#} is a comment, but {%} isn't a tag
    (loop [previous (long (if comment? closing -1))]
      (let [ch (.read rdr)]
        (when (neg? ch)
          (throw (if comment?
                   (ex-info "short-form comment tag was not closed" {})
                   (java.io.EOFException. (str "Expected closing delimiter: " buf)))))
        (.append buf (char ch))
        (when-not (and (== closing previous) (== tag-close ch))
          (recur ch))))
    (.toString buf)))

(defn get-tag-name
  "Returns the name of the tag, or nil if it's a variable or a comment."
  [^String tag-str]
  (when (= *tag-second* (.charAt tag-str 1))
    (re-find #"[^\s\"]+" (subs tag-str 2 (- (count tag-str) 2)))))

(defn read-until-tag
  "Reads up to the end of the tag with the given name. Everything in front of it
  is just text, even if it looks like a tag. Returns the text and the source of
  the tag, which is nil if there isn't one.

  Tags that have the opening name need a closing tag of their own."
  [rdr closing & [opening]]
  (let [buf (StringBuilder.)]
    (loop [open 1, start -1, previous nil]
      (let [ch (read-char rdr)]
        (when ch (.append buf ch))
        (cond
          (nil? ch)
          [(.toString buf) nil]

          (and (= *tag-open* previous) (= *tag-second* ch))
          (recur open (- (.length buf) 2) nil)

          (and (= *tag-second* previous) (= *tag-close* ch) (not (neg? start)))
          (let [tag-name (-> (.substring buf start) split-dashes second get-tag-name)
                open     (long (cond
                                 (= closing tag-name) (dec open)
                                 (= opening tag-name) (inc open)
                                 :else open))]
            (if (zero? open)
              [(.substring buf 0 start) (.substring buf start)]
              (recur open -1 nil)))

          :else
          (recur open start ch))))))

(defn open-tag? [ch rdr]
  (and (= *tag-open* ch)
       (let [next-ch (peek-rdr rdr)]
         (or (= *filter-open* next-ch)
             (= *tag-second* next-ch)))))

(defn open-short-comment? [ch rdr]
  (and (= *tag-open* ch)
       (let [next-ch (peek-rdr rdr)]
         (= *short-comment-second* next-ch))))

(defn split-by-args [s]
  (let [rdr (StringReader. s)
        buf (StringBuilder.)]
    (loop [items []
           ch    (read-char rdr)
           open? false]
      (cond
        (nil? ch) items

        (and open? (= ch \"))
        (let [value (.trim (.toString buf))]
          (.setLength buf 0)
          (recur (conj items value) (read-char rdr) false))

        (= ch \")
        (recur items (read-char rdr) true)

        (and (not open?) (= ch \=))
        (let [id (.trim (.toString buf))]
          (.setLength buf 0)
          (recur (conj items id) (read-char rdr) open?))

        :else
        (do
          (.append buf ch)
          (recur items (read-char rdr) open?))))))

(defn tokenize-tag-args [args]
  (let [input (if (string? args)
                args
                (string/join " " args))
        rdr   (StringReader. input)
        buf   (StringBuilder.)]
     (loop [items []
            ^Character ch    (read-char rdr)
            open? false]
       (cond
         (nil? ch)
         (let [value (.trim (.toString buf))]
           (cond-> items (not (empty? value)) (conj value)))

         (= ch \")
         (do
           (.append buf ch)
           (recur items (read-char rdr) (not open?)))

         (and (not open?) (or (Character/isWhitespace ^Character ch) (= ch \=)))
        (let [value (.trim (.toString buf))]
          (.setLength buf 0)
          (recur (cond-> items (not (empty? value)) (conj value))
                 (read-char rdr)
                 open?))

        :else
        (do
          (.append buf ch)
          (recur items (read-char rdr) open?))))))

(defn on-windows?
  "Do we seem to be running on Windows?"
  []
  (-> (System/getProperty "os.name")
      clojure.string/lower-case
      (clojure.string/includes? "windows")))

(defn looks-like-absolute-file-path?
  "Does the resource path seem to be an absolute file path, considering
  the system file separator, and (when running on Windows) the
  possibility of a drive letter prefix?"
  [^java.lang.String path]
  (or (.startsWith path java.io.File/separator)
      (and (on-windows?) (re-matches #"[a-zA-Z]:.*" path))))

(def ^:dynamic *resource-fn*
  "Var to override the implementation of io/resource. Used by babashka."
  io/resource)

(defn- file-url
  "A # or a ? in the path isn't the end of it, as it would be in a URL."
  [^String path]
  (java.net.URL. (-> path (string/replace "#" "%23") (string/replace "?" "%3F"))))

(defn resource-path [template]
  (if (instance? java.net.URL template)
    template
    (if-let [path *custom-resource-path*]
      (let [f (str path template)]
        (cond
          (looks-like-absolute-file-path? f) (.toURL (.toURI (io/file f)))
          (.startsWith f "file:/") (file-url f)
          (.startsWith f "jar:file:/") (file-url f)
          *url-stream-handler*
          (java.net.URL. nil f
                         ^java.net.URLStreamHandler *url-stream-handler*)
          :else (*resource-fn* f)))
      (cond
        *url-stream-handler* (java.net.URL. nil ^String template
                                            ^java.net.URLStreamHandler *url-stream-handler*)
        :else (*resource-fn* template)))))

(defn resource-last-modified [^java.net.URL resource]
  (try
    (let [^java.io.File file (if (= "file" (.getProtocol resource))
                               ;; decodes the path, a space is %20 in a URL
                               (io/as-file resource)
                               (io/file (.getPath resource)))]
      (.lastModified file))
    (catch NullPointerException _ -1)))

(defn check-template-exists [^java.net.URL resource]
  (when-not resource
    (exception "template: \"" (.getPath ^java.net.URL resource) "\" not found")))

(def default-missing-value-formatter (constantly ""))

(def ^:dynamic *missing-value-formatter* default-missing-value-formatter)
(def ^:dynamic *filter-missing-values* true)

(defn set-missing-value-formatter!
  "Takes a function of two arguments which is called on a missing value.
   The function should return the value to be output in place of an empty string
   (which is the default from 'default-missing-value-formatter').

   Call with named argument :filter-missing-values true to force filtering of missing
   values (although for most use cases this will not make sense).

   Arguments to missing-value-fn:
   tag - map with data for the tag being evaluated.
         Contains the key :tag-type with the value :filter or :expr (for filter or expression tag types.
         For :filter:
            tag-value - the contents of the filter tag as a string.
         For :expr:
            tag-name - the name of the expression.
            args - the args provided to the expression.
   context-map - the context-map provided to the render function."
  [missing-value-fn & {:keys [filter-missing-values] :or {filter-missing-values false}}]
  (alter-var-root #'*missing-value-formatter* (constantly missing-value-fn))
  (alter-var-root #'*filter-missing-values* (constantly filter-missing-values)))

(defn parse-index
  "Returns the number for a string with only digits, or nil if it's anything else or if it's
  too large for a Long."
  [^String s]
  (when (re-matches #"\d+" s)
    (try
      (Long/valueOf s)
      (catch NumberFormatException _ nil))))

(defn fix-accessor
  "Turns strings into keywords and strings like \"0\" into Longs
so it can access vectors as well as maps. One like \"007\" stays a
string, since it can be a key that's written like that too."
  [ks]
  (mapv (fn [^String s]
          (if-let [n (parse-index s)]
            (if (and (.startsWith s "0") (> (.length s) 1)) s n)
            (keyword s)))
        ks))

(defn parse-accessor
  "Split accessors like foo.bar.baz by the dot.
   But if there is a double dot '..' then it will leave it"
  [^String accessor]
  (->> (string/split accessor #"(?<!\.)\.(?!\.)")
       (map (fn [s] (string/replace s ".." ".")))
       (fix-accessor)))

(defn ffind
  "finds and returns the first element in a collection where function f evaluates to true."
  [f coll]
  (some
    (fn [e] (and (f e) e))
    coll))

(defn hex [algo ^String s]
  (let [algo (case algo
               "md5" "MD5"
               "sha" "SHA-1"
               "sha256" "SHA-256"
               "sha384" "SHA-384"
               "sha512" "SHA-512"
               (throw (IllegalArgumentException. (str "'" algo "' is not a valid hash algorithm."))))
        algo (MessageDigest/getInstance algo)
        bs (.digest algo (.getBytes s "UTF-8"))]
    ;; two digits for each byte, BigInteger leaves out the leading zeros
    (format (str "%0" (* 2 (count bs)) "x") (BigInteger. 1 bs))))

;; Deprecation warning infrastructure
(def ^:dynamic *warn-on-deprecated-keys* true)

(defonce ^:private warned-keys (atom #{}))

(def ^:private tools-logging-log*
  (try
    (require 'clojure.tools.logging)
    (require 'clojure.tools.logging.impl)
    (let [get-logger (resolve 'clojure.tools.logging.impl/get-logger)
          factory    @(resolve 'clojure.tools.logging/*logger-factory*)
          logger     (get-logger factory "selmer.util")
          log*       (resolve 'clojure.tools.logging/log*)]
      (fn [message]
        (log* logger :warn nil message)))
    (catch Exception _
      nil)))

(defn- default-deprecation-warning-handler
  "Default handler that tries clojure.tools.logging first, falls back to stderr."
  [message]
  (if tools-logging-log*
    (tools-logging-log* message)
    (binding [*out* *err*]
      (println "DEPRECATION WARNING:" message))))

(def ^:dynamic *deprecation-warning-handler* default-deprecation-warning-handler)

(defn deprecated-key-lookup
  "Looks up a key in context-map, preferring the namespaced version (e.g. :selmer/async)
   but falling back to the non-namespaced version (e.g. :async) with a deprecation warning.
   The warning is only emitted once per key per JVM session."
  [context-map namespaced-key non-namespaced-key]
  (if (contains? context-map namespaced-key)
    (get context-map namespaced-key)
    (when (contains? context-map non-namespaced-key)
      (when (and *warn-on-deprecated-keys*
                 (not (contains? @warned-keys non-namespaced-key)))
        (swap! warned-keys conj non-namespaced-key)
        (*deprecation-warning-handler*
          (str "Using " non-namespaced-key " in context is deprecated. "
               "Please use " namespaced-key " instead.")))
      (get context-map non-namespaced-key))))
