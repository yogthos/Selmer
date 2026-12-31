(ns selmer.tags
  (:require
    clojure.java.io
    [clojure.string :as str]
    selmer.node
    [selmer.accessor :refer [assoc-accessor entry->vector get-accessor]]
    [selmer.filter-parser :refer [arg-values safe-filter compile-filter-body compile-items
                                  escape-html escape-html* split-value unwrap-safe]]
    [selmer.filters :refer [filters get-filter]]
    [selmer.util :refer :all])
  (:import [selmer.node TextNode]))

;; A tag can modify the context map for its body
;; It has full control of its body which means that it has to
;; take care of its compilation.

(defn create-value-mappings [context-map ids value]
  (if (= 1 (count ids))
    (assoc-accessor context-map (first ids) value)
    ;; there can be more names than values
    (loop [context-map context-map
           ids         (seq ids)
           values      (seq (entry->vector value))]
      (if ids
        (recur (assoc-accessor context-map (first ids) (first values))
               (next ids)
               (next values))
        context-map))))

(defn aggregate-args
  "Splits the args of a for tag into the names and what comes after them, which
  is (\"in\" items)."
  [args]
  (let [[ids items] (split-with (partial not= "in") args)]
    [(->> ids
          (mapcat #(.split ^String % ","))
          (remove empty?))
     items]))

;; The for tag doesn't need these two anymore, but they're public.
(defn compile-filters [items filter-names]
  (map #(compile-filter-body (str items "|" %) false) filter-names))

(defn apply-filters [item filters context-map items]
  (reduce
    (fn [value filter]
      (filter (assoc context-map
                (keyword items) value
                (name items) value)))
    item filters))

(defn- invalid-args [tag-name args]
  (ex-info (str "invalid arguments passed to '" tag-name "' tag: " (vec args))
           {:args args}))

(defn- check-args [tag-name args]
  (when (empty? args)
    (throw (invalid-args tag-name args))))

(defn for-handler [args tag-content render rdr]
  ;; there has to be something after the "in"
  (when-not (some #{"in"} (butlast args))
    (throw (invalid-args "for" args)))
  (let [content       (tag-content rdr :for :empty :endfor)
        for-content   (get-in content [:for :content])
        empty-content (get-in content [:empty :content])
        [ids [_ items]] (aggregate-args args)
        ids           (mapv parse-accessor ids)
        path          (parse-accessor (first (split-value items)))
        lookup-items  (compile-items items)]
    (fn [context-map]
      (let [buf   (StringBuilder.)
            items (lookup-items context-map)]
        (if (and (not empty-content) (nil? items))
          ;item was not in the context map and it didn't have a default or an {% empty %} fallback
          (.append buf (*missing-value-formatter* {:tag-name :for :args path} context-map))
          ;item was in context map, keep going
          (let [length (count items)]
            (if (and empty-content (empty? items))
              (.append buf (render empty-content context-map))
              (let [item-mappings (map #(create-value-mappings context-map ids %) items)]
                (doseq [[counter [value previous]]
                        (map-indexed vector
                                     (map vector item-mappings (cons nil item-mappings)))]
                  (let [loop-info
                        {:length      length
                         :counter0    counter
                         :counter     (inc counter)
                         :revcounter  (- length (inc counter))
                         :revcounter0 (- length counter)
                         :first       (= counter 0)
                         :last        (= counter (dec length))
                         :parentloop  (:forloop context-map)
                         :previous    previous}]
                    (->> (assoc value :forloop loop-info)
                         (render for-content)
                         (.append buf))))))))
        (.toString buf)))))

(defn render-if [render context-map condition first-block second-block]
  (render
    (cond
      (and condition first-block)
      (:content first-block)

      (and (not condition) first-block)
      (:content second-block)

      condition
      (:content second-block)

      :else [(TextNode. "")])
    context-map))

(defn if-result [value]
  (condp = value
    nil false
    "" false
    "false" false
    false false
    true))

(defn match-comparator [op]
  (condp = op ">" > "<" < "=" == ">=" >= "<=" <=
         (throw (ex-info (str "Unrecognized operator in 'if' statement: " op)
                         {:args op}))))

(defn- num?
  "Checks if a string is a number. Doubles can look like 1.0E7."
  [v]
  (and v (re-matches #"-?(?:[0-9]*\.)?[0-9]+|-?[0-9]+\.[0-9]+E-?[0-9]{1,3}" v)))

(defn- compile-later
  "Returns a fn that calls compile with the args when it's needed for the first time, and
  then calls the result with the context map. If there's a mistake in the template, then
  it's an error in each render. A lazy sequence is just empty after the first error."
  [compile & args]
  (let [compiled (delay (apply compile args))]
    (fn [context-map]
      (@compiled context-map))))

(defn- compile-value
  "Compiles an arg that's compared with something, so it's not escaped. It returns
  nil for a missing value. If it's a filter that returns nil then it's an empty
  string, the same as in the output."
  [arg]
  (compile-later compile-filter-body arg false #(if (nil? %) "" (unwrap-safe %))))

(defn- text [x]
  (some-> x str))

(defn- not-blank
  "Returns nil for an empty string or list, and the value for anything else."
  [x]
  (when-not (or (= "" x) (and (coll? x) (empty? x)))
    x))

(defn- equal-values?
  "Checks if values are equal, or if they look the same. The ones in a template are
  strings, so that's how 5 is equal to \"5\"."
  [& values]
  (or (apply = values)
      (apply = (map text values))))

(defn- number-text
  "Same as text, except that 1/2 is 0.5, since a ratio can't be parsed."
  [x]
  (text (if (ratio? x) (double x) x)))

(defn- exact-number
  "Returns the number for a value or its text without rounding it, or nil if it doesn't
  look like a number."
  [x]
  (if (decimal? x)
    x
    (let [s (number-text x)]
      ;; it takes a long time to parse a string with thousands of digits
      (when (and (< (count s) 200) (num? s))
        (BigDecimal. ^String s)))))

(defn- equal-numbers?
  "Checks if values are the same number, even if it's 2 and 2.0."
  [x y]
  (let [x (exact-number x)
        y (exact-number y)]
    (and x y (== x y))))

(defn- parse-double-value [v]
  (java.lang.Double/parseDouble v))

(defn- parse-number-value [v]
  (or (exact-number v) (parse-double-value v)))

(defn parse-numeric-params [p1 op p2]
  (let [comparator (match-comparator op)]
    (cond
      (and (not (num? p1)) (not (num? p2)))
      [#(comparator (parse-number-value %1) (parse-number-value %2)) p1 p2]

      (num? p1)
      (let [n (parse-number-value p1)]
        [#(comparator n (parse-number-value %)) nil p2])

      (num? p2)
      (let [n (parse-number-value p2)]
        [#(comparator (parse-number-value %) n) p1 nil]))))

(defn numeric-expression-evaluation [[comparator context-key1 context-key2]]
  ; Parse the filter bodies first and close over them.
  ; This makes them cached.
  (let [args (mapv compile-value (remove nil? [context-key1 context-key2]))]
    (fn [context-map]
      (let [values (map #(number-text (not-blank (% context-map))) args)]
        ; a missing value isn't bigger or smaller than anything
        (when (every? some? values)
          (apply comparator values))))))

(defn if-any-all-fn [op params]
  ; op is either the function "some" or "any"
  (let [filters (mapv #(compile-later compile-filter-body %) params)]
    (fn if-any-all-runtime-test [context-map]
      ; We want to short-circuit here, in case
      ; the first arg is true for ANY, or false for ALL.
      (op (fn [f] (-> context-map (f) (if-result)))
          filters))))

(defn parse-eq-arg [^String arg-string]
  (if (or (= \: (first arg-string)) (num? arg-string))
    arg-string
    (compile-value arg-string)))

(defn- lookup-eq-args [args context-map]
  (map #(if (fn? %) (% context-map) %) args))

(defn if-condition-fn
  "Compiles an if form into a function that takes a context-map, and returns true or false."
  [params]
  (let [negate  (= "not" (first params))
        params  (if negate (rest params)
                           params)
        eval-fn (cond
                  ; just a normal, single argument if.
                  (= (count params) 1)
                  (compile-filter-body (first params))

                  ; the any/all version, like {% if any a b c %}
                  (#{"any" "all"} (first params))
                  (let [op     (first params)
                        params (rest params)]
                    (if-any-all-fn (if (= "any" op) some every?) params))

                  ; Do an equals comparison, for instance with a string comparison
                  (and (= 3 (count params)) (= (second params) "="))
                  (let [[p1 _ p3] params
                        args (mapv parse-eq-arg [p1 p3])]
                    (fn [context-map]
                      (let [values (lookup-eq-args args context-map)]
                        (or (apply equal-values? values)
                            (apply equal-numbers? values)))))

                  ; it has to be a numeric expression like 1 > 2
                  (= 3 (count params))
                  (let [[p1 p2 p3] params]
                    (numeric-expression-evaluation (parse-numeric-params p1 p2 p3)))

                  :else
                  (throw (invalid-args "if" (if negate (cons "not" params) params))))]
    (if negate
      (fn if-cond-fn-negated [context-map] (not (if-result (eval-fn context-map))))
      (fn if-cond-fn [context-map] (if-result (eval-fn context-map))))))

(defn compare-tag [args comparator render success failure]
  (fn [context-map]
    (let [condition (apply comparator (lookup-eq-args args context-map))]
      (render-if render context-map condition success failure))))

(defn if-handler [params tag-content render rdr]
  ; The main idea of this function is to generate a list of test conditions and corresponding content,
  ; then going though them in order until a test is successful, and then returning the contents belonging to
  ; that test.

  ; tag-content is key here as it's in charge of parsing the template.
  ; The rest just renders out based on what it generates
  (let [{if-tags :if elif-tags-list :elif else-tags :else} (tag-content rdr :if :elif :else :endif)
        ; Conditions is a list of tests with their corresponding content.
        ; First comes the if clause
        conditions (->> [{:args params :content (:content if-tags)}
                         ; then any elifs
                         elif-tags-list
                         ; then the else clause. The "test" of the else clause just always returns true.
                         (when else-tags (assoc else-tags :args ["\"true\""]))]
                        ; Remove a hole created if there is no else clause.
                        (filter identity)
                        ; Unnest the elifs
                        (flatten)
                        ; Compile the args into a test function
                        (mapv (fn [{args :args content :content}]
                                {:test    (compile-later if-condition-fn args)
                                 :content content})))]

    ; Returns anonymous fn that will expect runtime context-map. (Separate from compile-time).
    (fn render-if [context-map]
      (let [content-to-use (:content (ffind (fn [{test :test}] (test context-map))
                                            conditions))]
        (render content-to-use context-map)))))

(defn parse-eq-args [args]
  (for [^String arg args]
    (parse-eq-arg arg)))


(defn ifequal-handler [args tag-content render rdr]
  (check-args "ifequal" args)
  (let [{:keys [ifequal else]} (tag-content rdr :ifequal :else :endifequal)
        args (parse-eq-args args)]
    (compare-tag args equal-values? render ifequal else)))

(defn ifunequal-handler [args tag-content render rdr]
  (check-args "ifunequal" args)
  (let [{:keys [ifunequal else]} (tag-content rdr :ifunequal :else :endifunequal)
        args (parse-eq-args args)]
    (compare-tag args (complement equal-values?) render ifunequal else)))

(defn block-handler [args tag-content render rdr]
  (let [content (get-in (tag-content rdr :block :endblock) [:block :content])]
    (fn [context-map] (render content context-map))))

(defn sum-handler [args _ _ _]
  (fn [context-map]
    (let [sum (reduce + (map (fn [val]
                               (if (= \\ (first val))
                                 (if (str/includes? val ".")
                                   (parse-double-value (subs val 1))
                                   (Long/parseLong (subs val 1)))
                                 (reduce get-accessor context-map (parse-accessor val)))) args))]
      ;; a single argument is returned by reduce as is, so it may not be a number
      (if (number? sum) sum (escape-html sum)))))

(defn now-handler [args _ _ _]
  (fn [context-map]
    ((:date @filters) (java.util.Date.) (clojure.string/join " " args))))

(defn comment-handler [args tag-content render rdr]
  (let [content (tag-content rdr :comment :endcomment)]
    (fn [_]
      (render (filter (partial instance? selmer.node.TextNode) content) {}))))

(defn- firstof-args
  "Joins the filters that have spaces around the pipe, as in foo | upper. If there's no filter
  with that name then the pipe is an arg too. It's only an error when it's used, which it isn't
  if there's a value in front of it."
  [args]
  (re-seq #"(?:[^\s\"]|\"[^\"]*\")+" (join-filters (str/join " " args) get-filter)))

(defn- compile-firstof [args]
  (let [; false has to be left out before it's converted to the string "false"
        args (mapv #(compile-later compile-filter-body % true (fn [x] (when-not (false? (unwrap-safe x)) x))) args)]
    (fn [context-map]
      (or (some #(text (not-blank (% context-map))) args)
          ""))))

(defn first-of-handler [args _ _ _]
  (if (some #(or (str/starts-with? % "|") (str/ends-with? % "|")) args)
    ;; a filter can be added after the template is parsed
    (compile-later (comp compile-firstof firstof-args) args)
    (compile-firstof args)))

(defn read-verbatim [rdr]
  (first (read-until-tag rdr "endverbatim")))

(defn verbatim-handler [args _ render rdr]
  (let [content (read-verbatim rdr)]
    (fn [context-map] content)))

(defn compile-args [args]
  (when-not (even? (count args))
    (throw (invalid-args "with" args)))
  (vec (for [[id value] (partition 2 args)]
         [(parse-accessor id) (compile-later compile-filter-body value false)])))

(defn- compile-args-namespaced
  "Like compile-args but namespaces keys under selmer/ to avoid conflicts with user context."
  [args]
  (when-not (even? (count args))
    (throw (ex-info (str "invalid arguments passed to tag: " args)
                    {:args args})))
  (vec (for [[id value] (partition 2 args)]
         [(map #(keyword "selmer" %) (str/split id #"\.")) (compile-later compile-filter-body value false)])))

(defn with-handler [args tag-content render rdr]
  (let [content (get-in (tag-content rdr :with :endwith) [:with :content])
        args    (->> args
                     tokenize-tag-args
                     (compile-args))]
    (fn [context-map]
      (render content
              (reduce
               (fn [context-map [k v]]
                  (assoc-accessor context-map k (v context-map)))
                context-map args)))))

(defn- build-uri-for-script-or-style-tag
  "Accepts `uri` passed in as first argument to {% script %} or {% style %} tag
  and context map. Returns string - new URI built with value of
  `selmer/context` context parameter in mind. `uri` can be a string literal or
  name of context parameter (filters also supported)."
  [uri {context :selmer/context :as context-map}]
  (let [uri     ((compile-filter-body uri) context-map)
        uri-str (str (escape-html context) uri)]
    (if-let [[_ initial-slashes the-rest] (re-matches #"^(/+)(.*)" uri-str)]
      (let [^String rest-part (or the-rest "")]
        (str initial-slashes (.replace rest-part "//" "/")))
      uri-str)))

(defn script-handler
  "Returns function that renders HTML `<SCRIPT/>` tag. Accepts `uri` that would
  be used to build value for 'src' attribute of generated tag and variable
  number of optional arguments. Value for 'src' attribute is built accounting
  value of `selmer/context` context parameter and `uri` can be a string literal
  or name of context parameter (filters also supported). Optional arguments are:
  * `selmer/async` (or deprecated `async`) - when evaluates to logical true
    then 'async' attribute would be added to generated tag.
  * `selmer/defer` (or deprecated `defer`) - when evaluates to logical true
    then 'defer' attribute would be added to generated tag.
  * `selmer/type` - when present its value is used for the 'type' attribute.

  Note: Using non-namespaced keys `:async` and `:defer` in the context map is
  deprecated. Please use `:selmer/async` and `:selmer/defer` instead to avoid
  conflicts with your own context data. The `:type` key is no longer supported
  in the context map; use `:selmer/type` instead."
  [[^String uri & args :as all-args] _ _ _]
  (check-args "script" all-args)
  (let [args
        (->> args
             tokenize-tag-args
             (compile-args-namespaced))]
    (fn [context-map]
      (let [args
                         (reduce
                           (fn [context-map [k v]]
                             (assoc-accessor context-map k (v context-map)))
                           context-map
                           args)
            async-attr   (when (if (contains? args :selmer/async)
                                 (:selmer/async args)
                                 (deprecated-key-lookup args :selmer/async :async))
                           "async ")
            defer-attr   (when (if (contains? args :selmer/defer)
                                 (:selmer/defer args)
                                 (deprecated-key-lookup args :selmer/defer :defer))
                           "defer ")
            type-attr    (escape-html (or (:selmer/type args) "application/javascript"))
            src-attr-val (build-uri-for-script-or-style-tag uri context-map)]
        (str "<script " async-attr defer-attr "src=\"" src-attr-val "\" type=\"" type-attr "\"></script>")))))

(defn style-handler
  "Returns function that renders HTML `<LINK/>` tag. Accepts `uri` that would
  be used to build value for 'href' attribute of generated tag. Value for 'href'
  attribute is built accounting value of `selmer/context` context parameter and
  `uri` can be a string literal or name of context parameter (filters also
  supported)."
  [[^String uri :as args] _ _ _]
  (check-args "style" args)
  (fn [context-map]
    (let [href-attr-val (build-uri-for-script-or-style-tag uri context-map)]
      (str "<link href=\"" href-attr-val "\" rel=\"stylesheet\" type=\"text/css\" />"))))

;; An atom with the position of each cycle tag in the template that's being rendered.
(def ^:dynamic *cycle-positions* nil)

(defn cycle-handler [args _ _ _]
  (check-args "cycle" args)
  (let [fields    (vec args)
        id        (Object.)
        ;; for a tag that's rendered without render-template
        positions (atom {})]
    (fn [_]
      (let [position (get (swap! (or *cycle-positions* positions) update id (fnil inc -1)) id)]
        (fields (mod position (count fields)))))))

(defn safe-handler [args tag-content render rdr]
  (let [content (get-in (tag-content rdr :safe :endsafe) [:safe :content])]
    (fn [context-map]
      (render content (assoc context-map safe-filter true)))))

(defn pretty-print
  ([m]
   (let [sb (StringBuilder.)]
     (pretty-print sb 1 m)
     (str sb)))
  ([^StringBuilder sb indent v]
   (letfn [(spaces [n] (apply str (repeat n " ")))
           (primitive-coll? [coll] (and (< (count coll) 100) (every? (complement coll?) coll)))
           (append-k [^StringBuilder sb indent k]
             (.append sb (str (spaces indent) (pr-str k) " ")))
           (append-v [^StringBuilder sb indent v]
             (if (coll? v)
               (if (primitive-coll? v)
                 (.append sb (pr-str v))
                 (do
                   (.append sb (str "\n" (spaces indent)))
                   (pretty-print sb (inc indent) v)))
               (.append sb (pr-str v))))
           (render-coll [coll open close offset]
             (if (primitive-coll? coll)
               (.append sb (pr-str coll))
               (let [[x & xs] coll
                     new-indent (+ offset indent)]
                 (.append ^StringBuilder sb open)
                 (when x
                   (if (coll? x)
                     (pretty-print sb new-indent x)
                     (.append sb (pr-str x)))
                   (doseq [x xs]
                     (.append sb (str "\n" (spaces indent)))
                     (if (coll? x)
                       (pretty-print sb new-indent x)
                       (.append sb (str (pr-str x))))))
                 (.append sb close))))]
     (cond
       (map? v)
       (let [[[k v] & m] v]
         (.append sb "{")
         (when k
           (append-k sb 0 k)
           (append-v sb indent v))
         (when (seq? m)
           (let [indent indent]
             (.append sb "\n")
             (doseq [x (interpose "\n" m)]
               (if (string? x)
                 (.append sb x)
                 (let [[k v] x]
                   (append-k sb indent k)
                   (append-v sb indent v))))))
         (.append sb "}"))
       (coll? v)
       (render-coll v "[" "]" 1)
       :else
       (append-v sb indent v)))))

(defn basic-edn->html [ctx-map]
  (str "<pre>"
       "Include yogthos/json-html for prettier debugging.\n"
       (escape-html* (pretty-print ctx-map))
       "</pre>"))

(def prettify-edn
  "Resolves to json-html.core/edn->html if available, falls back to more basic rendering otherwise.
  NOTE: It's important for GraalVM native-image that we resolve vars
  at compile time (top-level) rather than at run-time (in a function
  body)."
  (try
    (require 'json-html.core)
    (let [edn->html @(resolve 'json-html.core/edn->html)]
      (fn [ctx-map]
        (str
          "<style>"
          (-> "json.human.css" clojure.java.io/resource slurp)
          "</style>"
          (edn->html ctx-map))))
    (catch java.lang.Exception _
      basic-edn->html)))

(defn debug-handler [_ _ _ _]
  (fn [context-map]
    (prettify-edn context-map)))

;; expr-tags are {% if ... %}, {% ifequal ... %},
;; {% for ... %}, and {% block blockname %}

(defonce expr-tags
         (atom {:if        if-handler
                :ifequal   ifequal-handler
                :ifunequal ifunequal-handler
                :sum       sum-handler
                :for       for-handler
                :block     block-handler
                :cycle     cycle-handler
                :now       now-handler
                :comment   comment-handler
                :firstof   first-of-handler
                :verbatim  verbatim-handler
                :with      with-handler
                :script    script-handler
                :style     style-handler
                :safe      safe-handler
                :debug     debug-handler
                :extends   nil
                :include   nil
                :embed     nil}))

; For each tag, does it have any follow-up tags that are part of the same tag construct? If so it goes here.
(defonce closing-tags
         (atom {:if        [:elif :else :endif]
                :elif      [:elif :else :endif]
                :else      [:endif :endifequal :endifunequal]
                :ifequal   [:else :endifequal]
                :ifunequal [:else :endifunequal]
                :block     [:endblock]
                :for       [:empty :endfor]
                :empty     [:endfor]
                :comment   [:endcomment]
                :safe      [:endsafe]
                :verbatim  [:endverbatim]
                :with      [:endwith]
                :embed     [:endembed]}))

;; Built-in tags that don't have any output of their own, only their content does.
(def silent-tags
  #{:if :elif :else :endif
    :ifequal :endifequal
    :ifunequal :endifunequal
    :for :empty :endfor
    :block :endblock
    :with :endwith
    :safe :endsafe
    :comment :endcomment
    :verbatim :endverbatim})

(defn- if-operands
  "Returns the args of an if tag that are values. Words like any can be a variable
  too, so it depends on where they are. See if-condition-fn."
  [args]
  (let [[arg & more :as args] (if (= "not" (first args)) (rest args) args)]
    (cond
      (and more (#{"any" "all"} arg)) more
      (= 3 (count args))              (take-nth 2 args)
      :else                           args)))

(defn variable-args
  "Returns the args of a tag that it can look up in the context map. The rest are
  names, text and options that only mean something to the tag. The args of for and
  with aren't here, since they also set variables."
  [{:keys [tag-name args]}]
  (case tag-name
    (:if :elif)                (if-operands args)
    (:ifequal :ifunequal :sum) args
    :firstof                   (firstof-args args)
    :style                     (take 1 args)
    :script                    (cons (first args)
                                     (map second (partition 2 (tokenize-tag-args (rest args)))))
    ;; It's not known what a custom tag does with its args, so they could all be
    ;; variables, except for operators. They can also look like foo=bar or @bar.
    (when-not (built-in-tags tag-name)
      (->> args
           (remove #(re-matches #"not|any|all|[^\p{L}\p{N}_]+" %))
           (mapcat arg-values)
           (map #(str/replace % #"^([\w:.-]+=)?@?" ""))))))

;;helpers for custom tag definition
(defn render-tags [context-map tags]
  (into {}
        (for [[tag content] tags]
          [tag
           (update-in content [:content]
                      (fn [^selmer.node.INode node]
                        (clojure.string/join (map #(.render-node ^selmer.node.INode % context-map) node))))])))

(defn tag-handler [handler & tags]
  (fn [args tag-content render rdr]
    (if-let [content (if (> (count tags) 1) (apply (partial tag-content rdr) tags))]
      (fn [context-map]
        (render
          [(->> content (render-tags context-map) (handler args context-map) (TextNode.))]
          context-map))
      (fn [context-map]
        (handler args context-map)))))
