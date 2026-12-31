(ns selmer.template-parser
  " Where we preprocess the inheritance and mixin components of the templates.
  These are presumed to be static and we only aggregate them on the first
  template render. The compile-time tag parsing routines happen on a flat string
  composed from the result of `extends` inheritance and `include` mixins. "
  (:require
   [clojure.java.io :refer [reader] :as io]
   [selmer.filter-parser :refer [split-value]]
   [selmer.tag-reader :refer [tag-reader]]
   [selmer.util :refer :all]
   [clojure.string :as s :refer [split trim]]
   [selmer.validator :as validator])
  (:import java.io.StringReader))

(declare read-block preprocess-template wrap-in-expression-tag)

(defn get-tag-params [tag-id block-str]
  (let [tag-id         (re-pattern (str "(?s)^.+?" tag-id "\\s*"))
        ^String params (s/replace block-str tag-id "")
        end            (.indexOf params (str *tag-second* *tag-close*))]
    (trim (if (neg? end)
            (first (split params *tag-second-pattern*))
            (subs params 0 end)))))

;; ----------------------------------------------------------------------------
;; Public utilities.
;;
;; These general-purpose helpers are part of the documented `selmer.template-parser`
;; API and are kept available for downstream consumers even though the internal
;; include/extends machinery no longer relies on all of them.
;; ----------------------------------------------------------------------------

(defn parse-defaults [defaults]
  (when defaults
    (->> defaults
         (interpose " ")
         (apply str)
         split-by-args
         (partition 2)
         (map vec)
         (into {}))))

(defn split-include-tag [^String tag-str]
  (seq (.split ^String (get-tag-params "include" (.replace tag-str "\\" "/")) " ")))

(defn string->reader [string]
  (reader (StringReader. string)))

(defn- check-template-name [tag-name template]
  (when (empty? template)
    (validator/validation-error "No template supplied for the tag"
                                {:tag-type :expr :tag-name tag-name} nil nil))
  template)

(defn get-parent [tag-str]
  (->> (s/replace (get-tag-params "extends" tag-str) #"^[\"']|[\"']$" "")
       (check-template-name "extends")))

(defn write-tag? [buf super-tag? existing-block blocks-to-close omit-close-tag?]
  (and buf
       (or super-tag?
           (and
            (not existing-block)
            (> blocks-to-close (if omit-close-tag? 1 0))))))

(defn- parse-including-tag [tag-name tag-str]
  (let [params
        (tokenize-tag-args (join-filters (get-tag-params tag-name tag-str)))

        [source & include-args] params

        include-args
        (if (= "with" (first include-args))
          (rest include-args)
          include-args)]
    {:source   (->> (-> (str source) (s/replace "\"" "") (s/replace "\\" "/"))
                    (check-template-name tag-name))
     :bindings (partition 2 include-args)}))

(defn- wrap-in-with-tag [template bindings]
  (let [include-binding-temp-name
        (fn [id]
          ;; Namespace the temp binding under the `selmer` keyword namespace
          ;; (mirroring `compile-args-namespaced`) so it can't collide with—or
          ;; throw on—a user-supplied `:selmer` context key. Dots are escaped
          ;; so the name resolves to a single namespaced keyword rather than a
          ;; nested accessor path.
          (str "selmer/include-" (clojure.string/replace id "." "..")))

        self-referential-include-binding?
        (fn [id value]
          (= id (-> value split-value first)))

        outer-with-binding-arg
        (fn [[id value]]
          (str (include-binding-temp-name id) 
               "=" value))

        ;; Precedence note: the inner `with` decides whether the binding or the
        ;; caller's context wins for the bound name.
        ;;   - self-referential (e.g. `x=x|upper`): the computed value wins,
        ;;     otherwise the filter would be a no-op whenever the caller has `x`.
        ;;   - everything else (e.g. `x=heading`): the binding is treated as a
        ;;     default, preserving Selmer's historic include-with semantics where
        ;;     a caller-provided value for the bound name wins.
        inner-with-binding-arg
        (fn [[id value]]
          (if (self-referential-include-binding? id value)
            (str id "=" 
                 (include-binding-temp-name id) 
                 "|default:@" 
                 id)
            (str id "=" id 
                 "|default:@" 
                 (include-binding-temp-name id))))

        outer-args
        (->> bindings
             (map outer-with-binding-arg)
             (clojure.string/join \space))
        
        inner-args
        (->> bindings
             (map inner-with-binding-arg)
             (clojure.string/join \space))]
    (str (wrap-in-expression-tag 
          (str "with " outer-args))
         (wrap-in-expression-tag 
          (str "with " inner-args))
         template
         (wrap-in-expression-tag "endwith")
         (wrap-in-expression-tag "endwith"))))

(defn- process-includes [tag-str blocks]
  (let [{:keys [source bindings]} 
        (parse-including-tag "include" tag-str)

        template                  
        (preprocess-template source blocks)]
    (if (seq bindings)
      (wrap-in-with-tag template bindings)
      template)))

(defn- process-embed [next-tag embed-tag-str]
  (let [{:keys [source bindings]} (parse-including-tag "embed" embed-tag-str)
        blocks
        (loop [blocks {}]
          (if-let [{:keys [tag-name tag-str]} (next-tag nil)]
            (case tag-name
              "block"    (recur (read-block next-tag tag-str blocks))
              "endembed" blocks
              (recur blocks))
            (throw (ex-info "No closing tag found for :embed" {:args :embed}))))

        template
        (preprocess-template source blocks)]
    (if (seq bindings)
      (wrap-in-with-tag template bindings)
      template)))

(defn- super-tag? [{:keys [tag-name tag-str]}]
  (and (nil? tag-name)
       (re-matches *block-super-pattern* tag-str)))

(defn rewrite-super [block parent-content]
  (->buf [buf]
    (let [next-tag (tag-reader (StringReader. block) false)]
      (loop []
        (when-let [tag (next-tag buf)]
          (if (super-tag? tag)
            (.append buf ^String parent-content)
            (.append buf ^String (:tag-str tag)))
          (recur))))))

(declare consume-block)

(defn- replace-block
  "Reads a block that's replaced by the one from a child template. Returns the
  content of the child, with the content of this block injected in the place of
  {{block.super}}."
  [next-tag {:keys [content]} blocks]
  (if (re-find *block-super-pattern* content)
    (rewrite-super content (->buf [buf] (consume-block next-tag buf blocks true)))
    (do (consume-block next-tag)
        content)))

(defn consume-block [next-tag & [^StringBuilder buf blocks omit-close-tag?]]
  (loop [blocks-to-close 1]
    (when-let [{:keys [tag-name tag-str] :as tag} (when (pos? blocks-to-close) (next-tag buf))]
      (let [block?         (= "block" tag-name)
            endblock?      (= "endblock" tag-name)
            block-name     (when block? (get-tag-params "block" tag-str))
            existing-block (when block-name (get blocks block-name))]

        (when buf
          (cond
            (= "include" tag-name)
            (.append buf (process-includes tag-str blocks))

            (= "embed" tag-name)
            (.append buf (process-embed next-tag tag-str))

            ;;whitespace control has already been applied to the content
            existing-block
            (consume-block
             (tag-reader (StringReader. (replace-block next-tag existing-block blocks)) false)
             buf
             (dissoc blocks block-name))

            ;;check if we wish to write the closing tag for the block. If we're
            ;;injecting block.super, then we want to omit it
            (write-tag? buf (super-tag? tag) existing-block blocks-to-close (and omit-close-tag? endblock?))
            (.append buf ^String tag-str)))

        (recur
         (long
          (cond
            existing-block blocks-to-close
            block?         (inc blocks-to-close)
            endblock?      (dec blocks-to-close)
            :else          blocks-to-close)))))))

(defn read-block [next-tag block-tag blocks]
  (let [block-name (get-tag-params "block" block-tag)]
    (assoc blocks block-name
           {:content
            (if-let [existing-block (get blocks block-name)]
              (replace-block next-tag existing-block blocks)

              ;;this is the first occurance of the block and we simply add it to the
              ;;map of blocks we've already seen
              (->buf [buf]
                (.append buf ^String block-tag)
                (consume-block next-tag buf blocks)))})))

(defn process-block [next-tag ^StringBuilder buf block-tag blocks]
  (if-let [existing-block (get blocks (get-tag-params "block" block-tag))]
    (.append buf ^String (replace-block next-tag existing-block blocks))
    (do
      (.append buf ^String block-tag)
      (consume-block next-tag buf blocks))))

(defn wrap-in-expression-tag [string]
  (str *tag-open* *tag-second* string *tag-second* *tag-close*))

(defn wrap-in-variable-tag [string]
  (str *tag-open* *filter-open* string *filter-close* *tag-close*))

(defn trim-regex [string & regexes]
  (reduce #(clojure.string/replace %1 %2 "") string regexes))

(defn trim-variable-tag [string]
  (trim-regex string *filter-open-pattern* *filter-close-pattern*))

(defn trim-expression-tag [string]
  (trim-regex string *tag-open-pattern* *tag-close-pattern*))

(defn- unparse-defaults [defaults]
  (when defaults
    (trim
     (reduce-kv
      (fn [s k v]
        (str s k "=\"" v "\" "))
      ""
      defaults))))

(defn to-expression-string [tag-name args defaults]
  (let [tag-name' (name tag-name)
        args'     (clojure.string/join \space args)
        defaults' (when (= tag-name' "include")             ;; forwards any defined defaults down to the children to be evaluated in context
                    (unparse-defaults defaults))
        joined    (str tag-name'
                       (when (seq args)
                         (str \space args'))
                       (when defaults'
                         (str \space "with" \space defaults')))]
    (wrap-in-expression-tag joined)))

(defn add-default [identifier default]
  (str identifier "|default:" \" default \"))

(defn try-add-default [identifier defaults]
  (if-let [default (get defaults identifier)]
    (add-default identifier default)
    identifier))

(defn add-defaults-to-variable-tag [tag-str defaults]
  (let [tag-name (trim-variable-tag tag-str)]
    (wrap-in-variable-tag (try-add-default tag-name defaults))))

(defn add-defaults-to-expression-tag [tag-str defaults]
  (let [tag-str'            (->> (trim-expression-tag tag-str)
                                 ;; NOTE: we add a character here since read-tag-info
                                 ;; consumes the first character before parsing.
                                 (str *tag-second*))
        {:keys [tag-name args]} (read-tag-info (string->reader tag-str'))
        identifier+defaults (map #(try-add-default % defaults) args)]
    (to-expression-string tag-name identifier+defaults defaults)))

(defn get-template-path [template]
  (resource-path template))

(defn read-template [template blocks]
  (let [path (if (instance? (Class/forName "[C") template)
               template
               (let [path (resource-path template)]
                 (when-not path
                   (validator/validation-error
                    (str "resource-path for " template " returned nil, typically means the file doesn't exist in your classpath.")
                    nil nil nil))
                 (validator/validate path)
                 (check-template-exists (get-template-path template))
                 path))
        buf (StringBuilder.)
        [parent blocks]
        (with-open [rdr (reader path)]
          (let [next-tag (tag-reader rdr *trim-tag-lines*)]
            (loop [blocks (or blocks {})
                   parent nil]
              ;;if the template extends another it's not the root, and the only
              ;;content that's used is in the blocks
              (if-let [{:keys [tag-name tag-str]} (next-tag (when-not parent buf))]
                (case tag-name
                  "include"
                  (do (.append buf (process-includes tag-str blocks))
                      (recur blocks parent))

                  "embed"
                  (do (.append buf (process-embed next-tag tag-str))
                      (recur blocks parent))

                  "extends"
                  (recur blocks (get-parent tag-str))

                  ;;if we have a parent then we simply want to add the
                  ;;block to the block map if it hasn't been added already
                  ;;if the template has blocks, but no parent it's the root
                  ;;we either replace the block with an existing one from a child
                  ;;template or read the block from this template
                  "block"
                  (if parent
                    (recur (read-block next-tag tag-str blocks) parent)
                    (do (process-block next-tag buf tag-str blocks)
                        (recur blocks parent)))

                  ;;if we are in the root template we'll accumulate the content
                  ;;into a buffer, this will be the resulting template string
                  (do
                    (when-not parent (.append buf ^String tag-str))
                    (recur blocks parent)))
                [parent blocks]))))]
    (if parent
      (recur parent blocks)
      (.toString buf))))

(defn preprocess-template [template & [blocks]]
  (read-template template blocks))
