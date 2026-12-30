(ns selmer.validator
  (:require
    [selmer.filter-parser :refer [arg-values split-value]]
    [selmer.tags :refer :all]
    [selmer.filters :refer :all]
    [selmer.util :refer :all]
    [clojure.string :as str]
    [clojure.set :refer [difference]]
    [clojure.java.io :as io]))

(def error-template
  (slurp (io/resource "selmer-error-template.html")))

(def validate? (atom true))

(defn validate-on! [] (reset! validate? true))

(defn validate-off! [] (reset! validate? false))

(defn format-tag [{:keys [tag-name tag-value tag-type args]}]
  (condp = tag-type
    :expr (str *tag-open* *tag-second* " " (if tag-name (str (name tag-name) " ")) (if args (str (str/join " " args) " ")) *tag-second* *tag-close*)
    :filter (str *tag-open* *filter-open* (some-> tag-value name) *filter-close* *tag-close*)
    (str tag-name " " tag-value " " tag-type " " args)))

(defn validation-error
  ([error tag line template]
   (validation-error
     (str error
          (if tag (str " " (format-tag tag)))
          (if line (str " on line " line))
          (if template (str " for template " template)))
     error line [{:tag tag :line line}] template))
  ([long-error short-error line error-tags template]
   (throw
     (ex-info long-error
              {:type           :selmer/validation-error
               :error          short-error
               :error-template error-template
               :line           line
               :template       template
               :validation-errors
                               (for [error error-tags]
                                 (update-in error [:tag] format-tag))}))))

(defn validate-filters [template line {:keys [tag-value] :as tag}]
  (let [tag-filters (map
                      #(-> ^String % (.split ":") first str/trim keyword)
                      (rest (split-value tag-value)))]
    (if-not (empty? (difference (set tag-filters) (set (keys @filters))))
      (validation-error (str "Unrecognized filter " tag-value " found inside the tag") tag line template))))

(defn close-tags []
  (apply concat (vals @closing-tags)))

(defn validate-tag [template line tags {:keys [tag-name args tag-value tag-type] :as tag}]
  (condp = tag-type
    :expr
    (let [last-tag (last tags)
          end-tags (get @closing-tags (:tag-name last-tag))
          closing? (some #{tag-name} (close-tags))]
      (doseq [arg   args
              value (if (built-in-tags tag-name) [arg] (arg-values arg))]
        (validate-filters template line (assoc tag :tag-value value)))
      (cond
        (nil? tag-name)
        (validation-error "No tag name supplied for the tag" tag line template)

        (not (or closing? (contains? @expr-tags tag-name)))
        (validation-error "Unrecognized tag found" tag line template)

        ;; check if we have closing tag
        ;; handle the case where it's an intermediate tag
        ;; throw an exception if it doesn't belong to the last open tag
        closing?
        (let [tags (vec (butlast tags))]
          (if (some #{tag-name} end-tags)
            (if (not-empty (get @closing-tags tag-name))
              (conj tags (assoc tag :line line)) tags)
            (if last-tag
              (validation-error "No closing tag found for the tag" last-tag (:line last-tag) template)
              (validation-error "Found an orphan closing tag" tag line template))))

        (not-empty (get @closing-tags tag-name))
        (conj tags (assoc tag :line line))

        :else tags))
    :filter
    (do (when (empty? tag-value)
          (validation-error "No variable supplied for the tag" tag line template))
        (validate-filters template line tag)
        tags)))

(defn- count-lines [^String s]
  (loop [lines 0
         index (.indexOf s "\n")]
    (if (neg? index)
      lines
      (recur (inc lines) (.indexOf s "\n" (inc index))))))

(defn read-tag
  "Reads a tag or a short comment. If it's a comment or a verbatim tag, then
  everything up to the tag that closes it is read as well. Returns the tag, or nil
  if there's nothing left to validate, and the number of lines that were read."
  [rdr line template]
  (try
    (let [^String tag-str (read-tag-content rdr)
          tag      (when-not (= *short-comment-second* (.charAt tag-str 1))
                     (parse-tag-info tag-str))
          tag-name (:tag-name tag)
          [text closing-tag] (case tag-name
                               :comment  (read-until-tag rdr "endcomment" "comment")
                               :verbatim (read-until-tag rdr "endverbatim")
                               nil)]
      [(when-not (or closing-tag (= :verbatim tag-name)) tag)
       (count-lines (str tag-str text closing-tag))])
    (catch Exception ex
      (validation-error (str "Error parsing the tag: " (.getMessage ex)) nil line template))))

(defn validate-tags [template]
  (with-open [rdr (io/reader template)]
    (loop [tags [], ch (read-char rdr), line 1]
      (cond
        (nil? ch)
        tags

        (or (open-tag? ch rdr) (open-short-comment? ch rdr))
        (let [[tag lines] (read-tag rdr line template)]
          (recur (if tag (validate-tag template line tags tag) tags)
                 (read-char rdr)
                 (+ line (long lines))))

        :else
        (recur tags (read-char rdr) (if (= \newline ch) (inc line) line))))))

(defn validate [template]
  (when @validate?
    (check-template-exists template)
    (if-let [orphan-tags (not-empty (validate-tags template))]
      (validation-error
        (->> orphan-tags
             (map (fn [{:keys [line] :as tag}] (str (format-tag tag) " on line " line)))
             (str/join ", ")
             (str "The template contains orphan tags: "))
        "The template contains orphan tags."
        nil
        (map (fn [{:keys [line] :as tag}] {:tag tag :line line}) orphan-tags)
        template))))
