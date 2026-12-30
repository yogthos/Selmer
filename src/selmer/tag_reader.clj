(ns selmer.tag-reader
  " Reads a template one tag at a time. Only the tags matter when templates are
  put together, so everything else is dealt with here. Text is copied, comments
  are left out, and nothing inside of a verbatim tag is treated as a tag. "
  (:require
   [selmer.util :refer :all])
  (:import java.io.Reader))

(defn- tag-start?
  "Checks if the character after *tag-open* makes it a tag or a comment."
  [rdr]
  (let [ch (peek-rdr rdr)]
    (or (= *tag-second* ch)
        (= *filter-open* ch)
        (= *short-comment-second* ch))))

(defn- read-text
  "Appends everything up to the next tag to the text. Returns false if there are
  no more tags."
  [^Reader rdr ^StringBuilder text]
  (let [tag-open (int *tag-open*)]
    (loop []
      (let [ch (.read rdr)]
        (cond
          (neg? ch) false
          (and (== tag-open ch) (tag-start? rdr)) true
          :else (do (.append text (char ch))
                    (recur)))))))

(defn- skip-comment
  "Skips the rest of a comment tag."
  [rdr]
  (let [[_ tag-str] (read-until-tag rdr "endcomment" "comment")]
    (when-not tag-str
      (throw (ex-info "No closing tag found for :comment" {:args :comment})))))

(defn- ->tag
  "Describes a tag along with the text in front of it. Comments don't have a
  :tag-str, since they're left out."
  [rdr ^StringBuilder text ^String tag-str]
  (let [before   (.toString text)
        tag-name (get-tag-name tag-str)
        comment? (= "comment" tag-name)]
    (when comment? (skip-comment rdr))
    (.setLength text 0)
    {:text     before
     :tag-name tag-name
     :tag-str  (when-not (or comment? (= *short-comment-second* (.charAt tag-str 1)))
                 tag-str)}))

(defn- read-tag [rdr text]
  (when (read-text rdr text)
    (->tag rdr text (read-tag-content rdr))))

(defn- read-endverbatim [rdr ^StringBuilder text]
  (let [[content tag-str] (read-until-tag rdr "endverbatim")]
    (.append text ^String content)
    (when tag-str
      (->tag rdr text tag-str))))

(defn- append-text
  "Appends the text in front of a tag, or at the end of the template. If it ends
  with an opening brace, then that would become a part of the tag that comes after
  an include. It's put inside of a verbatim tag to keep them apart."
  [^StringBuilder buf ^String text verbatim?]
  (let [end (dec (count text))]
    (if (or verbatim? (neg? end) (not= *tag-open* (.charAt text end)))
      (.append buf text)
      (let [tag #(str *tag-open* *tag-second* % *tag-second* *tag-close*)]
        (.append buf (str (subs text 0 end) (tag "verbatim") *tag-open* (tag "endverbatim")))))))

(defn tag-reader
  "Returns a function that reads up to the end of the next tag. It returns a map
  with the :tag-name, which is nil for variables, and the source as :tag-str, or
  nil if there are no more tags. The text in front of the tag is appended to the
  StringBuilder that's passed to it, unless that's nil."
  [rdr]
  (let [text      (StringBuilder.)
        verbatim? (volatile! false)]
    (fn next-tag [^StringBuilder buf]
      (if-let [tag (if @verbatim? (read-endverbatim rdr text) (read-tag rdr text))]
        (do
          (when buf (append-text buf (:text tag) @verbatim?))
          (vreset! verbatim? (= "verbatim" (:tag-name tag)))
          (if (:tag-str tag) tag (recur buf)))
        (do
          (when buf (append-text buf (.toString text) @verbatim?))
          (.setLength text 0)
          nil)))))
