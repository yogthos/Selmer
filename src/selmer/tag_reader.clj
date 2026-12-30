(ns selmer.tag-reader
  " Reads a template one tag at a time. Only the tags matter when templates are
  put together, so everything else is dealt with here. Text is copied, comments
  are left out, and nothing inside of a verbatim tag is treated as a tag.

  Whitespace control is a part of this too. It's done as the characters are being
  read, so only the text in front of a tag has to be held on to. "
  (:require
   [clojure.string :as string]
   [selmer.tags :refer [silent-tags]]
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

(defn- skip-whitespace [^Reader rdr]
  (when-let [ch (peek-rdr rdr)]
    (when (Character/isWhitespace (char ch))
      (.read rdr)
      (recur rdr))))

(defn- skip-comment
  "Skips the rest of a comment tag. Returns the source of the tag that closes it."
  [rdr]
  (let [[_ tag-str] (read-until-tag rdr "endcomment" "comment")]
    (or tag-str
        (throw (ex-info "No closing tag found for :comment" {:args :comment})))))

(defn- ->tag
  "Describes a tag along with the text in front of it, and drops the whitespace
  next to its dashes. Comments don't have a :tag-str, since they're left out."
  [rdr ^StringBuilder text tag-str]
  (let [[left? ^String source right?] (split-dashes tag-str)
        before   (.toString text)
        tag-name (get-tag-name source)
        comment? (= "comment" tag-name)
        right?   (if comment?
                   (last (split-dashes (skip-comment rdr)))
                   right?)]
    (.setLength text 0)
    (when right? (skip-whitespace rdr))
    {:text     (if left? (string/trimr before) before)
     :tag-name tag-name
     :tag-str  (when-not (or comment? (= *short-comment-second* (.charAt source 1)))
                 source)}))

(defn- silent?
  "Checks if the tag doesn't have any output of its own."
  [{:keys [tag-name tag-str]}]
  (or (nil? tag-str)
      (contains? silent-tags (keyword tag-name))))

(defn- read-tag [rdr text]
  (when (read-text rdr text)
    (->tag rdr text (read-tag-content rdr))))

(defn- read-endverbatim [rdr ^StringBuilder text]
  (let [[content tag-str] (read-until-tag rdr "endverbatim")]
    (.append text ^String content)
    (when tag-str
      (->tag rdr text tag-str))))

(defn- last-line ^long [^String text]
  (inc (.lastIndexOf text "\n")))

(defn- blank-line?
  "Checks if there's nothing but whitespace on the last line of the text. If it
  doesn't have a line ending, then it depends on what came before it."
  [text line-start?]
  (let [line (last-line text)]
    (and (or line-start? (pos? line))
         (string/blank? (subs text line)))))

(defn- drop-blank-line [text]
  (subs text 0 (last-line text)))

(defn- read-blanks
  "Appends the whitespace up to the end of the line to the text. Returns the
  character that comes after it, without reading it."
  [^Reader rdr ^StringBuilder text]
  (let [ch (peek-rdr rdr)]
    (if (and ch (not= \newline ch) (Character/isWhitespace (char ch)))
      (do (.append text (char (.read rdr)))
          (recur rdr text))
      ch)))

(defn- read-tag-line
  "Reads the rest of a line that starts with a silent tag. Returns the tags that
  were read, and whether they're the only thing on the line. If they are, then
  they're also the only thing that's left of it."
  [^Reader rdr ^StringBuilder text tag]
  (loop [tags [tag]]
    (let [ch (read-blanks rdr text)]
      (cond
        (or (nil? ch) (= \newline ch))
        (do (.read rdr)
            (.setLength text 0)
            [(map #(update % :text drop-blank-line) tags) true])

        ;; what comes after a verbatim tag is text
        (or (not= *tag-open* ch) (= "verbatim" (:tag-name (peek tags))))
        [tags false]

        :else
        (do (.read rdr)
            (if (tag-start? rdr)
              (let [tag (->tag rdr text (read-tag-content rdr))]
                (if (silent? tag)
                  (recur (conj tags tag))
                  [(conj tags tag) false]))
              (do (.append text (char ch))
                  [tags false])))))))

(defn- append-text
  "Appends the text in front of a tag, or at the end of the template. If it ends
  with an opening brace, as in { {%- if x %}, then that would become a part of the
  next tag. It's put inside of a verbatim tag to keep them apart."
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
  [rdr trim-tag-lines?]
  (let [text        (StringBuilder.)
        ;; tags that have been read, but not returned yet
        tags        (volatile! nil)
        verbatim?   (volatile! false)
        line-start? (volatile! true)]
    (fn next-tag [^StringBuilder buf]
      (if-let [tag (first @tags)]
        (do
          (vswap! tags next)
          (when buf (append-text buf (:text tag) (= "endverbatim" (:tag-name tag))))
          (if (:tag-str tag) tag (recur buf)))
        (if-let [tag (if @verbatim? (read-endverbatim rdr text) (read-tag rdr text))]
          (let [[line only-tags?] (if (and trim-tag-lines?
                                           (silent? tag)
                                           (blank-line? (:text tag) @line-start?))
                                    (read-tag-line rdr text tag)
                                    [[tag] false])]
            (vreset! tags (seq line))
            (vreset! verbatim? (= "verbatim" (:tag-name (last line))))
            (vreset! line-start? only-tags?)
            (recur buf))
          (do
            (when buf (append-text buf (.toString text) @verbatim?))
            (.setLength text 0)
            nil))))))
