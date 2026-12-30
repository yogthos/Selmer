(ns selmer.whitespace-test
  (:require [clojure.string :as string]
            [clojure.test :refer :all]
            [selmer.parser :refer :all]
            [selmer.temp-files :refer [render-files with-files]]
            [selmer.util :refer [read-tag-info]])
  (:import java.io.StringReader))

;; Dashes next to the delimiters

(deftest dash-in-tags
  (testing "example from #115"
    (is (= "123456789"
           (render "{% for item in seq -%}\n    {{ item }}\n{%- endfor %}" {:seq (range 1 10)}))))
  (testing "only the side with the dash is trimmed"
    (are [expected template] (= expected (render template {:x true}))
      "a \nb\t\n\nc" "a {% if x %}\nb\t{% endif %}\n\nc"
      "a\nb\t\n\nc"  "a {%- if x %}\nb\t{% endif %}\n\nc"
      "a b\t\n\nc"   "a {% if x -%}\nb\t{% endif %}\n\nc"
      "a \nb\n\nc"   "a {% if x %}\nb\t{%- endif %}\n\nc"
      "a \nb\tc"     "a {% if x %}\nb\t{% endif -%}\n\nc"
      "abc"          "a {%- if x -%}\nb\t{%- endif -%}\n\nc"))
  (testing "else and elif"
    (is (= "abd" (render "a {%- if x -%} b {%- elif y -%} c {%- else -%} e {%- endif -%} d" {:x true})))
    (is (= "acd" (render "a {%- if x -%} b {%- elif y -%} c {%- else -%} e {%- endif -%} d" {:y true})))
    (is (= "aed" (render "a {%- if x -%} b {%- elif y -%} c {%- else -%} e {%- endif -%} d" {}))))
  (testing "without spaces, and over several lines"
    (is (= "abc" (render "a {%-if x-%} b {%-endif-%} c" {:x true})))
    (is (= "ab " (render "a {%- if\n  x\n-%} b {% endif %}" {:x true})))))

(deftest dash-in-variables
  (are [expected template] (= expected (render template {:x 1}))
    "a1\n\nb" "a {{- x }}\n\nb"
    "a 1b"    "a {{ x -}}\n\nb"
    "a1b"     "a {{- x -}}\n\nb"
    "a1b"     "a {{-x-}} b"
    "a1b"     "a {{- x|default:\"-\" -}} b")
  (testing "whitespace in the value is left alone"
    (is (= "a 1 b" (render "a {{- x -}} b" {:x " 1 "}))))
  (testing "trimming stops at the next tag"
    (is (= "111 1" (render "{{x -}} {{x}} {{- x}} {{x}}" {:x 1})))))

(deftest dash-in-comments
  (are [expected template] (= expected (render template {}))
    "a\nb" "a {#- note #}\nb"
    "a b"  "a {# note -#}\nb"
    "ab"   "a {#- note -#}\nb"
    "ac"   "a {%- comment -%} b {{- x -}} {%- endcomment -%} c"))

(deftest dash-that-is-not-a-hint
  (testing "filter arguments and keywords"
    (are [expected template] (= expected (render template {:xs [1 2] :k :a-}))
      "1-2 b"  "{{xs|join:-}} b"
      "1-2b"   "{{xs|join:- -}} b"
      "-- b"   "{{y|default:--}} b"
      "n/a- b" "{{y|default:n/a-}} b"
      " b"     "{% ifequal k :a-%} b{% endifequal %}"))
  (testing "string literals"
    (is (= "{{- b" (render "{{ \"{{-\" }} b" {}))))
  (testing "names that start or end with a dash, with a space next to them"
    (are [expected template] (= expected (render template {:x- "x-" :-x "-x"}))
      "a x- b" "a {{ x- }} b"
      "a -x b" "a {{ -x }} b"
      "a y b"  "a {% if x- %}y{% endif %} b"))
  (testing "lines drawn in comments"
    (is (= "a  b" (render "a {#--- note ---#} b" {})))
    (is (= "a  b" (render "a {#----#} b" {}))))
  (testing "text"
    (is (= "a - { - } -} b" (render "a - { - } -} b" {})))))

(deftest dash-after-an-opening-brace
  (testing "the brace doesn't become a part of the tag"
    (are [expected template] (= expected (render template {:x 1}))
      "{\"a\": 1}" "{\n  {%- if x %}\"a\": {{x}}{% endif -%}\n}"
      "{1}"        "{ {{- x -}} }"
      "{"          "{ {%- if x -%} {% endif %}"
      "{{ x }}"    "{ {#- note #}{ x }}"
      "{% x %}"    "{ {%- comment %} note {% endcomment %}% x %}"
      "{"          "{% verbatim %}{ {%- endverbatim %}"))
  (testing "in a block"
    (is (= "{{1}}"
           (render-files {"base.txt" "{\n{%- block a %}{% endblock -%}\n}"
                          "main.txt" "{% extends \"base.txt\" %}{% block a %}{ {{- x -}} }{% endblock %}"}
                         {:x 1}))))
  (testing "with custom markers"
    (is (= "[1]" (render "[ [%- if x -%] [[ x ]] [%- endif -%] ]"
                         {:x 1}
                         {:tag-open \[ :tag-close \] :filter-open \[ :filter-close \]})))))

(deftest dash-with-custom-markers
  (is (= "a12b"
         (render "a [%- for i in xs -%] \n [{- i -}] \n [%- endfor -%] b"
                 {:xs [1 2]}
                 {:tag-open \[ :tag-close \]})))
  (is (= "a {%- b -%} c"
         (render "a {%- b -%} c" {} {:tag-open \[ :tag-close \]}))))

(deftest dash-and-verbatim
  (is (= " {{- x -}} {%- if y -%} {#- c -#} "
         (render "{% verbatim %} {{- x -}} {%- if y -%} {#- c -#} {% endverbatim %}" {})))
  (is (= "a{{- x -}}b"
         (render "a {%- verbatim -%} {{- x -}} {%- endverbatim -%} b" {})))
  (is (= "a{% nope %}b"
         (render-files {"main.txt" "a {%- verbatim -%} {% nope %} {%- endverbatim -%} b"} {}))))

(deftest dash-across-files
  (testing "include"
    (is (= "a inc b"
           (render-files {"main.txt" "a {% include \"inc.txt\" %} b"
                          "inc.txt"  " {%- if x -%} inc {%- endif -%} "}
                         {:x true}))
        "the dashes in an included file don't reach outside of it")
    (is (= "a inc b"
           (render-files {"main.txt" "a \n {%- include \"inc.txt\" -%} \n b"
                          "inc.txt"  " inc "}
                         {})))
    (is (= "a<1>b"
           (render-files {"main.txt" "a {%- include \"inc.txt\" with y=x -%} b"
                          "inc.txt"  "<{{y}}>"}
                         {:x 1}))))
  (testing "inheritance"
    (let [base {"base.txt" "< {%- block a -%} base {%- endblock -%} | {%- block b %} base {% endblock -%} >"}]
      (is (= "<base| base >"
             (render-files (assoc base "main.txt" "{%- extends \"base.txt\" -%}") {})))
      (is (= "< kid |kid>"
             (render-files (assoc base "main.txt" "{% extends \"base.txt\" %}
                                                   {% block a %} kid {% endblock %}
                                                   {% block b -%} kid {%- endblock %}")
                           {})))
      (is (= "<base+| inc >"
             (render-files (assoc base
                                  "inc.txt" " inc "
                                  "main.txt" "{% extends \"base.txt\" %}
                                              {%- block a -%} {{- block.super -}} + {%- endblock -%}
                                              {%- block b %} {%- include \"inc.txt\" -%} {% endblock -%}")
                           {})))))
  (testing "embed"
    (is (= "a[kid]b"
           (render-files {"main.txt" "a {%- embed \"box.txt\" -%} x {%- block c -%} kid {%- endblock -%} x {%- endembed -%} b"
                          "box.txt"  "[{% block c %}{% endblock %}]"}
                         {})))))

(deftest dash-outside-of-render
  (testing "known-variables and string interpolation"
    (is (= #{:x :y} (known-variables "{%- if x -%} {{- y -}} {%- endif -%}")))
    (is (= "a1b" (let [y 1] (<< "a {{- y -}} b")))))
  (testing "read-tag-info"
    (is (= {:tag-type :expr :tag-name :if :args ["x"]}
           (read-tag-info (StringReader. "%- if x -%}"))))
    (is (= {:tag-type :filter :tag-value "x"}
           (read-tag-info (StringReader. "{- x -}}")))))
  (testing "errors have the line number from the file"
    (is (thrown-with-msg? Exception #"on line 3 "
                          (render-files {"main.txt" "{% if x -%}\n\n{{ y|nope }}\n{%- endif %}"} {})))))

;; Dropping lines that only have tags on them

(defn- render-trimmed [template context-map]
  (render template context-map {:trim-tag-lines true}))

(deftest trim-tag-lines-is-off-by-default
  (is (= "a\n\nb\n\n" (render "a\n{% if x %}\nb\n{% endif %}\n" {:x true}))))

(deftest trim-tag-lines-drops-lines-with-silent-tags
  (testing "if and else"
    (let [template "a\n{% if x %}\nb\n{% else %}\nc\n{% endif %}\nd"]
      (is (= "a\nb\nd" (render-trimmed template {:x true})))
      (is (= "a\nc\nd" (render-trimmed template {:x false})))))
  (testing "for and empty"
    (let [template "{% for i in xs %}\n- {{i}}\n{% empty %}\nnone\n{% endfor %}\nend"]
      (is (= "- 1\n- 2\nend" (render-trimmed template {:xs [1 2]})))
      (is (= "none\nend" (render-trimmed template {:xs []})))))
  (testing "optional lines, from #115"
    (is (= "- Level: 1\n- Shape: round\n"
           (render-trimmed (str "{% if level %}\n- Level: {{ level }}\n{% endif %}\n"
                                "{% if color %}\n- Color: {{ color }}\n{% endif %}\n"
                                "{% if shape %}\n- Shape: {{ shape }}\n{% endif %}\n")
                           {:level 1 :shape "round"}))))
  (testing "the other built-in tags without output"
    (are [expected template] (= expected (render-trimmed template {:x 1}))
      "b\n"     "{% if y %}\na\n{% elif x %}\nb\n{% endif %}\n"
      "b\n"     "{% ifequal x 1 %}\nb\n{% else %}\nc\n{% endifequal %}\n"
      "c\n"     "{% ifunequal x 1 %}\nb\n{% else %}\nc\n{% endifunequal %}\n"
      "1\n"     "{% with z=x %}\n{{z}}\n{% endwith %}\n"
      "1\n"     "{% safe %}\n{{x}}\n{% endsafe %}\n"
      "b\n"     "{% block a %}\nb\n{% endblock %}\n"
      "{{x}}\n" "{% verbatim %}\n{{x}}\n{% endverbatim %}\n"
      "b\n"     "{% comment %}\na\n{% endcomment %}\nb\n"
      "b\n"     "{# a #}\nb\n")))

(deftest trim-tag-lines-whitespace
  (testing "indentation and trailing spaces go with the line"
    (is (= "<ul>\n  <li>1</li>\n  <li>2</li>\n</ul>"
           (render-trimmed "<ul>\n  {% for i in xs %}  \n  <li>{{i}}</li>\n\t{% endfor %}\t\n</ul>"
                           {:xs [1 2]}))))
  (testing "blank lines without tags are kept"
    (is (= "a\n\n\nb\n\n\nc"
           (render-trimmed "a\n\n{% if x %}\n\nb\n\n{% endif %}\n\nc" {:x true}))))
  (testing "windows line endings"
    (is (= "a\r\nb\r\nc"
           (render-trimmed "a\r\n  {% if x %}  \r\nb\r\n{% endif %}\r\nc" {:x true}))))
  (testing "last line without a line ending"
    (is (= "a\nb\n" (render-trimmed "a\n  {% if x %}\nb\n  {% endif %}" {:x true})))
    (is (= "a\nb\n" (render-trimmed "a\n{% if x %}\nb\n{% endif %}  " {:x true})))))

(deftest trim-tag-lines-several-tags
  (is (= "a\n1\n2\nb"
         (render-trimmed "a\n{% if x %}{% for i in xs %}\n{{i}}\n  {% endfor %} {% endif %}\nb"
                         {:x true :xs [1 2]})))
  (is (= "a\nb" (render-trimmed "a\n{% if x %} {# c #} {% endif %}\nb" {:x true})))
  (testing "tags that span lines"
    (is (= "a\nb\nc" (render-trimmed "a\n{% if\n  x\n%}\nb\n{% endif %}\nc" {:x true})))))

(deftest trim-tag-lines-keeps-other-lines
  (testing "lines with text"
    (doseq [template ["a {% if x %}\nb\n{% endif %} c\n"
                      "{% if x %}a\nb{% endif %}\nc"
                      "a {# note #}\nb"]]
      (is (= (render template {:x true}) (render-trimmed template {:x true})))))
  (testing "variables and tags with output"
    (are [expected template] (= expected (render-trimmed template {:x 1}))
      "1\nb"   "{{x}}\nb"
      "\nb"    "{{y}}\nb"
      "2\nb"   "{% sum x x %}\nb"
      "1\nb"   "{% firstof y x %}\nb"
      "7\nb"   "{% cycle 7 8 %}\nb"
      "1\nb"   "{% if x %}{{x}}\n{% endif %}\nb"))
  (testing "custom tags"
    (add-tag! :shout
              (fn [_ _ content] (string/upper-case (get-in content [:shout :content])))
              :endshout)
    (try
      (is (= "\nA\n\nb" (render-trimmed "{% shout %}\na\n{% endshout %}\nb" {})))
      (finally (remove-tag! :shout)))))

(deftest trim-tag-lines-comments
  (testing "the text of a comment doesn't count"
    (are [expected template] (= expected (render-trimmed template {}))
      "a\nb"  "a\n{% comment %} note {% endcomment %}\nb"
      "a\nb"  "a\n{# one\ntwo #}\nb"
      "a\nb"  "a\n{% comment %} x {% comment %}\ny {% endcomment %} z {% endcomment %}\nb"))
  (testing "text before a comment keeps its line ending"
    (is (= "a \nb" (render-trimmed "a {% comment %}\nnote\n{% endcomment %}\nb" {})))))

(deftest trim-tag-lines-verbatim
  (is (= "{% if x %}\n\n{% endif %}\nb"
         (render-trimmed "{% verbatim %}\n{% if x %}\n\n{% endif %}\n{% endverbatim %}\nb" {})))
  (testing "the text of a verbatim tag counts, even if it's blank"
    (are [expected template] (= expected (render-trimmed template {}))
      "{{x}}\nb" "{% verbatim %}{{x}}{% endverbatim %}\nb"
      "  \nb"    "{% verbatim %}  {% endverbatim %}\nb"
      "\nb"      "{% verbatim %}{% endverbatim %}\nb"
      "\nb"      "{% verbatim -%}\n\n{% endverbatim %}\nb"
      "b"        "{% verbatim %}{% endverbatim -%}\nb"
      "b"        "{% verbatim %} {%- endverbatim -%}\n b")))

(deftest trim-tag-lines-with-dashes
  (testing "dashes are applied first, so these tags end up on the line before"
    (let [template "a\n{%- if x %}\nb\n{%- endif %}\nc"]
      (is (= "a\nb\nc" (render-trimmed template {:x true})))
      (is (= "a\nc" (render-trimmed template {:x false})))))
  (is (= "  b\nc" (render-trimmed "  {% if x -%}\n\n  b\n  {% endif %}\nc" {:x true})))
  (is (= "a\nb" (render-trimmed "a\n  {% if x %}\n  {%- if x %}b{% endif %}{% endif %}" {:x true}))))

(deftest trim-tag-lines-across-files
  (testing "include"
    (is (= "<b>1\n2\n</b>\n"
           (render-files {"main.txt" "<b>{% include \"inc.txt\" %}</b>\n"
                          "inc.txt"  "{% for i in xs %}\n{{i}}\n{% endfor %}\n"}
                         {:xs [1 2]}
                         {:trim-tag-lines true}))))
  (testing "inheritance"
    (let [base {"base.txt" "start\n{% block a %}\nbase\n{% endblock %}\nend\n"}]
      (is (= "start\nbase\nend\n"
             (render-files (assoc base "main.txt" "{% extends \"base.txt\" %}\n") {} {:trim-tag-lines true})))
      (is (= "start\nkid\nend\n"
             (render-files (assoc base "main.txt" "{% extends \"base.txt\" %}\n{% block a %}\nkid\n{% endblock %}\n")
                           {}
                           {:trim-tag-lines true})))))
  (testing "embed"
    (is (= "a\nstart\nkid\nend\n\nb\n"
           (render-files {"main.txt" "a\n{% embed \"box.txt\" %}\n{% block c %}\nkid\n{% endblock %}\n{% endembed %}\nb\n"
                          "box.txt"  "start\n{% block c %}\n{% endblock %}\nend\n"}
                         {}
                         {:trim-tag-lines true})))))

(deftest trim-tag-lines-with-cached-templates
  (with-files {"main.txt" "a\n{% if x %}\nb\n{% endif %}\n"}
    (fn [opts]
      (let [opts (assoc opts :cache true)]
        (dotimes [_ 2]
          (is (= "a\n\nb\n\n" (render-file "main.txt" {:x true} opts)))
          (is (= "a\nb\n" (render-file "main.txt" {:x true} (assoc opts :trim-tag-lines true)))))))))

(deftest trim-tag-lines-toggle
  (let [template "a\n{% if x %}\nb\n{% endif %}\n"]
    (try
      (trim-tag-lines-on!)
      (is (= "a\nb\n" (render template {:x true})))
      (is (= "a\n\nb\n\n" (render template {:x true} {:trim-tag-lines false})))
      (finally (trim-tag-lines-off!)))
    (is (= "a\n\nb\n\n" (render template {:x true})))))
