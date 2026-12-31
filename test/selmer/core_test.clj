(ns selmer.core-test
  (:require [clojure.test :refer :all]
            [cheshire.core :refer :all]
            [selmer.benchmark]
            [selmer.tags :refer :all]
            [selmer.filters :refer :all :exclude [add-filter!]]
            [selmer.parser :refer :all]
            [selmer.temp-files :refer [render-files with-files]]
            [selmer.template-parser :refer :all]
            [selmer.util :refer :all]
            [clojure.java.io :as io]
            [clojure.string :as string]
            [clojure.string :as str]
            [clojure.walk :as walk])
  (:import java.util.Locale
           java.io.File
           (java.io StringReader ByteArrayInputStream)))

(def path (str "test/templates" File/separator))

(defn fix-line-sep [s] (clojure.string/replace s "\n" (System/lineSeparator)))

(defn- java-map [& kvs]
  (let [m (java.util.LinkedHashMap.)]
    (doseq [[k v] (partition 2 kvs)]
      (.put m k v))
    m))

(deftest dev-error-handling
  (is (= "No filter defined with the name 'woot'"
         (try (render "{{blah|safe|woot}}" {:blah "woot"})
              (catch Exception ex (.getMessage ex)))))
  (is (= "Expected closing delimiter: {{blah|safe|woot"
         (try (render "{{blah|safe|woot" {:blah "woot"})
              (catch java.io.EOFException ex (.getMessage ex))))))

(deftest errors-in-each-render-test
  (letfn [(render-twice [s context-map]
            (let [template (parse parse-input (StringReader. s))]
              (vec (repeatedly 2 #(try (render-template template context-map)
                                       (catch Exception e [:error (.getMessage e)]))))))]
    (testing "a filter that doesn't exist"
      (are [s] (= (repeat 2 [:error "No filter defined with the name 'nope'"])
                  (render-twice s {:x "<b>" :y true :xs [1 2]}))
        "{{x|nope}}"
        "{{x|upper|nope}}"
        "{{\"foo\"|nope}}"
        "{% safe %}{{x|nope}}{% endsafe %}"
        "{% if x|nope %}a{% endif %}"
        "{% if any x|nope y %}a{% endif %}"
        "{% if all x|nope y %}a{% endif %}"
        "{% if x|nope = 5 %}a{% endif %}"
        "{% if x|nope > 5 %}a{% endif %}"
        "{% ifequal x|nope y %}a{% endifequal %}"
        "{% ifunequal x|nope y %}a{% endifunequal %}"
        "{% firstof x|nope y %}"
        "{% with z=x|nope %}{{z}}{% endwith %}"
        "{% script x async=y|nope %}"
        "{% for z in xs|nope %}{{z}}{% endfor %}"))
    (testing "an operator that doesn't exist"
      (are [s] (= (repeat 2 [:error "Unrecognized operator in 'if' statement: !="])
                  (render-twice s {:x 4}))
        "{% if x != 5 %}a{% else %}b{% endif %}"
        "{% if not x != 5 %}a{% else %}b{% endif %}"
        "{% if y %}a{% elif x != 5 %}b{% else %}c{% endif %}"))
    (testing "args that aren't a condition"
      (are [args s] (= (repeat 2 [:error (str "invalid arguments passed to 'if' tag: " args)])
                       (render-twice s {:x 1 :y 2}))
        []                              "{% if %}a{% endif %}"
        ["not"]                         "{% if not %}a{% endif %}"
        ["x" "y"]                       "{% if x y %}a{% endif %}"
        ["not" "x" "y"]                 "{% if not x y %}a{% endif %}"
        ["x" "=" "1" "and" "y" "=" "2"] "{% if x = 1 and y = 2 %}a{% endif %}"
        ["x" "or" "y" "or" "z"]         "{% if z %}a{% elif x or y or z %}b{% endif %}"))
    (testing "a filter without a value"
      (are [s] (every? vector? (render-twice s {:x 4}))
        "{% if | %}a{% endif %}"
        "{% if all x | %}a{% endif %}"
        "{% if any y | x %}a{% endif %}"
        "{% ifequal x | %}a{% endifequal %}"
        "{% firstof y | x %}"
        "{% with y=| %}{{y}}{% endwith %}"
        "{% script x async=| %}"))
    (testing "it's not an error when it isn't used"
      (are [expected s] (= [expected expected] (render-twice s {:x 4}))
        "a" "{% if x %}a{% elif x != 5 %}b{% endif %}"
        "a" "{% if x %}a{% else %}{{x|nope}}{% endif %}"
        "a" "{% if any x y|nope %}a{% endif %}"
        "4" "{% firstof x | y|nope %}"
        "4" "{% firstof x y|nope %}"))
    (testing "a filter that's added after the first render"
      (let [template (parse parse-input (StringReader. "{{x|added-later}}"))]
        (is (thrown-with-msg? Exception #"No filter defined with the name 'added-later'"
                              (render-template template {:x "a"})))
        (try
          (add-filter! :added-later #(str % "!"))
          (is (= "a!" (render-template template {:x "a"})))
          (finally
            (remove-filter! :added-later)))))
    (testing "the data of the error"
      (is (= {:filter-name "nope"}
             (try (render "{{x|nope}}" {:x 1})
                  (catch Exception e (ex-data e))))))))

(deftest for-tag-without-items
  (are [args s] (= (str "invalid arguments passed to 'for' tag: " args)
                   (try (render s {:xs [1]})
                        (catch Exception e (.getMessage e))))
    []              "{% for %}a{% endfor %}"
    ["x"]           "{% for x %}a{% endfor %}"
    ["x" "in"]      "{% for x in %}a{% endfor %}"
    ["x" "xs"]      "{% for x xs %}a{% endfor %}"
    ["x" "of" "xs"] "{% for x of xs %}a{% endfor %}"))

(deftest variable-tag-without-a-variable
  (are [s] (thrown-with-msg? Exception #"No variable supplied for the tag \{\{\}\}" (render s {}))
    "{{}}"
    "{{ }}"
    "<b style={{}}>"
    "{% if x %}{{\n}}{% endif %}")
  (testing "in a file"
    (is (thrown-with-msg? Exception #"No variable supplied for the tag \{\{\}\} on line 2 for template"
                          (render-files {"main.txt" "a\n{{}}"} {})))))

(deftest tags-without-args
  (are [tag s] (= (str "invalid arguments passed to '" tag "' tag: []")
                  (try (render s {})
                       (catch Exception e (.getMessage e))))
    "script"    "{% script %}"
    "style"     "{% style %}"
    "cycle"     "{% cycle %}"
    "ifequal"   "{% ifequal %}a{% endifequal %}"
    "ifunequal" "{% ifunequal %}a{% endifunequal %}")
  (are [s] (thrown-with-msg? Exception #"No template supplied for the tag \{% (include|embed|extends) %\}"
                             (render s {}))
    "{% include %}"
    "{% include \"\" %}"
    "{% embed %}{% endembed %}"
    "{% extends %}"
    "{% extends \"\" %}"))

(deftest extends-without-quotes
  (are [tag] (= "<1>" (render-files {"main.txt" (str tag "{% block a %}1{% endblock %}")
                                     "base.txt" "<{% block a %}{% endblock %}>"}
                                    {}))
    "{% extends \"base.txt\" %}"
    "{% extends 'base.txt' %}"
    "{% extends base.txt %}"))

(deftest custom-handler-test
  (let [handler (tag-handler
                  (fn [args context-map content]
                    (get-in content [:foo :content]))
                  :foo :endfoo)]
    (is
      (= "some bar content"
         (render-template (parse parse-input (java.io.StringReader. "{% foo %}some {{bar}} content{% endfoo %}")
                                 {:custom-tags {:foo handler}}) {:bar "bar"}))))

  (let [handler (tag-handler
                  (fn [args context-map] (clojure.string/join "," args))
                  :bar)]
    (is (= "arg1,arg2"
           (render-template (parse parse-input (java.io.StringReader. "{% bar arg1 arg2 %}")
                                   {:custom-tags {:bar handler}}) {}))))

  (add-tag! :bar (fn [args context-map] (clojure.string/join "," args)))
  (render-template (parse parse-input (java.io.StringReader. "{% bar arg1 arg2 %}")) {}))

(deftest remove-tag
  (add-tag! :temp (fn [args _] (str "TEMP_" (clojure.string/join "_" (map (comp clojure.string/upper-case str) args)))))
  (is (= "TEMP_ARG1_ARG2" (render "{% temp arg1 arg2 %}" {})))
  (remove-tag! :temp)
  (is (thrown? Exception (render "{% temp arg1 arg2 %}" {}))))

(deftest custom-tag-args
  (let [args (fn [template & [opts]]
               (let [args    (atom nil)
                     handler (tag-handler (fn [tag-args _] (reset! args tag-args) "") :args)]
                 (render template {} (merge {:custom-tags {:args handler}} opts))
                 @args))]
    (testing "variables are passed as they are"
      (are [expected template] (= expected (args template))
        nil                          "{% args %}"
        ["x" "\"a b\"" "@y"]         "{% args x \"a b\" @y %}"
        ["{{x}}" "y"]                "{% args {{x}} y %}"
        ["{{ x }}" "y"]              "{% args {{ x }} y %}"
        ["{{ x | upper }}"]          "{% args {{ x | upper }} %}"
        ["{{ x|default:\"a  b\" }}"] "{% args {{ x|default:\"a  b\" }} %}"
        ["a{{ x }}b{{ y }}" "c"]     "{% args a{{ x }}b{{ y }} c %}"
        ["{{\n x\n}}"]               "{% args {{\n x\n}} %}"))
    (testing "braces that aren't a variable"
      (are [expected template] (= expected (args template))
        ["\"{{\"" "x" "\"}}\""] "{% args \"{{\" x \"}}\" %}"
        ["{{" "x"]             "{% args {{ x %}"))
    (testing "other delimiters"
      (is (= ["[{ x }]" "{{" "x" "}}"]
             (args "[% args [{ x }] {{ x }} %]" {:tag-open \[ :tag-close \]})))))
  (testing "args of the tags inside of a block"
    (is (= "{{ x }}"
           (render "{% outer %}a{% inner {{ x }} %}b{% endouter %}" {}
                   {:custom-tags {:outer (tag-handler (fn [_ _ content] (-> content :inner :args first))
                                                      :outer :inner :endouter)}}))))
  (testing "args of built-in tags are still separated by whitespace"
    (is (= "1" (render "{% firstof {{ x }} {{ y }} %}" {:y 1})))
    (is (thrown-with-msg? Exception #"Unrecognized operator in 'if' statement: x"
                          (render "{% if {{ x }} %}a{% endif %}" {:x 1})))))

(deftest custom-tag-args-validation
  (let [opts   {:custom-tags {:resolve (tag-handler (fn [args context-map]
                                                      (string/join "," (map #(resolve-arg % context-map) args)))
                                                    :resolve)}}
        render #(render-files {"main.txt" %} {:x "a|b"} opts)]
    (testing "filters in the variables"
      (is (= "A|B,a|b,A|B" (render "{% resolve {{x|upper}} {{ x }} {{ x|upper }} %}")))
      (is (thrown-with-msg? Exception #"Unrecognized filter x\|nope found inside the tag \{% resolve \{\{ x\|nope \}\} %\} on line 2"
                            (render "\n{% resolve {{ x|nope }} %}"))))
    (testing "pipes inside of quotes aren't filters"
      (are [expected template] (= expected (render template))
        "c|d" "{% resolve \"c|d\" %}"
        "c|d" "{{y|default:\"c|d\"}}"
        "yes" "{% if x = \"a|b\" %}yes{% endif %}"
        "yes" "{% ifequal x \"a|b\" %}yes{% endifequal %}")
      (is (thrown-with-msg? Exception #"Unrecognized filter"
                            (render "{{y|default:\"c|d\"|nope}}"))))))

(deftest tag-can-have-filter-args
  ;; #285: this threw a malformed tag arguments exception:
  (is (= "foo" (render "{% if \"{{var}}\" %}foo{% endif %}" {}))))

(deftest custom-filter-test
  (is (= "BAR"
         (render-template (parse parse-input (java.io.StringReader. "{{bar|embiginate}}")
                                 {:custom-filters
                                  {:embiginate (fn [^String s] (.toUpperCase s))}}) {:bar "bar"}))))

(deftest boolean-filter-test
  (is (= "0"
         (render-template (parse parse-input (java.io.StringReader. "{{bar|bit}}")
                                 {:custom-filters
                                  {:bit (fn [^Boolean b] (if (true? b) 1 0))}}) {:bar false}))))

(deftest passthrough
  (let [s "a b c d"]
    (is (= s (render s {}))))
  (let [s "{{blah}} a b c d"]
    (is (= " a b c d" (render s {}))))
  (let [s "{{blah}} a b c d"]
    (is (= "blah a b c d" (render s {:blah "blah"}))))
  ;; Invalid tags are now ignored ;)
  (let [s "{a b c} \nd"]
    (is (= s (render s {})))))

(defmacro with-pattern-bindings [& body]
  `(binding
    [*tag-second-pattern* (pattern *tag-second*)
     *filter-open-pattern* (pattern "\\" *tag-open* "\\" *filter-open* "\\s*")
     *filter-close-pattern* (pattern "\\s*\\" *filter-close* "\\" *tag-close*)
     *filter-pattern* (pattern "\\" *tag-open* "\\" *filter-open* "\\s*[\\s\\S]*\\s*\\" *filter-close* "\\" *tag-close*)
     *tag-pattern* (pattern "\\" *tag-open* "\\" *tag-second* "\\s*[\\s\\S]*\\s*\\" *tag-second* "\\" *tag-close*)
     *tag-open-pattern* (pattern "\\" *tag-open* "\\" *tag-second* "\\s*")
     *tag-close-pattern* (pattern "\\s*\\" *tag-second* "\\" *tag-close*)
     *include-pattern* (pattern "\\" *tag-open* "\\" *tag-second* "\\s*include[\\s\\S]*")
     *extends-pattern* (pattern "\\" *tag-open* "\\" *tag-second* "\\s*extends[\\s\\S]*")
     *block-pattern* (pattern "\\" *tag-open* "\\" *tag-second* "\\s*block[\\s\\S]*")
     *block-super-pattern* (pattern "\\" *tag-open* "\\" *filter-open* "\\s*block.super\\s*\\" *filter-close* "\\" *tag-close*)
     *endblock-pattern* (pattern "\\" *tag-open* "\\" *tag-second* "\\s*endblock[\\s\\S]*")
     *embed-pattern* (pattern "\\" *tag-open* "\\" *tag-second* "\\s*embed[\\s\\S]*")
     *endembed-pattern* (pattern "\\" *tag-open* "\\" *tag-second* "\\s*endembed[\\s\\S]*")]
    ~@body))


(deftest inheritance
  (with-pattern-bindings
    (is
      (= (fix-line-sep "<html>\n<body>{% block header %}\nB header\n\n<h1>child-a header</h1>\n<<\noriginal header\n>>\n\n{% endblock %}\n\n<div>{% block content %}\nSome content\n{% endblock %}</div>\n\n{% block footer %}\n<p>footer</p>\n{% endblock %}</body>\n</html>")
         (preprocess-template "templates/inheritance/child-b.html")))
    (is
      (= "{%with selmer/include-name=\"Jane Doe\" selmer/include-greeting=\"Hello!\"%}{%with name=name|default:@selmer/include-name greeting=greeting|default:@selmer/include-greeting%}{%ifequal greeting name%} {{greeting}} {{name}} {%endifequal%}{%endwith%}{%endwith%}"
         (preprocess-template "templates/inheritance/parent.html")))
    (is
      (= (fix-line-sep "<html>\n    <head></head>\n    <body>\n        {% block hello %}\n\n            Hello \n         World\n{% endblock %}\n    </body>\n</html>")
         (preprocess-template "templates/inheritance/super-b.html")))
    (is
      (= (fix-line-sep "<html>\n    <head></head>\n    <body>\n        {% block hello %}\n\n\n            Hello \n         World\nCruel World\n{% endblock %}\n    </body>\n</html>")
         (preprocess-template "templates/inheritance/super-c.html")))
    (is
      (= (fix-line-sep "start a\n{% block a %}{% endblock %}\nstop a\n\n{% block content %}{% endblock %}\n\nHello, {{name}}!\n")
         (preprocess-template "templates/inheritance/inherit-a.html")))
    (is
      (= (fix-line-sep "start a\n{% block a %}\nstart b\n{% block b %}{% endblock %}\nstop b\n{% endblock %}\nstop a\n\n{% block content %}content{% endblock %}\n\nHello, {{name}}!\n")
         (preprocess-template "templates/inheritance/inherit-b.html")))
    (is
      (= (fix-line-sep "start a\n{% block a %}\nstart b\n{% block b %}\nstart c\nstop c\n{% endblock %}\nstop b\n{% endblock %}\nstop a\n\n{% block content %}content{% endblock %}\n\nHello, {{name}}!\n")
         (preprocess-template "templates/inheritance/inherit-c.html")))
    (is
      (= (fix-line-sep "<head>{% block my-script %}<script src=\"my/C/script\" />{% endblock %}</head>\n\n<body>my-body</body>\n")
         (preprocess-template "templates/inheritance/child-c.html")))
    (is
      (= (fix-line-sep "<head>{% block my-script %}<script src=\"my/D/script\" />{% endblock %}</head>\n\n<body>my-body</body>\n")
         (preprocess-template "templates/inheritance/child-d.html")))
    (is
      (= (fix-line-sep "<head><script src=\"my/C/script\" /></head>\n\n<body>my-body</body>\n")
         (render-file "templates/inheritance/child-c.html" {})))
    (is
      (= (fix-line-sep "<head><script src=\"my/D/script\" /></head>\n\n<body>my-body</body>\n")
         (render-file "templates/inheritance/child-d.html" {})))
    (is
      (= (fix-line-sep "<div>{% block content %}\nhello\n{% endblock %}</div>\n")
         (preprocess-template "templates/inheritance/include-in-block.html" {})))
    (is
      (= (fix-line-sep "<div>\nhello\n</div>\n")
         (render-file "templates/inheritance/include-in-block.html" {})))
    (is
      (= (fix-line-sep "Base template.\n\n\t\n<p></p>\n\n\n")
         (render-file "templates/child.html" {})))
    (is (= "base tempate hello"
           (render-file "templates/inheritance/include-snippet.html" {})))
    (is
      (= (fix-line-sep "Base template.\n\n\t\n<p>blah</p>\n\n\n")
         (render-file "templates/child.html" {:content "blah"})))
    (is
      (= "hello"
         (render "{% if any foo bar baz %}hello{% endif %}" {:bar "foo"})))
    (is
      (= "hello"
         (render "{% if not any foo bar baz %}hello{% endif %}" {})))
    (is
      (= "hello"
         (render "{% if all foo bar %}hello{% endif %}" {:foo "foo" :bar "bar"})))
    (is
      (= ""
         (render "{% if all foo bar %}hello{% endif %}" {:foo "foo"})))
    (is
      (= "hello"
         (render "{% if not all foo bar baz %}hello{% endif %}" {:foo "foo"})))
    (is
      (= ""
         (render "{% if not all foo bar %}hello{% endif %}" {:foo "foo" :bar "bar"})))
    (is
      (= "/page?name=foo - abc" (render-file "templates/include.html" {})))
    (is
      (= "/page?name=foo - xyz" (render-file "templates/include.html" {:gridid "xyz"})))))

(deftest block-super
  (are [expected parent child]
      (= expected (render-files {"base.txt" parent
                                 "main.txt" (str "{% extends \"base.txt\" %}" child)}
                                {:name "Bob"}))
    "Hello Bob!"
    "{% block a %}Hello {{name}}{% if x %}x{% endif %}{% endblock %}"
    "{% block a %}{{block.super}}!{% endblock %}"

    "$('a').b(\"\\d\")!"
    "{% block a %}$('a').b(\"\\d\"){% endblock %}"
    "{% block a %}{{block.super}}!{% endblock %}"

    "[A(B!)]"
    "[{% block a %}A({% block b %}B{% endblock %}){% endblock %}]"
    "{% block b %}{{block.super}}!{% endblock %}"

    "[A(B)!]"
    "[{% block a %}A({% block b %}B{% endblock %}){% endblock %}]"
    "{% block a %}{{block.super}}!{% endblock %}"

    "{{block.super}} is A"
    "{% block a %}A{% endblock %}"
    "{% block a %}{% verbatim %}{{block.super}}{% endverbatim %} is {{block.super}}{% endblock %}")
  (testing "with a template in between"
    (is (= "[<Bob>ab]"
           (render-files {"base.txt" "[{% block a %}<{{name}}>{% endblock %}]"
                          "mid.txt"  "{% extends \"base.txt\" %}{% block a %}{{block.super}}a{% endblock %}"
                          "main.txt" "{% extends \"mid.txt\" %}{% block a %}{{block.super}}b{% endblock %}"}
                         {:name "Bob"}))))
  (testing "in an included template"
    (is (= "[<ab>c]"
           (render-files {"base.txt" "[{% block a %}a{% endblock %}]"
                          "mid.txt"  "{% extends \"base.txt\" %}{% block a %}{{block.super}}b{% endblock %}"
                          "inc.txt"  "<{{block.super}}>"
                          "main.txt" "{% extends \"mid.txt\" %}{% block a %}{% include \"inc.txt\" %}c{% endblock %}"}
                         {})))))

(deftest include-in-path-name
  (is
    (= "main template foo body" (render-file "templates/my-include.html" {:foo "foo"}))))

(deftest include-with-form
  (testing "bindings made using `include` special form `with` should use default values if none are provided."
    (is
      (= "foo baz default-value another-default-value" (render-file "templates/inheritance/include/another-parent.html" {})))
    (is
      (= "foo baz some-value another-default-value" (render-file "templates/inheritance/include/another-parent.html" {:my-variable "some-value"})))
    (is
      (= "foo baz some-value some-other-value" (render-file "templates/inheritance/include/another-parent.html" {:my-variable "some-value"
                                                                                                                 :my-other-variable "some-other-value"})))))

(deftest include-with-form-supports-dynamic-content
  (is
    (= "baz"
       (str/trim
        (render-file "templates/inheritance/include/dynamic-parent.html"
                     {:baz "baz"}))))
  (is
   (= "FOO bar baz"
      (str/trim
       (render-file "templates/inheritance/include/dynamic-parent.html"
                    {:foo "foo" :bar "BAR" :baz "baz"}))))
  (testing "include `with` temp bindings don't collide with a user `:selmer` context key"
    (is
      (= "FOO bar baz"
         (str/trim
          (render-file "templates/inheritance/include/dynamic-parent.html"
                       {:foo "foo" :bar "BAR" :baz "baz" :selmer "user-data"}))))))

(deftest include-with-non-self-referential-precedence
  ;; For a binding whose value references a *different* name (e.g. x=heading),
  ;; Selmer's historic include-with semantics apply: the binding acts as a
  ;; default, so a caller-provided value for the bound name wins.
  (testing "binding supplies the value when the caller has no such key"
    (is
      (= "[H]"
         (str/trim
          (render-file "templates/inheritance/include/precedence-parent.html"
                       {:heading "H"})))))
  (testing "caller-provided value wins over a non-self-referential binding"
    (is
      (= "[callerX]"
         (str/trim
          (render-file "templates/inheritance/include/precedence-parent.html"
                       {:x "callerX" :heading "H"}))))))

(deftest include-with-similar-names
  (are [expected args context-map]
      (= expected (render-files {"main.txt" (str "{% include \"part.txt\" with " args " %}")
                                 "part.txt" "{{a.b}} {{a_b}} {{a..b}}"}
                                context-map))
    "1 2 3" "a.b=1 a_b=2 a..b=3"            {}
    "3 2 1" "a..b=1 a_b=2 a.b=3"            {}
    "x y z" "a.b=x a_b=y a..b=z"            {:x "x" :y "y" :z "z"}
    "X y "  "a.b=a.b|upper a_b=a.b"         {:a {:b "x"} :a_b "y"}
    "c 2 3" "a.b=1 a_b=2 a..b=3"            {:a {:b "c"}}))

(deftest nested-includes
  (testing "bindings made using built-in tag `with` should propagate down nested includes"
    (is
      (= "foo bar baz some-value some-other-value" (render-file "templates/inheritance/include/grandparent.html" {}))))
  (testing "bindings made using `include` special default `with` should propagate down nested includes"
    (is
      (= "foo bar baz default-value other-default-value" (render-file "templates/inheritance/include/another-grandparent.html" {})))
    (is
      (= "foo bar baz some-value other-default-value" (render-file "templates/inheritance/include/another-grandparent.html" {:my-variable "some-value"})))
    (is
      (= "foo bar baz some-value some-other-value" (render-file "templates/inheritance/include/another-grandparent.html" {:my-variable "some-value"
                                                                                                                          :my-other-variable "some-other-value"})))))

(deftest include-with-a-closing-marker-in-a-value
  (is (= "<{}>"
         (render-files {"main.txt" "{% include \"inc.txt\" with x=\"{}\" %}"
                        "inc.txt"  "<{{x}}>"}
                       {}))))

(deftest include-with-special-characters-in-a-value
  (are [expected value]
       (= [expected expected]
          (for [tag ["{% include \"inc.txt\" with x=VALUE y=\"z\" %}"
                     "{% embed \"inc.txt\" with x=VALUE y=\"z\" %}{% endembed %}"]]
            (render-files {"main.txt" (string/replace tag "VALUE" value)
                           "inc.txt"  "<{{x|safe}}>{{y}}"}
                          {:n 5})))
    "<50%>z"        "\"50%\""
    "<50% off>z"    "\"50% off\""
    "<%>z"          "\"%\""
    "<5%>z"         "n|add:\"%\""
    "<\\d+>z"       "\"\\d+\""
    "<C:\\a\\b%>z"  "\"C:\\a\\b%\"")
  (testing "backslashes in the path"
    (is (= "12" (render "{% include \"templates\\my-include-child.html\" %}" {:foo 1 :bar 2})))))

(deftest block-names-with-a-percent-sign
  (is (= "<a><child>"
         (render-files {"base.txt" "<{% block %1 %}a{% endblock %}><{% block %2 %}b{% endblock %}>"
                        "main.txt" "{% extends \"base.txt\" %}{% block %2 %}child{% endblock %}"}
                       {}))))

(deftest include-that-ends-with-an-opening-brace
  (is (= "{1}"
         (render-files {"main.txt" "{% include \"inc.txt\" %}{{x}}}"
                        "inc.txt"  "{"}
                       {:x 1}))))

(deftest child-template-with-tags-outside-of-blocks
  (are [tag] (= "<child>"
                (render-files {"base.txt" "<{% block a %}{% endblock %}>"
                               "main.txt" (str "{% extends \"base.txt\" %}" tag "{% block a %}child{% endblock %}")}
                              {:x 1}))
    "{{x}}"
    "{% if x %}text{% endif %}"
    "{% comment %}text{% endcomment %}"
    "{% verbatim %}{% block a %}{% endverbatim %}"))

(deftest custom-tags-that-start-with-the-name-of-a-built-in-tag
  (are [tag] (= "a<b>" (render (str "a{% " (name tag) " \"b\" %}")
                               {}
                               {:custom-tags {tag (tag-handler (fn [[arg] _] (str "<" (read-string arg) ">")) tag)}}))
    :include-css
    :extends-css
    :embed-css
    :block-css))

(deftest render-file-accepts-resource-URL
  (is
   (= "main template foo body" (render-file (io/resource "templates/my-include.html") {:foo "foo"}))))

(deftest render-file-accepts-custom-resource-path-without-protocol
  (is
    (= "barfoo"
       (render-file "my-include-child.html"
                    {:foo "bar" :bar "foo"}
                    {:custom-resource-path (-> (io/resource "templates/")
                                               io/as-file
                                               .getAbsoluteFile
                                               .toURI
                                               .toURL)}))))

(deftest render-file-accepts-url-stream-handler
  (is
   (=
    "main template zip body"
    (render-file "templates/my-include.html"
                 {:zip "zip"}
                 {:custom-resource-path "https://example.com/"
                  :url-stream-handler
                  (proxy [java.net.URLStreamHandler] []
                    (openConnection [url]
                      (proxy [java.net.URLConnection] [url]
                        (getInputStream []
                          (case (str url)
                            "https://example.com/templates/my-include.html"
                            (ByteArrayInputStream.
                             (.getBytes "main template {% include \"templates/my-include-child.html\" %} body"))
                            "https://example.com/templates/my-include-child.html"
                            (ByteArrayInputStream. (.getBytes "{{ zip }}")))))))}))))

(deftest custom-tags
  (is
    (= "<<1>><<2>><<3>>"
       (render "[% for ele in foo %]<<[{ele}]>>[%endfor%]"
               {:foo [1 2 3]}
               {:tag-open  \[
                :tag-close \]})))
  (is
    (= (fix-line-sep "Base template.\n\n\t\n<p></p>\n\n\n")
       (render-file "templates/child-custom.html"
                    {}
                    {:tag-open             \[
                     :tag-close            \]
                     :filter-open          \(
                     :filter-close         \)
                     :tag-second           \#
                     :short-comment-second \%})))
  (testing "tags and filters that are passed to render-file for the first time"
    (is (= "<a>"
           (render-files {"main.txt" "{% new-tag x|new-filter %}"}
                         {:x "a"}
                         {:custom-tags    {:new-tag (tag-handler (fn [[arg] context-map]
                                                                   (str "<" (render (str "{{" arg "}}") context-map) ">"))
                                                                 :new-tag)}
                          :custom-filters {:new-filter identity}})))))

(deftest no-tag
  (is (= "{" (render-file "templates/no_tag.html" {}))))

(deftest tags-validation
  (is
    (= "5" (render-file "templates/tags-test.html" {:business {:employees (range 5)}}))))

(deftest validation-skips-comments-and-verbatim
  (are [expected template] (= expected (render-files {"main.txt" template} {}))
    "ab"             "a{# {% if x %} {{ y|nope }} \" #}b"
    "ab"             "a{% comment %} {% if x %} {{ y|nope }} \" {% comment %}{% endcomment %} {% endcomment %}b"
    "{{ it's \"x }}" "{% verbatim %}{{ it's \"x }}{% endverbatim %}")
  (is (thrown-with-msg? Exception #"orphan tags: \{% comment %\} on line 2"
                        (render-files {"main.txt" "a\n{% comment %}b"} {}))))

(deftest validation-messages
  (let [error (fn [template]
                (try (render-files {"main.txt" template} {})
                     (catch clojure.lang.ExceptionInfo ex
                       [(first (string/split (.getMessage ex) #" for template "))
                        (map (juxt :tag :line) (:validation-errors (ex-data ex)))])))]
    (is (= ["The template contains orphan tags: {% if x = 1 %} on line 1, {% for y in z %} on line 2"
            [["{% if x = 1 %}" 1] ["{% for y in z %}" 2]]]
           (error "{% if x = 1 %}\n{% for y in z %}")))
    (is (= ["No closing tag found for the tag {% if x = 1 %} on line 1"
            [["{% if x = 1 %}" 1]]]
           (error "{% if x = 1 %}\n{% endfor %}")))
    (is (= ["Found an orphan closing tag {% endif %} on line 2"
            [["{% endif %}" 2]]]
           (error "a\n{% endif %}")))
    (is (= ["No tag name supplied for the tag {% %} on line 2"
            [["{% %}" 2]]]
           (error "a\n{% %}")))))

(deftest validation-line-numbers
  (are [lines] (thrown-with-msg? Exception #"Unrecognized filter x\|nope .* on line 5 "
                                 (render-files {"main.txt" (str lines "{{x|nope}}")} {}))
    "a\nb\nc\nd\n"
    "{% if\nx\n%}\n{% endif %}\n"
    "{# a\nb\nc\n#}\n"
    "{% comment %}\n\n\n{% endcomment %}\n"
    "{% verbatim %}\n{{\n\n{% endverbatim %}\n")
  (testing "tags that aren't closed"
    (is (thrown-with-msg? Exception #"Expected closing delimiter: \{\{ x on line 2 "
                          (render-files {"main.txt" "a\n{{ x"} {})))
    (is (thrown-with-msg? Exception #"comment tag was not closed on line 2 "
                          (render-files {"main.txt" "a\n{# x"} {})))))

(deftest test-now
  (let [date-format "dd MM yyyy"
        formatted-date (.format (java.text.SimpleDateFormat. date-format) (java.util.Date.))]
    (is (= (str "\"" formatted-date "\"") (render (str "{% now \"" date-format "\"%}") {})))))

(deftest test-comment
  (is
    (= "foo bar  blah"
       (render "foo bar {% comment %} baz test {{x}} {% endcomment %} blah" {})))
  (is
    (= "foo bar  blah"
       (render "foo bar {% comment %} baz{% if x %}nonono{%endif%} test {{x}} {% endcomment %} blah" {})))
  (is
    (= "foo if blah"
       (render "foo {% if x %}if{# nonono #}{%endif%} blah" {:x true})))
  (is
    (= "foo bar  blah"
       (render "foo bar {# baz test {{x}} #} blah" {})))
  (testing "tags in a comment aren't processed"
    (are [template] (= "ab" (render template {}))
      "a{# {% include \"nope.html\" %} #}b"
      "a{# {% block x %} #}b"
      "a{% comment %}{% include \"nope.html\" %}{% endcomment %}b"
      "a{% comment %}{% extends \"nope.html\" %}{% block x %}{% endcomment %}b"
      "a{% comment %}x{% comment %}y{% endcomment %}z{% endcomment %}b"))
  (testing "comments that aren't closed"
    (is (thrown-with-msg? Exception #"short-form comment tag was not closed"
                          (render "a{# b" {})))
    (is (thrown-with-msg? Exception #"No closing tag found for :comment"
                          (render "a{% comment %}b" {})))))


(deftest test-firstof
  (is (= "x" (render "{% firstof var1 var2 var3 %}" {:var2 "x" :var3 "not me"})))
  (testing "values that are false"
    (is (= "x" (render "{% firstof var1 var2 var3 %}" {:var1 false :var2 "" :var3 "x"})))
    (is (= "false" (render "{% firstof var1 \"false\" %}" {:var1 false})))
    (is (= "" (render "{% firstof var1 var2 %}" {:var1 false}))))
  (testing "escaping"
    (is (= "&lt;b&gt;" (render "{% firstof var1 %}" {:var1 "<b>"})))
    (is (= "<b>"
           (render "{% firstof var1|safe %}" {:var1 "<b>"})
           (render "{% safe %}{% firstof var1 %}{% endsafe %}" {:var1 "<b>"})
           (render "{% firstof var1 \"<b>\" %}" {})))))


(deftest test-verbatim
  (is (= "{{if dying}}Still alive.{{/if}}"
         (render "{% verbatim %}{{if dying}}Still alive.{{/if}}{% endverbatim %}" {})))
  (is (= (fix-line-sep "\n<p class=\"name\">{%=file.name%}</p>\n\n")
         (render-file "templates/verbatim.html" {})))
  (testing "nothing inside of it is treated as a tag"
    (are [text] (= (str text "b") (render (str "{% verbatim %}" text "{% endverbatim %}b") {}))
      "{% include \"nope.html\" %}"
      "{% block x %}"
      "{# {{ {%"
      "{% comment %}"))
  (testing "custom markers"
    (is (= "[{x}] b"
           (render "[% verbatim %][{x}][% endverbatim %] b" {} {:tag-open \[ :tag-close \]})))))

(deftest test-with
  (is
    (= "5 employees"
       (render "{% with total=business.employees|count %}{{ total }} employee{{ business.employees|pluralize }}{% endwith %}"
               {:business {:employees (range 5)}})))
  (is
    (= "total:5 employees"
       (render "{% with label=label total = business.employees|count %}{{label}}{{ total }} employee{{ business.employees|pluralize }}{% endwith %}"
               {:label "total:" :business {:employees (range 5)}})))
  (is
    (= "foocorp"
       (render "{% with name=business.name %}{{name}}{% endwith %}"
               {:business {:name "foocorp"}})))
  (is
    (= "1+1=2"
       (render "{% with math=\"1+1=2\" %}{{ math }}{% endwith %}" {})))
  (is
   (= "1+1=2"
      (render "{% with math.math=\"1+1=2\" %}{{ math.math }}{% endwith %}" {}))))

(deftest with-args-test
  (testing "names are the same as in a variable"
    (is (= "1" (render "{% with foo.0=1 %}{{foo.0}}{% endwith %}" {})))
    (is (= "16" (render "{% with foo.0=1 %}{{foo.0}}{{foo.1}}{% endwith %}" {:foo [5 6]})))
    (is (= "12" (render "{% with foo..bar=1 foo..bar/baz=2 %}{{foo..bar}}{{foo..bar/baz}}{% endwith %}" {}))))
  (testing "a name with only a dot isn't an error"
    (are [expected s] (= expected
                         (render s {:foo 1 :xs [1 2]})
                         (render s (sorted-map :foo 1 :xs [1 2])))
      "1"  "{% with .=5 %}{{foo}}{% endwith %}"
      "2"  "{% with .=5 foo=2 %}{{foo}}{% endwith %}"
      "11" "{% for . in xs %}{{foo}}{% endfor %}"))
  (testing "no args"
    (is (= "foo" (render "{% with %}foo{% endwith %}" {})))))

(deftest test-for
  (is
    (= " s  a "
       (render "{%for x in foo.0%} {{x.id}} {%endfor%}" {:foo [[{:id "s"} {:id "a"}]]})))
  (is
    (= "<ul><li>Sorry, no athletes in this list.</li><ul>"
       (render (str "<ul>"
                    "{% for athlete in athlete_list %}"
                    "<li>{{ athlete.name }}</li>"
                    "{% empty %}"
                    "<li>Sorry, no athletes in this list.</li>"
                    "{% endfor %}"
                    "<ul>")
               {})))
  (is
    (= "1345"
       (render "{% for x in foo.bar|sort %}{{x}}{% endfor %}" {:foo {:bar [1 4 3 5]}})))
  (is
    (= "5431"
       (render "{% for x in foo.bar|sort|sort-reversed %}{{x}}{% endfor %}" {:foo {:bar [1 4 3 5]}})))
  (is
    (= "1,2,a;3,4,;"
       (render "{% for a, b, c in items %}{{a}},{{b}},{{c}};{% endfor %}" {:items [[1 2 "a" "b"] [3 4]]})))
  (is
    (= "1,2,a;3,4,;"
       (render "{% for a,b, c in items %}{{a}},{{b}},{{c}};{% endfor %}" {:items [[1 2 "a" "b"] [3 4]]})))
  (is
    (= "[1 2 &quot;a&quot; &quot;b&quot;],,;[3 4],,;"
       (render "{% for a in items %}{{a}},{{b}},{{c}};{% endfor %}" {:items [[1 2 "a" "b"] [3 4]]})))
  (is
    (= "a,bc,d"
       (render "{% for x,y in items %}{{x}},{{y}}{% endfor %}" {:items [["a" "b"] ["c" "d"]]})))
  (is (= "" (render "{% for i in items %}{{i}}{% endfor %}" {})))
  (is (= "" (render "{% for i in items %}{{i}}{% endfor %}" {:i "foo"})))
  (is (= "" (render "{% for i in items %}{{i}}{% endfor %}" {:items []})))
  (is (= ""     (render "{% for i in 0|range %}i={{i}};{% endfor %}" {})))
  (is (= "i=0;" (render "{% for i in 1|range %}i={{i}};{% endfor %}" {})))
  (is (= "i=1;" (render "{% for i in 2|range:1 %}i={{i}};{% endfor %}" {})))
  (is (= "i=1;" (render "{% for i in 3|range:1:2 %}i={{i}};{% endfor %}" {})))
  (is (= "i=2;" (render "{% for i in 3|range|drop:2 %}i={{i}};{% endfor %}" {})))
  (is (= ""     (render "{% for i in n|range %}i={{i}};{% endfor %}" {:n 0})))
  (is (= "i=0;" (render "{% for i in n|range %}i={{i}};{% endfor %}" {:n 1})))
  (is (= "i=1;" (render "{% for i in n|range:1 %}i={{i}};{% endfor %}" {:n 2})))
  (is (= "i=1;" (render "{% for i in n|range:1:2 %}i={{i}};{% endfor %}" {:n 3})))
  (is (= "i=2;" (render "{% for i in n|range|drop:2 %}i={{i}};{% endfor %}" {:n 3})))
  (is
    (= "1234567890"
       (render-template
         (parse parse-input (java.io.StringReader.
                              "{% for item in list %}{% for i in item.items %}{{i}}{% endfor %}{% endfor %}"))
         {:list [{:items [1 2 3]} {:items [4 5 6]} {:items [7 8 9 0]}]})))
  (is (= "bob"
         (render-template
           (parse parse-input (java.io.StringReader.
                                "{% for item in list.items %}{{item.name}}{% endfor %}"))
           {:list {:items [{:name "bob"}]}})))
  (is (= (render "{% for ele in foo %}<<{{ele}}>>{%endfor%}"
                 {:foo [1 2 3]})
         "<<1>><<2>><<3>>"))
  (is (= (render "{% for ele in foo %}{{ele}}-{{forloop.counter}}-{{forloop.counter0}}-{{forloop.revcounter}}-{{forloop.revcounter0}};{%endfor%}"
                 {:foo [1 2 3]})
         "1-1-0-2-3;2-2-1-1-2;3-3-2-0-1;"))
  (is (= (render "{% for ele in foo %}{{ele.bar}} {% endfor %}"
                 {"foo" [{:bar "bar"}
                         {:bar "bar"}]})
         "bar bar "))
  (is (= (render "{% for i in some..namespace/keyword %}{{i}} {% endfor %}"
                 {:some.namespace/keyword [1 2 3 4]})
         "1 2 3 4 "))
  ;; now that forloop.parentloop has nine keys, it is no longer an array
  ;; hash map so we can't rely on the ordering of the keys, so we need to
  ;; explicitly render each field in a known order:
  (is (= (render "{% for i in x %}{% for j in i %}{{forloop.parentloop.length}}-{{forloop.parentloop.counter0}}-{{forloop.parentloop.counter}}-{{forloop.parentloop.revcounter}}-{{forloop.parentloop.revcounter0}}-{{forloop.parentloop.first}}-{{forloop.parentloop.last}}-{{forloop.parentloop.parentloop}}-{{forloop.parentloop.previous}}:{% endfor %}{% endfor %}" {:x [[:a :b]]})
         "1-0-1-0-1-true-true--:1-0-1-0-1-true-true--:")))

(deftest for-filter-test
  (is
    (=
      "barbazfoo"
      (render
        "{% for m in thing|sort-by:@sort-key %}{{m.name}}{% endfor %}"
        {:sort-key :name :thing [{:name "bar"} {:name "foo"} {:name "baz"}]}))))

(deftest sort-by-names
  (let [rows  (fn [f] (mapv (fn [[id n]] (assoc (f n) :id id)) [["a" 2] ["b" 3] ["c" 1]]))
        order (fn [k xs]
                [(render (str "{% for x in xs|sort-by:" k " %}{{x.id}}{% endfor %}") {:xs xs})
                 (render (str "{% for x in xs|sort-by-reversed:" k " %}{{x.id}}{% endfor %}") {:xs xs})
                 (render "{% for x in xs|sort-by:@k %}{{x.id}}{% endfor %}" {:xs xs :k k})])]
    (are [k f] (= ["cab" "bac" "cab"] (order k (rows f)))
      "n"        (fn [n] {:n n})
      "n"        (fn [n] {"n" n})
      "p.q/n"    (fn [n] {:p.q/n n})
      "p..q/n"   (fn [n] {:p.q/n n})
      "p..q/n"   (fn [n] {"p.q/n" n})
      "m.n"      (fn [n] {:m {:n n}})
      "m.n"      (fn [n] {"m" {"n" n}})
      "m.n"      (fn [n] {:m (java-map "n" n)})
      "m.n"      (fn [n] {:m.n n :m {:n 0}})
      "m.p..q/n" (fn [n] {:m {:p.q/n n}})
      "xs.1"     (fn [n] {:xs (list 0 n)})
      "2024"     (fn [n] {"2024" n}))
    (testing "a key from the context map"
      (are [k f] (= "cab" (render "{% for x in xs|sort-by:@k %}{{x.id}}{% endfor %}" {:xs (rows f) :k k}))
        :n     (fn [n] {:n n})
        :n     (fn [n] {"n" n})
        'n     (fn [n] {:n n})
        :p.q/n (fn [n] {:p.q/n n})
        2024   (fn [n] {2024 n})))
    (testing "the order is kept if there's nothing to sort by"
      (are [k] (= "abc" (render "{% for x in xs|sort-by:@k %}{{x.id}}{% endfor %}" {:xs (rows (fn [n] {:n n})) :k k}))
        "zz"
        "n.zz"
        "z.z"
        "."
        7
        nil)))
  (testing "a list of lists"
    (are [expected s] (= expected (render s {:xs [["a" 2] '("b" 3) ["c" 1]]}))
      "cab" "{% for x in xs|sort-by:1 %}{{x.0}}{% endfor %}"
      "bac" "{% for x in xs|sort-by-reversed:1 %}{{x.0}}{% endfor %}"
      "bac" "{% for x in xs|sort-by-reversed:0|sort-by-reversed:1 %}{{x.0}}{% endfor %}"))
  (testing "a map"
    (is (= "c1 a2 b3 " (render "{% for k,v in m|sort-by:1 %}{{k|name}}{{v}} {% endfor %}" {:m {:a 2 :b 3 :c 1}}))))
  (testing "items with the same value keep their order"
    (is (= "bdac" (render "{% for x in xs|sort-by:n %}{{x.id}}{% endfor %}"
                          {:xs [{:id "a" :n 2} {:id "b" :n 1} {:id "c" :n 2} {:id "d" :n 1}]}))))
  (testing "missing values are first"
    (is (= "bca" (render "{% for x in xs|sort-by:n %}{{x.id}}{% endfor %}"
                         {:xs [{:id "a" :n 2} {:id "b"} {:id "c" :n 1}]}))))
  (testing "it's still a list"
    (is (= "({:n 1} {:n 2})" (render "{{xs|sort-by:n|safe}}" {:xs [{:n 2} {:n 1}]})))
    (is (= "()" (render "{{xs|sort-by:n}}" {:xs []})))))

(deftest for-args-test
  (add-filter! :split-on (fn [s separator]
                           (clojure.string/split s (if (= "," separator) #"," #"\|"))))
  (testing "delimiters in doublequotes"
    (are [expected template] (= expected (render template {:x "a,b|c"}))
      "[a][,][b]" "{% for y in \"a,b\" %}[{{y}}]{% endfor %}"
      "[a][|][b]" "{% for y in \"a|b\" %}[{{y}}]{% endfor %}"
      "[a][b|c]"  "{% for y in x|split-on:\",\" %}[{{y}}]{% endfor %}"
      "[a,b][c]"  "{% for y in x|split-on:\"|\" %}[{{y}}]{% endfor %}"
      "[c]"       "{% for y in x|split-on:\"|\"|drop:1 %}[{{y}}]{% endfor %}"))
  (remove-filter! :split-on)
  (testing "each filter gets the result of the one in front of it"
    (are [template] (= "[2]" (render template {:xs [1 2 3], :foo {:xs [1 2 3]}, :foo.bar/xs [1 2 3]}))
      "{% for x in xs|take:2|drop:1 %}[{{x}}]{% endfor %}"
      "{% for x in foo.xs|take:2|drop:1 %}[{{x}}]{% endfor %}"
      "{% for x in foo..bar/xs|take:2|drop:1 %}[{{x}}]{% endfor %}"))
  (testing "names are separated by commas"
    (are [template] (= "12;34;" (render template {:xs [[1 2] [3 4]]}))
      "{% for a,b in xs %}{{a}}{{b}};{% endfor %}"
      "{% for a, b in xs %}{{a}}{{b}};{% endfor %}"
      "{% for a ,b in xs %}{{a}}{{b}};{% endfor %}"
      "{% for a , b in xs %}{{a}}{{b}};{% endfor %}"))
  (testing "a name without a value isn't looked up outside of the loop"
    (is (= "12;3;;" (render "{% for a,b in xs %}{{a}}{{b}};{% endfor %}" {:xs [[1 2] [3] nil] :a "a" :b "b"}))))
  (testing "items that are marked as safe"
    (are [template] (= "[1][2]" (render template {:xs [1 2]}))
      "{% for x in xs|safe %}[{{x}}]{% endfor %}"
      "{% with ys=xs|safe %}{% for x in ys %}[{{x}}]{% endfor %}{% endwith %}"))
  (testing "errors have the filters that are in the template"
    (is (thrown-with-msg? Exception #"'foo\.x\|default:5\|take:2' and filter 'take:2'"
                          (render "{% for x in foo.x|default:5|take:2 %}{{x}}{% endfor %}" {:foo {:x 1}}))))
  (testing "a list that only looks like something that is marked as safe"
    (are [expected xs]
         (= expected
            (render "{% for x in xs %}[{{x}}]{% endfor %}" {:xs xs})
            (render "{% for x in ys|default:@xs %}[{{x}}]{% endfor %}" {:xs xs :ys false}))
      "[:safe][:draft]" [:safe :draft]
      "[:safe][draft]"  [:safe "draft"]
      "[:safe][[1 2]]"  [:safe [1 2]])))

(deftest filters-with-spaces-around-the-pipe
  (testing "for"
    (are [items] (= "123" (render (str "{% for x in " items " %}{{x}}{% endfor %}") {:xs [3 1 2]}))
      "xs | sort"
      "xs| sort"
      "xs |sort"
      "xs  |\n  sort"
      "xs | sort | take:3"
      "ys | default:@xs | sort"))
  (testing "with"
    (is (= "AB ab" (render "{% with a=x | upper b=x | lower %}{{a}} {{b}}{% endwith %}" {:x "Ab"}))))
  (testing "include and embed"
    (are [tag] (= "AB ab" (render-files {"main.txt" tag "part.txt" "{{a}} {{b}}"} {:x "Ab"}))
      "{% include \"part.txt\" with a=x | upper b=x | lower %}"
      "{% embed \"part.txt\" with a=x | upper b=x | lower %}{% endembed %}"))
  (testing "script and style"
    (are [expected template] (string/includes? (render template {:url "/a" :xs [1]}) expected)
      "src=\"/A\""        "{% script url | upper %}"
      "href=\"/A\""       "{% style url | upper %}"
      "async src=\"/A\""  "{% script url | upper async=xs | not-empty %}"))
  (testing "if"
    (are [expected condition] (= expected (render (str "{% if " condition " %}yes{% else %}no{% endif %}")
                                                  {:x "Ab" :xs [1] :none []}))
      "no"  "any xs | empty?"
      "no"  "any y xs | empty?"
      "yes" "any y none | empty?"
      "yes" "not any xs | empty?"
      "yes" "all y | default:x"
      "yes" "none | empty?"
      "yes" "not xs | empty?"
      "yes" "x | upper = \"AB\""
      "yes" "\"AB\" = x | upper"
      "yes" "xs | count < x | length")
    (is (= "c" (render "{% if y %}a{% elif any xs | empty? %}b{% else %}c{% endif %}" {:xs [1]}))))
  (testing "ifequal and ifunequal"
    (are [template] (= "yes" (render template {:x "Ab"}))
      "{% ifequal x | upper \"AB\" %}yes{% endifequal %}"
      "{% ifunequal x | upper x %}yes{% endifunequal %}"))
  (testing "firstof"
    (are [expected template] (= expected (render template {:x "Ab"}))
      "AB" "{% firstof x | upper %}"
      "AB" "{% firstof y | lower x | upper %}"
      "ab" "{% firstof \"AB\" | lower x %}"
      "AB" "{% firstof x | upper y|nope %}")
    (testing "it's only a filter if there's one with that name"
      (is (= "Ab" (render "{% firstof x | nope|upper %}" {:x "Ab"})))
      (is (thrown? Exception (render "{% firstof y | nope|upper %}" {:x "Ab"})))
      (is (= #{:x} (known-variables "{% firstof x | upper %}"))))
    (testing "a filter that's added after the template is parsed"
      (let [template (parse parse-input (StringReader. "{% firstof x | added-later %}"))]
        (add-filter! :added-later #(str % "!"))
        (try
          (is (= "a!" (render-template template {:x "a"})))
          (finally
            (remove-filter! :added-later))))))
  (testing "text in doublequotes stays the same"
    (are [expected template] (= expected (render template {}))
      "a | b"   "{% with a=x | default:\"a | b\" %}{{a}}{% endwith %}"
      "a | b c" "{% with a=\"a | b\" b=\"c\" %}{{a}} {{b}}{% endwith %}"))
  (testing "a filter that doesn't exist"
    (are [template] (thrown-with-msg? Exception #"nope" (render template {:xs [1] :x 1}))
      "{% for x in xs | nope %}{{x}}{% endfor %}"
      "{% with a=x | nope %}{{a}}{% endwith %}"
      "{% if any x | nope %}a{% endif %}"))
  (testing "it's still an error if there's nothing on one side of the pipe"
    (are [template] (thrown? Exception (render template {:x 1}))
      "{% with a=x | %}{{a}}{% endwith %}"
      "{% firstof y | %}"
      "{% firstof | upper %}"
      "{% firstof y || upper %}"
      "{% if x | %}a{% endif %}"
      "{% if | upper %}a{% endif %}"
      "{% if x || upper %}a{% endif %}"
      "{% ifequal x | %}a{% endifequal %}"))
  (testing "the variables of a template"
    (is (= #{:xs :ys :x :z}
           (known-variables "{% for i in xs | default:@ys %}{{i}}{% endfor %}{% with a=x | default:@z %}{{a}}{% endwith %}")))
    (is (= #{:xs :x :y}
           (known-variables "{% if any xs | empty? %}{% firstof x | default:@y %}{% endif %}"))))
  (testing "a pipe is text in cycle and now"
    (is (= "a|b" (render "{% for x in xs %}{% cycle a | b %}{% endfor %}" {:xs [1 2 3]})))
    (is (re-matches #"\d{4} \| \d{4}" (render "{% now yyyy | yyyy %}" {}))))
  (testing "a custom tag gets its args the way they are written"
    (add-tag! :show-args (fn [args _] (string/join "," args)))
    (is (= "a,|,b" (render "{% show-args a | b %}" {})))
    (remove-tag! :show-args)))

(deftest for-missing-list-test
  (testing "the default is used, with or without an empty tag"
    (are [expected items context-map]
         (= expected
            (render (str "{% for x in " items " %}{{x}}{% endfor %}") context-map)
            (render (str "{% for x in " items " %}{{x}}{% empty %}none{% endfor %}") context-map))
      "12" "xs|default:@ys"             {:ys [1 2]}
      "12" "xs|default-if-empty:@ys"    {:ys [1 2]}
      "12" "xs|default-if-empty:@ys"    {:xs [] :ys [1 2]}
      "12" "a.b|default:@c.d"           {:a {} "c" {"d" [1 2]}}
      "ab" "xs|default:\"ab\""          {}
      "3"  "xs|default:@ys"             {:xs [3] :ys [1 2]}
      "12" "xs|default:@ys|default:@zs" {:zs [1 2]}))
  (testing "filters in front of the default need a list, the ones after it get the default"
    (are [expected items context-map]
         (= expected
            (render (str "{% for x in " items " %}{{x}}{% endfor %}") context-map)
            (render (str "{% for x in " items " %}{{x}}{% empty %}none{% endfor %}") context-map))
      "21" "xs|sort|default:@ys"        {:ys [2 1]}
      "12" "xs|default:@ys|sort"        {:ys [2 1]}
      "13" "xs|sort|default:@ys"        {:xs [3 1] :ys [2 1]}
      "2"  "xs|sort|default:@ys|drop:1" {:ys [1 2]}))
  (testing "nothing to loop over"
    (are [items context-map]
         (= ["" "none"]
            [(render (str "{% for x in " items " %}{{x}}{% endfor %}") context-map)
             (render (str "{% for x in " items " %}{{x}}{% empty %}none{% endfor %}") context-map)])
      "xs"                         {}
      "xs|sort"                    {}
      "xs|take:2|drop:1"           {}
      "xs|default:@ys"             {}
      "xs|default:@ys|sort"        {}
      "xs|default:@ys|default:@zs" {}
      "xs|default:@ys"             {:ys []}
      "xs|default-if-empty:@ys"    {:xs []}
      "xs|first"                   {:xs []}))
  (testing "false is the same as a missing list when there's a default"
    (are [expected items context-map]
         (= expected
            (render (str "{% for x in " items " %}{{x}}{% endfor %}") context-map)
            (render (str "{% for x in " items " %}{{x}}{% empty %}none{% endfor %}") context-map))
      "12" "xs|default:@ys"             {:xs false :ys [1 2]}
      "ab" "xs|default:\"ab\""          {:xs false}
      "12" "xs|default-if-empty:@ys"    {:xs false :ys [1 2]}
      "12" "xs|safe|default:@ys"        {:xs false :ys [1 2]}
      "21" "xs|sort|default:@ys"        {:xs false :ys [2 1]}
      "12" "xs|default:@ys|default:@zs" {:xs false :zs [1 2]}
      "12" "xs|default:@ys|default:@zs" {:ys false :zs [1 2]})
    (are [items context-map]
         (= ["" "none"]
            [(render (str "{% for x in " items " %}{{x}}{% endfor %}") context-map)
             (render (str "{% for x in " items " %}{{x}}{% empty %}none{% endfor %}") context-map)])
      "xs|default:@ys"             {:xs false}
      "xs|default:@ys"             {:ys false}
      "xs|default:@ys"             {:xs false :ys false}
      "xs|default:@ys|sort"        {:xs false}
      "xs|default:@ys|default:@zs" {:ys false}
      "xs|default-if-empty:@ys"    {:xs [] :ys false})
    (testing "also when the filters are bypassed for missing values"
      (binding [*filter-missing-values* false]
        (is (= "12" (render "{% for x in xs|sort|default:@ys %}{{x}}{% endfor %}" {:xs false :ys [1 2]})))))
    (testing "without a default it's an error, because it isn't a list"
      (is (thrown? Exception (render "{% for x in xs %}{{x}}{% endfor %}" {:xs false})))))
  (testing "the formatter for missing values"
    (binding [*missing-value-formatter* (fn [tag _] (str "missing: " tag))]
      (is (= "missing: {:tag-name :for, :args [:xs]}"
             (render "{% for x in xs|sort %}{{x}}{% endfor %}" {})
             (render "{% for x in xs|default:@ys|sort %}{{x}}{% endfor %}" {})))
      (testing "isn't called when there's a default"
        (is (= "12" (render "{% for x in xs|default:@ys %}{{x}}{% endfor %}" {:ys [1 2]})))
        (is (= "" (render "{% for x in xs|default:@ys|first %}{{x}}{% endfor %}" {:ys []}))))
      (testing "is called when the filters are bypassed for missing values"
        (binding [*filter-missing-values* false]
          (is (= "missing: {:tag-name :for, :args [:xs]}"
                 (render "{% for x in xs|default:@ys %}{{x}}{% endfor %}" {:ys [1 2]})))))))
  (testing "a list that's marked as safe"
    (are [expected context-map]
         (= expected
            (render "{% for x in xs|safe|default:@ys %}{{x}}{% endfor %}" context-map)
            (render "{% with zs=xs|safe %}{% for x in zs|default:@ys %}{{x}}{% endfor %}{% endwith %}" context-map)
            (render "{% with zs=xs|safe %}{% for x in zs|sort-reversed|sort|default:@ys %}{{x}}{% endfor %}{% endwith %}" context-map))
      "12" {:ys [1 2]}
      "34" {:xs [3 4] :ys [1 2]}))
  (testing "a filter that's skipped doesn't have to exist"
    (is (= ["" "none"]
           [(render "{% for x in xs|nope %}{{x}}{% endfor %}" {})
            (render "{% for x in xs|nope %}{{x}}{% empty %}none{% endfor %}" {})])))
  (testing "a filter that gets the wrong thing is still an error"
    (is (thrown-with-msg? Exception #"'xs\|sort' and filter 'sort'"
                          (render "{% for x in xs|sort %}{{x}}{% empty %}none{% endfor %}" {:xs 5})))))

(deftest nested-for-test
  (is
    (= (fix-line-sep "<html>\n<body>\n<ul>\n\n\t<li>\n\t\n\ttest\n\t\n\t</li>\n\n\t<li>\n\t\n\ttest1\n\t\n\t</li>\n \n</ul>\n</body>\n</html>")
       (render-template (parse parse-input (str path "nested-for.html"))
                        {:name "Bob" :users [[{:name "test"}] [{:name "test1"}]]}))))

(defn- with-string-keys
  "The same data with a string for each keyword."
  [data]
  (walk/postwalk #(if (keyword? %) (subs (str %) 1) %) data))

;; https://github.com/yogthos/Selmer/issues/121
(deftest nested-for-with-dots-in-names
  (let [data {:my.app/res [{:x.y/a "A1" :x.c [{:p.q/aa "AA1" :n.n 2} {:p.q/aa "AA2" :n.n 1}]}
                           {:x.y/a "A2" :x.c []}
                           {:x.y/a "A3"}]}]
    (are [expected s] (= expected (render s data) (render s (with-string-keys data)))
      "A1(AA1)(AA2)A2A3"
      "{% for i in my..app/res %}{{i.x..y/a}}{% for j in i.x..c %}({{j.p..q/aa}}){% endfor %}{% endfor %}"

      "A1(AA1)(AA2)A2(none)A3(none)"
      "{% for i in my..app/res %}{{i.x..y/a}}{% for j in i.x..c %}({{j.p..q/aa}}){% empty %}(none){% endfor %}{% endfor %}"

      "A1(AA2)A2A3"
      "{% for i in my..app/res %}{{i.x..y/a}}{% for j in i.x..c|drop:1 %}({{j.p..q/aa}}){% endfor %}{% endfor %}"

      "(AA1)(AA2)"
      "{% for i in my..app/res %}{% with cs=i.x..c %}{% for j in cs %}({{j.p..q/aa}}){% endfor %}{% endwith %}{% endfor %}"

      "AA1"
      "{% for i in my..app/res %}{% for j in i.x..c %}{% if j.n..n > 1 %}{{j.p..q/aa}}{% endif %}{% endfor %}{% endfor %}"

      "(-AA1)(AA1-AA2)"
      "{% for i in my..app/res %}{% for j in i.x..c %}({{forloop.previous.j.p..q/aa}}-{{j.p..q/aa}}){% endfor %}{% endfor %}"

      "(A1 AA1)(A1 AA2)"
      "{% for a..b in my..app/res %}{% for c..d/e in a..b.x..c %}({{a..b.x..y/a}} {{c..d/e.p..q/aa}}){% endfor %}{% endfor %}"))
  (testing "three levels"
    (is (= "123,124,"
           (render "{% for i in xs %}{% for j in i.a..b %}{% for k in j.c..d %}{{i.n..n}}{{j.n..n}}{{k}},{% endfor %}{% endfor %}{% endfor %}"
                   {:xs [{:n.n 1 :a.b [{:n.n 2 :c.d [3 4]}]}]}))))
  (testing "in a file, along with an include"
    (is (= "A1(AA1)(AA2)"
           (render-files {"main.txt" "{% for i in res %}{{i.x..y/a}}{% for j in i.x..c %}{% include \"cell.txt\" with v..w=j.p..q/aa %}{% endfor %}{% endfor %}"
                          "cell.txt" "({{v..w}})"}
                         {:res [{:x.y/a "A1" :x.c [{:p.q/aa "AA1"} {:p.q/aa "AA2"}]}]}))))
  (testing "known variables"
    (is (= #{[:my.app/res] [:x.y :z]}
           (known-variable-paths "{% for i in my..app/res %}{% for j in i.x..c %}{{j.p..q/aa}}{{x..y.z}}{% endfor %}{% endfor %}")))))

(deftest test-map-lookup
  (is (= (render "{{foo}}" {:foo {:bar 42}})
         "{:bar 42}"))
  (is (= (render "{{foo.bar}}" {:foo {:bar 42}})
         "42")))

(deftest script-style
  (is
   (= "<script src=\"/js/site.js\" type=\"application/javascript\"></script>"
      (render "{% script \"/js/site.js\" %}" {})))
  (is
   (= "<script src=\"/myapp/js/site.js\" type=\"application/javascript\"></script>"
      (render "{% script \"/js/site.js\" %}" {:selmer/context "/myapp"})))
  (is
   (= "<script src=\"/myapp/js/site.js\" type=\"application/javascript\"></script>"
      (render "{% script path %}" {:selmer/context "/myapp" :path "/js/site.js"})))
  (is
   (= "<script src=\"/myapp/JS/SITE.JS\" type=\"application/javascript\"></script>"
      (render "{% script path|upper %}" {:selmer/context "/myapp" :path "/js/site.js"})))
  (is
    (= "<script src=\"//localhost:5173/js/site.js\" type=\"application/javascript\"></script>"
       (render "{% script \"//localhost:5173/js/site.js\" %}" {})))
  (is
    (= "<script src=\"//localhost:5173/js/site.js\" type=\"application/javascript\"></script>"
       (render "{% script path %}" {:selmer/context "//localhost:5173/" :path "/js/site.js"})))
  (is
   (= "<link href=\"/myapp/css/screen.css\" rel=\"stylesheet\" type=\"text/css\" />"
      (render "{% style \"/css/screen.css\" %}" {:selmer/context "/myapp"})))
  (is
   (= "<link href=\"/myapp/css/screen.css\" rel=\"stylesheet\" type=\"text/css\" />"
      (render "{% style path %}" {:selmer/context "/myapp" :path "/css/screen.css"})))
  (is
   (= "<link href=\"/myapp/CSS/SCREEN.CSS\" rel=\"stylesheet\" type=\"text/css\" />"
      (render "{% style path|upper %}" {:selmer/context "/myapp" :path "/css/screen.css"})))
  ;; Test cases for null/empty context and path (NPE fix)
  (is
   (= "<script src=\"\" type=\"application/javascript\"></script>"
      (render "{% script path %}" {:path nil})))
  (is
   (= "<script src=\"\" type=\"application/javascript\"></script>"
      (render "{% script path %}" {:path ""})))
  (is
   (= "<script src=\"js/site.js\" type=\"application/javascript\"></script>"
      (render "{% script path %}" {:path "js/site.js"})))
  (is
   (= "<link href=\"\" rel=\"stylesheet\" type=\"text/css\" />"
      (render "{% style path %}" {:path nil})))
  (is
   (= "<link href=\"\" rel=\"stylesheet\" type=\"text/css\" />"
      (render "{% style path %}" {:path ""})))
  (is
   (= "<link href=\"css/screen.css\" rel=\"stylesheet\" type=\"text/css\" />"
      (render "{% style path %}" {:path "css/screen.css"}))))

(deftest script-style-quoted-uri
  (are [uri s] (= [(str "<script src=\"" uri "\" type=\"application/javascript\"></script>")
                   (str "<link href=\"" uri "\" rel=\"stylesheet\" type=\"text/css\" />")]
                  [(render (str "{% script " s " %}") {:v "?x&y"})
                   (render (str "{% style " s " %}") {:v "?x&y"})])
    "/A"         "\"/a\"|upper"
    "/a"         "\"/a\"|default:\"/b\""
    "/a-1"       "\"/a\"|add:\"-1\""
    "/A-1"       "\"/a\"|upper|add:\"-1\""
    "/a?x&amp;y" "\"/a\"|add:@v"
    "/a?x&y"     "\"/a?x&y\""
    "/a|b"       "\"/a|b\""
    "/a b"       "\"/a b\""
    ""           "\"\""))

(deftest script-async
  (is
    (= "<script async src=\"/js/site.js\" type=\"application/javascript\"></script>"
      (render "{% script \"/js/site.js\" async=\"true\" %}" {})))
  (is
    (= "<script async src=\"/js/site.js\" type=\"application/javascript\"></script>"
      (render "{% script \"/js/site.js\" async=1 %}" {})))
  (is
    (= "<script async src=\"/js/site.js\" type=\"application/javascript\"></script>"
      (render "{% with var = 1 %}{% script \"/js/site.js\" async=var %}{% endwith %}" {})))
  (is
    (= "<script src=\"/js/site.js\" type=\"application/javascript\"></script>"
      (render "{% script \"/js/site.js\" async=nil %}" {}))))

(deftest script-defer
  (is
    (= "<script defer src=\"/js/site.js\" type=\"application/javascript\"></script>"
      (render "{% script \"/js/site.js\" defer=\"true\" %}" {})))
  (is
    (= "<script defer src=\"/js/site.js\" type=\"application/javascript\"></script>"
      (render "{% script \"/js/site.js\" defer=1 %}" {})))
  (is
    (= "<script defer src=\"/js/site.js\" type=\"application/javascript\"></script>"
      (render "{% with var = 1 %}{% script \"/js/site.js\" defer=var %}{% endwith %}" {})))
  (is
    (= "<script src=\"/js/site.js\" type=\"application/javascript\"></script>"
      (render "{% script \"/js/site.js\" defer=nil %}" {}))))

(deftest script-type
  (is
    (= "<script src=\"/js/site.js\" type=\"module\"></script>"
       (render "{% script \"/js/site.js\" type=\"module\" %}" {})))
  (is
    (= "<script src=\"/js/site.js\" type=\"application/javascript\"></script>"
       (render "{% script \"/js/site.js\" %}" {}))))

(deftest script-args
  (testing "delimiters in doublequotes"
    (is (= "<script src=\"/a.js\" type=\"text/javascript; charset=utf-8\"></script>"
           (render "{% script \"/a.js\" type=\"text/javascript; charset=utf-8\" %}" {})))
    (is (= "<script async src=\"/a.js\" type=\"a=b\"></script>"
           (render "{% script \"/a.js\" async = 1 type=t|default:\"a=b\" %}" {}))))
  (testing "error for an arg without a value"
    (is (thrown-with-msg? Exception #"invalid arguments passed to tag: \[\"async\"\]"
                          (render "{% script \"/a.js\" async %}" {})))))

;; Tests for namespaced keys (issue #325)
(deftest script-namespaced-async
  (is
    (= "<script async src=\"/js/site.js\" type=\"application/javascript\"></script>"
       (render "{% script \"/js/site.js\" %}" {:selmer/async true})))
  (is
    (= "<script src=\"/js/site.js\" type=\"application/javascript\"></script>"
       (render "{% script \"/js/site.js\" %}" {:selmer/async false}))))

(deftest script-namespaced-defer
  (is
    (= "<script defer src=\"/js/site.js\" type=\"application/javascript\"></script>"
       (render "{% script \"/js/site.js\" %}" {:selmer/defer true})))
  (is
    (= "<script src=\"/js/site.js\" type=\"application/javascript\"></script>"
       (render "{% script \"/js/site.js\" %}" {:selmer/defer false}))))

(deftest script-namespaced-type
  (is
    (= "<script src=\"/js/site.js\" type=\"module\"></script>"
       (render "{% script \"/js/site.js\" %}" {:selmer/type "module"})))
  ;; Verify user's own :type key doesn't conflict when using namespaced key
  (is
    (= "<script src=\"/js/site.js\" type=\"module\"></script>"
       (render "{% script \"/js/site.js\" %}" {:selmer/type "module" :type :my-value}))))

(deftest script-namespaced-priority
  ;; Namespaced key takes priority over non-namespaced
  (is
    (= "<script src=\"/js/site.js\" type=\"module\"></script>"
       (render "{% script \"/js/site.js\" %}" {:selmer/type "module" :type "text/javascript"}))))

(deftest script-falsey-namespaced-key
  ;; When :selmer/async is false, should NOT fall back to deprecated :async
  (is
    (= "<script src=\"/js/site.js\" type=\"application/javascript\"></script>"
       (render "{% script \"/js/site.js\" %}" {:selmer/async false :async true})))
  (is
    (= "<script src=\"/js/site.js\" type=\"application/javascript\"></script>"
       (render "{% script \"/js/site.js\" %}" {:selmer/defer false :defer true}))))

(deftest script-deprecated-key-warning
  ;; Reset warned-keys so warnings are emitted fresh
  (reset! @#'selmer.util/warned-keys #{})
  (let [warnings (atom [])]
    (binding [*deprecation-warning-handler* #(swap! warnings conj %)]
      (render "{% script \"/js/site.js\" %}" {:async true}))
    (is (= 1 (count @warnings)))
    (is (str/includes? (first @warnings) ":selmer/async")))
  ;; Second call should NOT warn again (once per key per session)
  (let [warnings (atom [])]
    (binding [*deprecation-warning-handler* #(swap! warnings conj %)]
      (render "{% script \"/js/site.js\" %}" {:async true}))
    (is (= 0 (count @warnings))))
  ;; Reset and test defer warning
  (reset! @#'selmer.util/warned-keys #{})
  (let [warnings (atom [])]
    (binding [*deprecation-warning-handler* #(swap! warnings conj %)]
      (render "{% script \"/js/site.js\" %}" {:defer true}))
    (is (= 1 (count @warnings)))
    (is (str/includes? (first @warnings) ":selmer/defer")))
  ;; No warning when *warn-on-deprecated-keys* is false
  (reset! @#'selmer.util/warned-keys #{})
  (let [warnings (atom [])]
    (binding [*deprecation-warning-handler* #(swap! warnings conj %)
              *warn-on-deprecated-keys* false]
      (render "{% script \"/js/site.js\" %}" {:async true}))
    (is (= 0 (count @warnings)))))

(deftest script-deprecated-key-warning-default-handler
  ;; Verify the default handler writes to stderr (the println fallback path)
  (reset! @#'selmer.util/warned-keys #{})
  (let [sw (java.io.StringWriter.)]
    (binding [*err* sw]
      (render "{% script \"/js/site.js\" %}" {:async true}))
    (is (str/includes? (str sw) "DEPRECATION WARNING"))
    (is (str/includes? (str sw) ":selmer/async"))))

(deftest cycle-state-test
  (let [template (parse parse-input (java.io.StringReader. "{% for x in xs %}{% cycle a b %}{% endfor %}{% cycle c d %}"))
        render   #(render-template template {:xs [1 2 3]})]
    (testing "each render starts with the first value"
      (is (= ["abac" "abac" "abac"] (repeatedly 3 render))))
    (testing "renders at the same time don't share the position"
      (is (= ["abac"] (distinct (pmap (fn [_] (render)) (range 500)))))))
  (testing "files that are cached"
    (with-files {"cycle.html" "{% for x in xs %}{% cycle a b %}{% endfor %}"}
      (fn [opts]
        (is (= ["aba" "aba"] (repeatedly 2 #(render-file "cycle.html" {:xs [1 2 3]} opts)))))))
  (testing "the position is kept in nested loops and in the content of other tags"
    (is (= "aba;bab;" (render "{% for x in xs %}{% for y in ys %}{% cycle a b %}{% endfor %};{% endfor %}" {:xs [1 2] :ys [1 2 3]})))
    (is (= "aba" (render "{% for x in xs %}{% if x %}{% with y=x %}{% cycle a b %}{% endwith %}{% endif %}{% endfor %}" {:xs [1 2 3]})))))

(deftest cycle-test
  (is
    (= "\"foo\"1\"bar\"2\"baz\"1\"foo\"2\"bar\"1"
       (render "{% for i in range %}{% cycle \"foo\" \"bar\" \"baz\" %}{% cycle 1 2 %}{% endfor %}"
               {:range (range 5)}))))

(deftest render-test
  (is (= "<ul><li>0</li><li>1</li><li>2</li><li>3</li><li>4</li></ul>"
         (render-template (parse parse-input (java.io.StringReader. "<ul>{% for item in items %}<li>{{item}}</li>{% endfor %}</ul>"))
                          {:items (range 5)}))))

(deftest nested-forloop-first
  (is (= (render (str "{% for x in list1 %}"
                      "{% for y in list2 %}"
                      "{{x}}-{{y}}"
                      "{% if forloop.first %}'{% endif %} "
                      "{% endfor %}{% endfor %}")
                 {:list1 '[a b c]
                  :list2 '[1 2 3]})
         "a-1' a-2 a-3 b-1' b-2 b-3 c-1' c-2 c-3 ")))

(deftest forloop-with-one-element
  (is (= (render (str "{% for x in list %}"
                      "-{{x}}"
                      "{% endfor %}")
                 {:list '[a]})
         "-a")))

(deftest forloop-with-no-elements
  (is (= (render (str "before{% for x in list %}"
                      "-{{x}}"
                      "{% endfor %}after")
                 {:list '[]})
         "beforeafter")))

(deftest tag-sum-test
  (is
    (= "3"
       (render "{% sum foo %}" {:foo 3})) "sum of Foo solely should be 3")
  (is
    (= "5"
       (render "{% sum foo bar %}" {:foo 2 :bar 3})) "sum of Foo and bar should be 5")
  (is
    (= "6"
       (render "{% sum foo foo %}" {:foo 3})) "sum of Foo twice should be 6")
  (is
    (= "6"
       (render "{% sum foo bar baz %}" {:foo 3 :bar 2 :baz 1})))
  (is
    (= "6"
       (render "{% sum foo bar.baz %}" {:foo 3 :bar {:baz 3}})))
  (is
    (= "2.2"
       (render "{% sum foo \\1.1 %}" {:foo 1.1})))
  (is
    (= "3"
       (render "{% sum \\1 \\2 %}" {})))
  (is
    (= "6"
       (render "{% sum foo bar.baz %}" {"foo" 3 "bar" {"baz" 3}})) "keys can be strings")
  (is
    (= "3000000001"
       (render "{% sum foo \\3000000000 %}" {:foo 1})) "the number doesn't have to fit into an int"))


(deftest tag-info-test
  (is
    (= {:args ["i" "in" "nums"], :tag-name :for, :tag-type :expr}
       (read-tag-info (java.io.StringReader. "% for i in nums %}"))))
  (is
    (= {:tag-value "nums", :tag-type :filter}
       (read-tag-info (java.io.StringReader. "{ nums }}")))))

(deftest if-tag-test
  (is
    (= (fix-line-sep "\n\n\n\n<h1>NOT BAR!</h1>\n\n\n\n\"bar\"\n\n\n\n\t\n\tinner\n\t\n")
       (render-template (parse parse-input (str path "if.html")) {:nested "x" :inner "y"})))
  (is
    (= (fix-line-sep "\n\n\n\n<h1>NOT BAR!</h1>\n\n\n\n\"foo\"\n\n\n")
       (render-template (parse parse-input (str path "if.html")) {:user-id "bob"})))
  (is
    (= (fix-line-sep "\n\n\n\n<h1>NOT BAR!</h1>\n\n\n\n\"bar\"\n\n\n")
       (render-template (parse parse-input (str path "if.html")) {:foo false})))
  (is
    (= (fix-line-sep "\n<h1>FOO!</h1>\n\n\n\n\n<h1>NOT BAR!</h1>\n\n\n\n\"bar\"\n\n\n")
       (render-template (parse parse-input (str path "if.html")) {:foo true})))
  (is
    (= (fix-line-sep "\n<h1>FOO!</h1>\n\n\n\n\n<h1>BAR!</h1>\n\n\n\n\"bar\"\n\n\n")
       (render-template (parse parse-input (str path "if.html")) {:foo true :bar "test"})))
  (is
    (= ""
       (render "{% if x > 2 %}bigger{% endif %}" {:v 3})))
  (is
    (= "ok"
       (render "{% if x = 2.0 %}ok{% endif %}" {:x 2})))
  (is
    (= "doublenil"
       (render "{% if x = y %}doublenil{% endif %}" {})))
  (is
    (= "ok"
       (render "{% if x|length = 5 %}ok{% endif %}" {:x (range 5)})))
  (is
    (= "bigger"
       (render "{% if v > 2 %}bigger{% endif %}" {:v 3})))
  (is
    (= ""
       (render "{% if v > 2 %}bigger{% endif %}" {:v 0})))
  (is
    (= "bigger"
       (render "{% if v > -2 %}bigger{% endif %}" {:v 0})))
  (is
    (= ""
      (render "{% if v > -2 %}bigger{% endif %}" {:v -3})))
  (is
    (= "not bigger"
       (render "{% if not v > 2 %}not bigger{% endif %}" {:v 0})))
  (is
    (= "smaller"
       (render "{% if not v > 2 %}bigger{% else %}smaller{% endif %}" {:v 5})))
  (is
    (= "equal"
       (render "{% if 5 = v %}equal{% endif %}" {:v 5})))
  (is
    (= ""
       (render "{% if not 5 = v %}equal{% endif %}" {:v 5})))
  (is
    (= "greater equal"
       (render "{% if 5 <= v %}greater equal{% endif %}" {:v 5})))
  (is
    (= "less equal"
       (render "{% if 5 >= v %}less equal{% endif %}" {:v 5})))
  (is
    (= "less equal"
       (render "{% if v1 >= v2 %}less equal{% endif %}" {:v1 5 :v2 3})))
  (is
    (= " no value "
       (render "{% if user-id %} has value {% else %} no value {% endif %}" {})))
  (is (= (render "{% if foo %}foo is true{% endif %}" {:foo true})
         "foo is true"))
  (is (= (render "{% if foo %}foo is true{% endif %}" {:foo false})
         ""))
  (is (= (render "{% if foo %}foo is true{% else %}foo is false{% endif %}"
                 {:foo true})
         "foo is true"))
  (is (= (render "{% if foo %}foo is true{% else %}foo is false{% endif %}"
                 {:foo false})
         "foo is false"))
  (is (= (render "{% if fruit = \"banana\"%}for monkey{% else %}not banana{% endif %}"
                 {:fruit "banana"})
         "for monkey"))

  (let [template
        (parse parse-input
               (java.io.StringReader.
                 "{% if foo %}
                  foo is true
                  {% if bar %}bar is also true{% endif %}
                  {% else %} foo is false
                  {% if baz %}but baz is true {% else %}baz is also false{% endif %}
                  {% endif %}"))]
    (is (= (render-template template {:foo true :bar true :baz false})
           "\n                  foo is true\n                  bar is also true\n                  "))
    (is (= (render-template template {:foo false :bar true :baz false})
           " foo is false\n                  baz is also false\n                  "))
    (is (= (render-template template {:foo false :bar true :baz true})
           " foo is false\n                  but baz is true \n                  ")))
  (is (thrown? Exception (render "foo {% else %} bar" {}))))

(deftest elif
  (is (= "bar!"
         (string/trim (render "{% if foo %}   foo!
                               {% elif bar %} bar!
                               {% elif baz %} baz!
                               {% else %}     else!
                               {% endif %}"
                              {:foo false
                               :bar true
                               :baz true}))))
  (is (= "baz!"
         (string/trim (render "{% if foo %}   foo!
                               {% elif bar %} bar!
                               {% elif baz %} baz!
                               {% else %}     else!
                               {% endif %}"
                              {:foo false
                               :bar false
                               :baz true}))))
  (is (= "else!"
         (string/trim (render "{% if foo %}   foo!
                               {% elif bar %} bar!
                               {% elif baz %} baz!
                               {% else %}     else!
                               {% endif %}"
                              {:foo false
                               :bar false
                               :baz false}))))
  (is (= "bar!"
         (string/trim (render-file "templates/elif.html" {:bar true}))))
  (is (= ""
         (string/trim (render "{% if foo %}   foo!
                               {% elif bar %} bar!
                               {% elif baz %} baz!
                               {% endif %}"
                              {:foo false
                               :bar false
                               :baz false}))))
  (is (= "bar!"
         (string/trim (render "{% if foo > 3 %}       foo!
                               {% elif not bar = 3 %} bar!
                               {% elif baz %}         baz!
                               {% endif %}"
                              {:foo 2
                               :bar 4
                               :baz false}))))
  (is (= "potato"
         (string/trim (render "{% if foo > 3 %}       foo!
                               {% elif any bar baz %} potato
                               {% endif %}"
                              {:foo 2
                               :bar false
                               :baz true})))))

(deftest for-respects-missing-value-formatter
  ;; Using bindings instead of set-missing-value-formatter! to avoid cleanup
  (binding [*missing-value-formatter* (fn [tag context-map]
                                        (str "missing: " tag))]
    (is (= (render "{% for e in things %}{% endfor %}" {})
           "missing: {:tag-name :for, :args [:things]}"))
    (is (= (render "{% for e in things.a %}{% endfor %}" {:things {}})
           "missing: {:tag-name :for, :args [:things :a]}"))))

(deftest test-if-not
  (is (= (render "{% if not foo %}foo is true{% endif %}" {:foo true})
         ""))
  (is (= (render "{% if not foo %}foo is true{% endif %}" {:foo false})
         "foo is true")))

(deftest test-nested-if
  (is (= (render (str "{% if foo %}before bar {% if bar %}"
                      "foo & bar are true"
                      "{% endif %} after bar{% endif %}")
                 {:foo true
                  :bar true})
         "before bar foo & bar are true after bar")))

(deftest ifequal-tag-test
  (is (= (fix-line-sep "\n<h1>equal!</h1>\n\n\n\n\n\n<p>not equal</p>\n\n")
         (render-template (parse parse-input (str path "ifequal.html")) {:foo "bar"})))
  (is (= (fix-line-sep "\n\n\n<h1>equal!</h1>\n\n\n\n<p>not equal</p>\n\n")
         (render-template (parse parse-input (str path "ifequal.html")) {:foo "baz" :bar "baz"})))
  (is (= (fix-line-sep "\n\n\n<h1>equal!</h1>\n\n\n\n<h1>equal!</h1>\n\n")
         (render-template (parse parse-input (str path "ifequal.html")) {:baz "test"})))
  (is (= (fix-line-sep "\n\n\n<h1>equal!</h1>\n\n\n\n<p>not equal</p>\n\n")
         (render-template (parse parse-input (str path "ifequal.html")) {:baz "fail"})))

  (is (= (render "{% ifequal foo|upper \"FOO\" %}yez{% endifequal %}" {:foo "foo"})
         "yez"))

  (is (= (render "{% ifequal foo \"foo\" %}yez{% endifequal %}" {:foo "foo"})
         "yez"))
  (is (= (render "{% ifequal foo \"foo\" bar %}yez{% endifequal %}"
                 {:foo "foo"
                  :bar "foo"})
         "yez"))
  (is (= (render "{% ifequal foo \"foo\" bar %}yez{% endifequal %}"
                 {:foo "foo"
                  :bar "bar"})
         ""))
  (is (= (render "{% ifequal foo \"foo\" %}foo{% else %}no foo{% endifequal %}"
                 {:foo "foo"})
         "foo"))
  (is (= (render "{% ifequal foo \"foo\" %}foo{% else %}no foo{% endifequal %}"
                 {:foo false})
         "no foo"))
  (is (= (render "{% ifequal foo :foo %}foo{% endifequal %}"
                 {:foo :foo})
         "foo")))

(deftest ifunequal-tag-test
  (is (= (render "{% ifunequal foo \"bar\" %}yez{% endifunequal %}" {:foo "foo"})
         "yez"))
  (is (= (render "{% ifunequal foo \"foo\" %}yez{% endifunequal %}" {:foo "foo"})
         ""))
  (is (= (render "{% ifunequal foo|upper \"foo\" %}yez{% endifunequal %}" {:foo "foo"})
         "yez"))
  (is (= (render "{% ifunequal foo :bar %}foo{% endifunequal %}"
                 {:foo :foo})
         "foo")))

(deftest compare-values-test
  (testing "values that are escaped in the output"
    (are [template] (= "yes" (render template {:x "it's <b>" :y "it's <b>"}))
      "{% if x = y %}yes{% endif %}"
      "{% if x = \"it's <b>\" %}yes{% endif %}"
      "{% if \"IT'S <B>\" = x|upper %}yes{% endif %}"
      "{% if x|safe = y %}yes{% endif %}"
      "{% ifequal x \"it's <b>\" y %}yes{% endifequal %}"
      "{% ifunequal x \"it's <b>\" %}no{% else %}yes{% endifunequal %}"))
  (testing "strings with filters"
    (are [template] (= "yes" (render template {:x "FOO"}))
      "{% if x = \"foo\"|upper %}yes{% endif %}"
      "{% if \"FOO\"|default:\"bar\" = x %}yes{% endif %}"
      "{% ifequal x \"foo\"|upper %}yes{% endifequal %}"))
  (testing "a safe tag only has an effect on the output"
    (are [expected template]
         (= expected
            (render template {:n 5 :s "5" :k :foo :f false :b "<b>" :xs []})
            (render (str "{% safe %}" template "{% endsafe %}") {:n 5 :s "5" :k :foo :f false :b "<b>" :xs []}))
      "yes"   "{% if n = 5 %}yes{% endif %}"
      "yes"   "{% if n = 5.0 %}yes{% endif %}"
      "yes"   "{% if n = s %}yes{% endif %}"
      "yes"   "{% if n|safe = 5 %}yes{% endif %}"
      "yes"   "{% if n > 4 %}yes{% endif %}"
      "yes"   "{% if n|safe > 4 %}yes{% endif %}"
      "yes"   "{% if n <= s %}yes{% endif %}"
      "yes"   "{% if k = :foo %}yes{% endif %}"
      "yes"   "{% if f = \"false\" %}yes{% endif %}"
      "yes"   "{% ifequal n 5 %}yes{% endifequal %}"
      "yes"   "{% ifequal k :foo %}yes{% endifequal %}"
      "yes"   "{% ifunequal n 5 %}no{% else %}yes{% endifunequal %}"
      "yes"   "{% if not f %}yes{% endif %}"
      "5"     "{% firstof x n %}"
      "false" "{{f}}"
      "false" "{{f|safe}}"
      "false" "{{\"foo\"|empty?}}"))
  (testing "an empty list in a safe tag is the same as a missing value"
    (are [expected template]
         (= expected (render (str "{% safe %}" template "{% endsafe %}") {:xs [] :y "y"}))
      "y"  "{% firstof xs y %}"
      "no" "{% if xs > 5 %}yes{% else %}no{% endif %}"
      "no" "{% if xs <= xs %}yes{% else %}no{% endif %}")
    (is (= "y" (render "{% firstof xs|safe y %}" {:xs [] :y "y"}))))
  (testing "missing values and empty strings"
    (are [expected template] (= expected (render template {:xs []}))
      "yes" "{% if x = y %}yes{% endif %}"
      "yes" "{% if x = y|safe %}yes{% endif %}"
      "yes" "{% ifequal x|safe y %}yes{% endifequal %}"
      "no"  "{% if x = \"\" %}yes{% else %}no{% endif %}"
      "no"  "{% if x|safe = \"\" %}yes{% else %}no{% endif %}"
      "yes" "{% if xs|first = \"\" %}yes{% endif %}"
      "no"  "{% if x > 0 %}yes{% else %}no{% endif %}"
      "no"  "{% if xs|first > 0 %}yes{% else %}no{% endif %}")
    (are [context-map] (= "no" (render "{% if x > y %}yes{% else %}no{% endif %}" context-map))
      {}
      {:x 1}
      {:y 1}
      {:x 1 :y ""}))
  (testing "numbers"
    (are [expected x y] (= expected (render "{% if x = y %}yes{% else %}no{% endif %}" {:x x :y y}))
      "yes" 2 2.0
      "yes" 0.5 ".5"
      "yes" 10000000 1.0E7
      "yes" 0.00001 1.0E-5
      "no"  "1E2" "100"
      "no"  9007199254740993 9007199254740992
      "no"  "9007199254740993" 9007199254740992)
    (is (= "no" (render "{% if x = 9007199254740993 %}yes{% else %}no{% endif %}" {:x 9007199254740992})))
    (is (= "yes" (render "{% if x > 1.0E-5 %}yes{% else %}no{% endif %}" {:x 1}))))
  (testing "decimals and ratios"
    (are [expected x y] (= expected (render "{% if x = y %}yes{% else %}no{% endif %}" {:x x :y y}))
      "yes" 1E+2M 100
      "yes" 1E+2M "100"
      "yes" 0.0000001M "0.0000001"
      "no"  1E+2M 101
      "no"  "1E+2" 100
      "yes" 1/2 0.5
      "yes" 1/2 "0.50"
      "yes" 1/3 1/3
      "yes" 1/2 "1/2"
      "no"  1/2 1)
    (is (= "yes" (render "{% if x = 0.5 %}yes{% else %}no{% endif %}" {:x 1/2}))))
  (testing "bigger and smaller numbers"
    (are [expected x op y]
         (= expected
            (render (str "{% if x " op " y %}yes{% else %}no{% endif %}") {:x x :y y}))
      "yes" 9007199254740993 ">" 9007199254740992
      "yes" "9007199254740992" "<" "9007199254740993"
      "no"  9007199254740992 ">=" 9007199254740993
      "no"  9007199254740993 "<=" 9007199254740992
      "yes" 9007199254740993 ">=" 9007199254740993
      "yes" 9007199254740993 "<=" 9007199254740993
      "yes" 1/2 ">" 1/3
      "no"  1/2 "<" 0.5
      "yes" 1/2 "<=" 0.5
      "yes" 1E+2M ">" 99.5
      "yes" 1 "<" Double/POSITIVE_INFINITY
      "yes" Double/NEGATIVE_INFINITY "<" "-5"
      "no"  1 "<" Double/NaN
      "yes" " 6 " ">" 5
      "yes" "+6" ">" 5
      "yes" "1e3" ">" 999)
    (are [expected s] (= expected (render (str "{% if " s " %}yes{% else %}no{% endif %}")
                                          {:x 9007199254740993 :half 1/2}))
      "yes" "x > 9007199254740992"
      "yes" "9007199254740992 < x"
      "no"  "x <= 9007199254740992"
      "yes" "half > 0.3"
      "yes" "0.3 < half")
    (is (thrown? NumberFormatException (render "{% if x > 5 %}yes{% endif %}" {:x "foo"}))))
  (testing "long strings of digits don't take a long time"
    (let [digits (apply str (repeat 1000000 "7"))]
      (are [expected x y]
           (= expected (deref (future (render "{% if x = y %}yes{% else %}no{% endif %}" {:x x :y y})) 10000 "timeout"))
        "yes" digits digits
        "no"  digits 5
        "no"  (str digits "x") 5
        "no"  (str "5." digits) 5)))
  (testing "collections"
    (is (= "yes" (render "{% ifequal x y %}yes{% endifequal %}" {:x [1 2] :y '(1 2)})))
    (is (= "no" (render "{% ifequal x y %}yes{% else %}no{% endifequal %}" {:x [1 2] :y [2 1]})))))

(deftest safe-tag
  (is (= (render "{% safe %} {% if bar %}{% for i in y %} {{foo|upper}} {% endfor %}{%endif%} {% endsafe %}"
                 {:bar true :foo "<foo>" :y [1 2]})
         "  <FOO>  <FOO>  "))
  (is (= (render-file "templates/safe.html" {:bar true :unsafe "<script>window.location.replace('http://not.so.safe');</script>"})
         "<script>window.location.replace('http://not.so.safe');</script>")))

(deftest safe-tag-rendering
  ;; .render-node should return an integer as add is defined as a safe filter
  (is (= 42 (-> (parse parse-input
                       (StringReader. "{{seed|safe}}"))
                ^selmer.node.INode first
                (.render-node {:seed 42})))))

(deftest filter-tag-test
  (is
    (= "ok"
       ((filter-tag {:tag-value "foo.bar.baz"}) {:foo {:bar {:baz "ok"}}})))
  (is
    (= "ok"
       ((filter-tag {:tag-value "foo"}) {:foo "ok"}))))

(deftest tag-content-test
  (is
    (= {:if   {:args nil :content ["foo bar "]}
        :else {:args nil :content [" baz"]}}
       (into {}
             (map
               (fn [[k v]]
                 [k (update-in v [:content] #(map (fn [node] (.render-node ^selmer.node.INode node {})) %))])
               (tag-content (java.io.StringReader. "foo bar {%else%} baz{% endif %}") :if :else :endif)))))
  (is
    (= {:for {:args nil, :content ["foo bar  baz"]}}
       (update-in (tag-content (java.io.StringReader. "foo bar  baz{% endfor %}") :for :endfor)
                  [:for :content 0] #(.render-node ^selmer.node.INode % {})))))

(deftest filter-upper
  (is (= "FOO" (render "{{f|upper}}" {:f "foo"}))))

(deftest filter-email
  (is (= "<a href='mailto:foo@bar.baz'>foo@bar.baz</a>"
         (render "{{e|email}}" {:e "foo@bar.baz"})))
  (is (= "<a href='mailto:foo@bar'>foo@bar</a>"
         (render "{{e|email:false}}" {:e "foo@bar"})))
  (is (thrown? Exception (render "{{e|email}}" {:e "foo@bar"}))))

(deftest filter-email-escapes-html
  (is (= "<a href='mailto:x&#39;&gt;&lt;script&gt;alert(1)&lt;/script&gt;'>x&#39;&gt;&lt;script&gt;alert(1)&lt;/script&gt;</a>"
         (render "{{e|email:false}}" {:e "x'><script>alert(1)</script>"})))
  (is (= "<a href='mailto:42'>42</a>"
         (render "{{e|email:false}}" {:e 42})))
  (is (= "<a href='mailto:<b>'><b></a>"
         (without-escaping (render "{{e|email:false}}" {:e "<b>"})))))

(deftest filter-01234
  (is (= "<a href='tel:01234-567890'>01234 567890</a>"
         (render "{{p|phone}}" {:p "01234 567890"})))
  (is (= "<a href='tel:+44-1234-567890'>01234 567890</a>"
         (render "{{p|phone:44}}" {:p "01234 567890"})))
  (is (= "<a href='tel:01234-567890'>01234 567890</a>"
         (render "{{p|phone:false}}" {:p "01234 567890"})))
  (is (= "<a href='tel:+44-1234-567890'>01234 567890</a>"
         (render "{{p|phone:44:true}}" {:p "01234 567890"})))
  (is (= "<a href='tel:+44-1234-567890'>01234 567890</a>"
         (render "{{p|phone:44:false}}" {:p "01234 567890"})))
  (is (= "<a href='tel:01234-567890'>01234 567890</a>"
         (render "{{p|phone}}" {:p "01234 567890"})))
  (is (= "<a href='tel:abc-01234-56789'>abc 01234 56789</a>"
         (render "{{p|phone:false}}" {:p "abc 01234 56789"})))
  (is (thrown? Exception (render "{{p|phone}}" {:p "abc 01234 56789"})))
  ;; if an international dialing prefix is supplied which doesn't appear
  ;; to be valid (and we're validating), we ought to get an exception.
  (is (thrown? Exception (render "{{p|phone:true:abc}}" {:p "01234 56789"}))))

(deftest filter-email-phone-safe-input
  (is (= "<a href='mailto:a@b.com'>a@b.com</a>"
         (render "{{e|safe|email}}" {:e "a@b.com"})
         (render "{{e|email|safe}}" {:e "a@b.com"})))
  (is (= "<a href='tel:+44-123'>0123</a>"
         (render "{{p|safe|phone:@prefix}}" {:p "0123" :prefix 44})))
  (testing "characters that get escaped are still rejected by validation"
    (doseq [c ["&" "<" ">" "'" "\""]]
      (is (thrown? Exception (render "{{e|email}}" {:e (str "a" c "@b.com")})))
      (is (thrown? Exception (render "{{p|phone}}" {:p (str "0123" c)}))))))

(deftest filter-added-without-html-marker
  (testing "replacing a built-in filter doesn't inherit its escaping"
    (let [email (:email @filters)]
      (try
        (add-filter! :email (fn [x] (str x "!")))
        (is (= "&lt;b&gt;!" (render "{{e|email}}" {:e "<b>"})))
        (finally (add-filter! :email email)))
      (is (= "<a href='mailto:a@b.com'>a@b.com</a>" (render "{{e|email}}" {:e "a@b.com"}))))))

(deftest filter-phone-escapes-html
  (is (= "<a href='tel:1&#39;&gt;&lt;svg-onload=alert(1)&gt;'>1&#39;&gt;&lt;svg onload=alert(1)&gt;</a>"
         (render "{{p|phone:false}}" {:p "1'><svg onload=alert(1)>"})))
  ;; the prefix can come from the context map too
  (is (= "<a href='tel:+&#39;&gt;&lt;b&gt;-123'>0123</a>"
         (render "{{p|phone:@prefix:false}}" {:p "0123" :prefix "'><b>"})))
  (is (= "<a href='tel:<b>'><b></a>"
         (without-escaping (render "{{p|phone:false}}" {:p "<b>"})))))

(deftest filter-subs
  (is (= "FOO ..." (render "{{f|subs:0:3:\" ...\"}}" {:f "FOO BAR"}))))

(deftest filter-abbreviate
  (are [expected input] (= expected (render input {:f "this is a text to test"}))
    "this is a text t..." "{{f|abbreviate:19:19}}"
    "this is a text to test" "{{f|abbreviate:22:22}}"
    "this is a text to test" "{{f|abbreviate:22:12}}"
    "this is a..." "{{f|abbreviate:21:12}}"
    "this is a text to ..." "{{f|abbreviate:21}}"
    "this is a text to ..." "{{f|abbr-right|abbreviate:21}}"
    "this is a text to ..." "{{f|abbr-left|abbr-right|abbreviate:21}}"
    "... is a text to test" "{{f|abbr-left|abbreviate:21}}"
    "... is a text to test" "{{f|abbr-right|abbr-left|abbreviate:21}}"
    "this is a text to tes" "{{f|abbr-ellipsis:\"\"|abbreviate:21}}"
    "this is a...t to test" "{{f|abbr-middle|abbreviate:21}}"
    "this is a//xt to test" "{{f|abbr-ellipsis://|abbr-middle|abbreviate:21}}"
    "this is a …xt to test" "{{f|abbr-ellipsis:…|abbr-middle|abbreviate:21}}")

  (are [expected input] (= expected (render input {:f "1234567890*0987654321"}))
    "123456 [...] 7654321" "{{f|abbr-middle|abbr-ellipsis:\" [...] \"|abbreviate:20}}"
    "1234567 [..] 7654321" "{{f|abbr-middle|abbr-ellipsis:\" [..] \"|abbreviate:20}}"
    "1234567 [.] 87654321" "{{f|abbr-middle|abbr-ellipsis:\" [.] \"|abbreviate:20}}"
    "12345678900987654321" "{{f|abbr-middle|abbr-ellipsis:\"\"|abbreviate:20}}"
    "123456 [...] 654321" "{{f|abbr-middle|abbr-ellipsis:\" [...] \"|abbreviate:19}}"
    "123456 [..] 7654321" "{{f|abbr-middle|abbr-ellipsis:\" [..] \"|abbreviate:19}}"
    "1234567 [.] 7654321" "{{f|abbr-middle|abbr-ellipsis:\" [.] \"|abbreviate:19}}"
    "...67890*098765..." "{{f|abbr-left|abbreviate:19|abbreviate:18}}"
    "...567890*09876..." "{{f|abbreviate:19|abbr-left|abbreviate:18}}")

  (is (thrown-with-msg? Exception #"15 .* 14"
                        (render "{{f|abbr-ellipsis:\"a long ellipsis\"|abbreviate:14}}" {:f "short text"})))
  (is (thrown-with-msg? Exception #"14 .* 15"
                        (render "{{f|abbreviate:14:15}}" {:f "short text"}))))



(deftest filter-take
  (is (= "[:dog :cat :bird]"
         (render "{{seq-of-some-sort|take:3}}" {:seq-of-some-sort [:dog :cat :bird :bird :bird :is :the :word]}))))


(deftest filter-drop
  (is (= "[:bird :is :the :word]"
         (render "{{seq-of-some-sort|drop:4}}" {:seq-of-some-sort [:dog :cat :bird :bird :bird :is :the :word]}))))

(deftest filter-drop-formatted
  (is (= "bird is the word"
         (render "{{seq-of-some-sort|drop:4|join:\" \"}}" {:seq-of-some-sort ["dog" "cat" "bird" "bird" "bird" "is" "the" "word"]}))))

;; How do we handle nils ?
;; nils should return empty strings at the point of injection in a DTL library. - cma
(deftest filter-no-value
  (is (= "" (render "{{f|upper}}" {}))))

(deftest filter-currency-format
  (let [amount 123.45
        curr (java.text.NumberFormat/getCurrencyInstance (Locale/getDefault))
        curr-de (java.text.NumberFormat/getCurrencyInstance (java.util.Locale. "de"))
        curr-de-DE (java.text.NumberFormat/getCurrencyInstance (java.util.Locale. "de" "DE"))]
    (is (= (.format curr amount)
           (render "{{f|currency-format}}" {:f amount})))
    (is (= (.format curr-de amount) (render "{{f|currency-format:de}}" {:f amount})))
    (is (= (.format curr-de-DE amount) (render "{{f|currency-format:de:DE}}" {:f amount})))))

(deftest filter-number-format
  (let [number 123.04455
        numberformat "%.3f"
        locale (Locale/getDefault)
        locale-de (java.util.Locale. "de")]
    (is (= (String/format locale numberformat (into-array Object [number]))
           (render (str "{{f|number-format:" numberformat "}}") {:f number})))
    (is (= (String/format locale-de numberformat (into-array Object [number]))
           (render (str "{{f|number-format:" numberformat ":de}}") {:f number})))))

(deftest filter-date
  (let [date (java.util.Date.)
        date-inst (.toInstant date)
        firstofmarch (java.util.Date. 114 2 1)
        firstofmarch-inst (.toInstant firstofmarch)]
    (is (= "" (render "{{d|date:\"yyyy-MM-dd\"}}" {:d nil})))
    (is (= (.format (java.text.SimpleDateFormat. "yyyy-MM-dd HH:mm:ss") date)
           (render "{{f|date:\"yyyy-MM-dd HH:mm:ss\"}}" {:f date})))
    (is (= (.format (java.text.SimpleDateFormat. "yyyy-MM-dd HH:mm:ss") date)
           (render "{{f|date:\"yyyy-MM-dd HH:mm:ss\"}}" {:f (.toInstant date)})))
    (is (= (.format (java.text.SimpleDateFormat. "MMMM" (java.util.Locale. "fr")) firstofmarch)
           (render "{{f|date:\"MMMM\":fr}}" {:f firstofmarch})))
    (is (= "00:00" (render "{{d|date:shortTime:en_US}}" {:d firstofmarch})))
    ;; zh short-time format depends on the JDK's bundled CLDR data version:
    ;; older CLDR uses a 12-hour clock ("上午12:00"), newer CLDR uses 24-hour ("00:00").
    (is (contains? #{"00:00" "上午12:00"} (render "{{d|date:shortTime:zh}}" {:d firstofmarch})))
    (is (= "2014-03-01" (render "{{d|date:shortDate:en_US}}" {:d firstofmarch})))
    (is (= "2014/3/1" (render "{{d|date:shortDate:zh}}" {:d firstofmarch})))
    (is (= "2014-03-01 00:00" (render "{{d|date:shortDateTime:en_US}}" {:d firstofmarch})))
    (is (contains? #{"2014/3/1 00:00" "2014/3/1 上午12:00"} (render "{{d|date:shortDateTime:zh}}" {:d firstofmarch})))
    (is (contains? #{"2014年3月1日 00:00:00" "2014年3月1日 上午12:00:00"} (render "{{d|date:mediumDateTime:zh}}" {:d firstofmarch})))
    (is (= "2014年3月1日" (render "{{d|date:longDate:zh}}" {:d firstofmarch})))
    ;; en_US longDate month name varies by CLDR version: "Mar" (older) vs "March" (newer).
    (is (contains? #{"2014 Mar 1" "2014 March 1"} (render "{{d|date:longDate:en_US}}" {:d firstofmarch})))
    (is (= (.format (java.text.SimpleDateFormat. "yyyy-MM-dd HH:mm:ss") date)
           (render "{{f|date:\"yyyy-MM-dd HH:mm:ss\"}}" {:f date-inst})))
    (is (= (.format (java.text.SimpleDateFormat. "MMMM" (java.util.Locale. "fr")) firstofmarch)
           (render "{{f|date:\"MMMM\":fr}}" {:f firstofmarch-inst})))
    (is (= "00:00" (render "{{d|date:shortTime:en_US}}" {:d firstofmarch-inst})))
    (is (contains? #{"00:00" "上午12:00"} (render "{{d|date:shortTime:zh}}" {:d firstofmarch-inst})))
    (is (= "2014-03-01" (render "{{d|date:shortDate:en_US}}" {:d firstofmarch-inst})))
    (is (= "2014/3/1" (render "{{d|date:shortDate:zh}}" {:d firstofmarch-inst})))
    (is (= "2014-03-01 00:00" (render "{{d|date:shortDateTime:en_US}}" {:d firstofmarch-inst})))
    (is (contains? #{"2014/3/1 00:00" "2014/3/1 上午12:00"} (render "{{d|date:shortDateTime:zh}}" {:d firstofmarch-inst})))
    (is (contains? #{"2014年3月1日 00:00:00" "2014年3月1日 上午12:00:00"} (render "{{d|date:mediumDateTime:zh}}" {:d firstofmarch-inst})))
    (is (= "2014年3月1日" (render "{{d|date:longDate:zh}}" {:d firstofmarch-inst})))
    (is (contains? #{"2014 Mar 1" "2014 March 1"} (render "{{d|date:longDate:en_US}}" {:d firstofmarch-inst})))))

(deftest filter-hash-md5
  (is (= "acbd18db4cc2f85cedef654fccc4a4d8"
         (render "{{f|hash:\"md5\"}}" {:f "foo"}))))

(deftest filter-hash-sha512
  (is (= (str "f7fbba6e0636f890e56fbbf3283e524c6fa3204ae298382d624741d"
              "0dc6638326e282c41be5e4254d8820772c5518a2c5a8c0c7f7eda19"
              "594a7eb539453e1ed7")
         (render "{{f|hash:\"sha512\"}}" {:f "foo"}))))

(deftest filter-hash-leading-zero
  (are [expected algorithm s] (= expected (render "{{s|hash:@algorithm}}" {:s s :algorithm algorithm}))
    "02e74f10e0327ad868d138f2b4fdd6f0" "md5" "27"
    "0ade7c2cf97f75d009975f4d720d1fa6c19f4897" "sha" "9"
    "0b918943df0962bc7a1824c0555a389347b4febdc7cf9d1254406d80ce44e3f9" "sha256" "39"
    (str "09ee1a81249288b3f4db15eb47a53147d9700e93e0e26ac7"
         "3c28e7d4ee2dbe3f996b401ac3dd238b6f06b8e0cae2fc9e") "sha384" "14"
    (str "06df05371981a237d0ed11472fae7c94c9ac0eff1d05413516710d17b10a4fb6"
         "f4517bda4a695f02d0a73dd4db543b4653df28f5d09dab86f92ffb9b86d01e25") "sha512" "5"))

(deftest filter-hash-non-ascii
  (is (= "66ddcd97cfdeabb2f6fb8a999b4bc76f" (render "{{s|hash:md5}}" {:s "\u00e9"}))
      "it's the hash of the text in UTF-8"))

(deftest filter-hash-invalid-hash
  (is (thrown? Exception (render "{{f|hash:\"foo\"}}" {:f "foo"}))))

(deftest filter-join
  (is (= "1, 2, 3, 4"
         (render "{{sequence|join:\", \"}}" {:sequence [1 2 3 4]})))
  (is (= "1234"
         (render "{{sequence|join}}" {:sequence [1 2 3 4]}))))

(deftest filter-add
  (is (= "11" (render "{{add_me|add:2:3:4}}" {:add_me 2})))
  (is (= "hello" (render "{{h|add:e:l:l:o}}" {:h "h"})))
  (is (= "0" (render "{{paginate.page|add:-1}}" {:paginate {:page 1}}))))

(deftest filter-count
  (is (= "3" (render "{{f|count}}" {:f "foo"})))
  (is (= "4" (render "{{f|count}}" {:f [1 2 3 4]})))
  (is (= "0" (render "{{f|count}}" {:f []})))
  (is (= "0" (render "{{f|count}}" {}))))

(deftest emptiness
  (is (= "true" (render "{{xs|empty?}}" {:xs []})))
  (is (= "foo" (render "{% if xs|empty? %}foo{% endif %}" {:xs []})))
  (is (= "" (render "{% if xs|not-empty %}foo{% endif %}" {:xs []})))
  (is (= "foo" (render "{% if xs|not-empty %}foo{% endif %}" {:xs [1 2]}))))

;; switched commas + doublequotes for colons
;; TODO - maybe remain consistent with django's only 1 argument allowed.
;; I like being able to accept multiple arguments.
;; Alternatively, we could have curried filters and just chain
;; it into a val and apply it Haskell-style.
;; I think that could surprise users. (which is bad)
(deftest filter-pluralize
  (is (= "s" (render "{{f|pluralize}}" {:f []})))
  (is (= "" (render "{{f|pluralize}}" {:f [1]})))
  (is (= "s" (render "{{f|pluralize}}" {:f [1 2 3]})))

  (is (= "ies" (render "{{f|pluralize:\"ies\"}}" {:f []})))
  (is (= "" (render "{{f|pluralize:\"ies\"}}" {:f [1]})))
  (is (= "ies" (render "{{f|pluralize:\"ies\"}}" {:f [1 2 3]})))

  (is (= "ies" (render "{{f|pluralize:y:ies}}" {:f []})))
  (is (= "y" (render "{{f|pluralize:y:ies}}" {:f [1]})))
  (is (= "ies" (render "{{f|pluralize:y:ies}}" {:f [1 2 3]})))

  (is (= "s" (render "{{f|pluralize}}" {:f 0})))
  (is (= "" (render "{{f|pluralize}}" {:f 1})))
  (is (= "s" (render "{{f|pluralize}}" {:f 3})))

  (is (= "ies" (render "{{f|pluralize:\"ies\"}}" {:f 0})))
  (is (= "" (render "{{f|pluralize:\"ies\"}}" {:f 1})))
  (is (= "ies" (render "{{f|pluralize:\"ies\"}}" {:f 3})))

  (is (= "ies" (render "{{f|pluralize:y:ies}}" {:f 0})))
  (is (= "y" (render "{{f|pluralize:y:ies}}" {:f 1})))
  (is (= "ies" (render "{{f|pluralize:y:ies}}" {:f 3}))))

;; to-json is simply json here
(deftest filter-to-json
  (is (= "1" (render "{{f|json}}" {:f 1})))
  (is (= "[1]" (render "{{f|json}}" {:f [1]})))
  (is (= {"dan" "awesome", "foo" 27}
         (-> ^String (render "{{f|json}}" {:f {:foo 27 :dan "awesome"}})
             (.replaceAll "&quot;" "\"")
             parse-string)))
  (is (= {"dan" "awesome", "foo" 27}
         (parse-string (render "{{f|json|safe}}" {:f {:foo 27 :dan "awesome"}}))))
  ;; safe only works at the end
  #_(is (= "{\"foo\":27,\"dan\":\"awesome\"}"
           (render "{{f|safe|json}}" {:f {:foo 27 :dan "awesome"}})))
  ;; Do we really want to nil-pun the empty map?
  ;; Is that going to surprise the user?
  (is (= "null" (render "{{f|json}}" {}))))

;; TODO
(deftest filter-chaining
  (is (= "ACBD18DB4CC2F85CEDEF654FCCC4A4D8"
         (render "{{f|hash:\"md5\"|upper}}" {:f "foo"}))))

(deftest filter-add-2
  (testing "Adds numbers"
    (is (= "40"
           (render "{{seed|add:1:2:3}}" {:seed 34})))
    (is (= "37.5"
           (render "{{seed|add:1.1:-2:3.9}}" {:seed 34.5}))))
  (testing "Concat strings if not a number"
    (is (= "foo123"
           (render "{{seed|add:1:2:3}}" {:seed "foo"})))))

(deftest filter-round
  (is (= "3"
         (render "{{foo|round}}" {:foo 3.33333}))))

(deftest filter-last
  (is (= "4" (render "{{x|last}}" {:x [1 2 3 4]})))
  (is (= "4" (render "{{x|last}}" {:x '(1 2 3 4)})))
  (is (= "" (render "{{x|last}}" {:x []})))
  (is (= "" (render "{{x|last}}" {:x '()})))
  (is (= "none" (render "{{x|drop:2|last|default:none}}" {:x [1 2]}))))

(deftest filter-drop-last
  (is (= "[:dog :cat :bird :bird]"
         (render "{{seq-of-some-sort|drop-last:4}}" {:seq-of-some-sort [:dog :cat :bird :bird :bird :is :the :word]}))))

(deftest filter-replace
  (is (= "Float posuere erat a ante venenatis ..."
         (render "{{foo|replace:Integer:Float}}" {:foo "Integer posuere erat a ante venenatis ..."})))
  (is (= "bar bar test bar ..."
         (render "{{foo|replace:foo:bar}}" {:foo "foo foo test foo ..."}))))

(deftest filter-add-3
  (is (= "5.1"
         (render "{{foo|add:2.1}}" {:foo 3})))
  (is (= "4.66"
         (render "{{foo|add:2:0.33:-1}}" {:foo 3.33})))
  (is (= "5"
         (render "{{foo|add:2}}" {:foo 3}))))

(deftest filter-multiply
  (is (= "6"
         (render "{{foo|multiply:2}}" {:foo 3})))
  (is (= "9.99"
         (render "{{foo|multiply:3}}" {:foo 3.33})))
  (is (= "1.5"
         (render "{{foo|multiply:0.5}}" {:foo 3})))
  (is (thrown? Exception (render "{{foo|multiply:0.5}}" {:foo "bar"}))))

(deftest filter-divide
  (is (= "1.5"
         (render "{{foo|divide:2}}" {:foo 3})))
  (is (= "1.11"
         (render "{{foo|divide:3}}" {:foo 3.33})))
  (is (= "5"
         (render "{{foo|divide:2}}" {:foo 10})))
  (is (thrown? Exception (render "{{foo|divide:foo}}" {:foo 1})))
  (is (thrown? Exception (render "{{foo|divide:0}}" {:foo 1}))))

(deftest filter-between
  (is (= "true"
         (render "{% if foo|between?:2:4 %}true{% else %}false{% endif %}" {:foo 3})))
  (is (= "true"
         (render "{% if foo|between?:4:2 %}true{% else %}false{% endif %}" {:foo 3})))
  (is (= "false"
         (render "{% if foo|between?:2:4 %}true{% else %}false{% endif %}" {:foo 4.33})))
  (is (= "false"
         (render "{% if foo|between?:4:2 %}true{% else %}false{% endif %}" {:foo 4.33})))
  (is (= "true"
         (render "{% if foo|between?:@min:@max %}true{% else %}false{% endif %}" {:foo 20.1, :min 5.99, :max 100.5})))
  (is (= "true"
         (render "{% if foo|between?:@min:@max %}true{% else %}false{% endif %}" {:foo 5.99, :min 5.99, :max 100.5})))
  (is (= "true"
         (render "{% if foo|between?:@min:@max %}true{% else %}false{% endif %}" {:foo 100.5, :min 5.99, :max 100.5})))
  (is (= "false"
         (render "{% if foo|between?:@min:@max %}true{% else %}false{% endif %}" {:foo 5.98, :min 5.99, :max 100.5})))
  (is (thrown? Exception (render "{{foo|between?:2:4}}" {:foo "throw me"}))))

(deftest test-escaping
  (is (= "<tag>&lt;foo bar=&quot;baz&quot;&gt;\\&gt;</tag>"
         (render "<tag>{{f}}</tag>" {:f "<foo bar=\"baz\">\\>"})))
  ;; Escapes the same chars as django's escape
  (is (= "&amp;&quot;&#39;&lt;&gt;"
         (render "{{f}}" {:f "&\"'<>"})))
  ;; Escapes content that is supposed to be URL encoded
  (is (= "clojure+url"
         (render "{{f|urlescape}}" {:f "clojure url"}))))

;; Safe only works at the end.
;; Don't think it should work anywhere else :-) - cbp (agreed, - cma)
(deftest test-safe-filter
  (is (= "&lt;foo&gt;"
         (render "{{f}}" {:f "<foo>"})))
  (is (= "<foo>"
         (render "{{f|safe}}" {:f "<foo>"})))
  (is (= "<FOO>"
         (render "{{f|upper|safe}}" {:f "<foo>"}))))

;; test @-syntax for dereferencing context map in filter arguments
(deftest test-deref-filter-arg
  (is (= " Sean "                                           ;; note center filter expects String for width!
         (render "{{name|center:@width}}" {:name "Sean" :width "6"})))
  (is (= "4"                                                ;; ensure we can substitute a data structure
         (render "{{name|default:@v|count}}" {:v [1 2 3 4]})))
  (is (= "@"                                                ;; literal @ is not dereferenced
         (render "{{name|default:@}}" {:name nil})))
  (is (= "@foo"                                             ;; literal @foo used when no context map match
         (render "{{name|default:@foo}}" {:name nil})))
  (is (= "quux"                                             ;; test nested lookup
         (render "{{name|default:@foo.bar.baz}}" {:name nil :foo {:bar {:baz "quux"}}})))
  (testing "string keys"
    (is (= "quux" (render "{{name|default:@foo.bar}}" {"foo" {"bar" "quux"}})))
    (is (= "quux" (render "{{name|default:@foo.bar}}" {:foo {"bar" "quux"}}))))
  (testing "nil isn't the same as a missing value"
    (is (= "" (render "{{name|default:@foo}}" {:foo nil})))
    (are [context-map] (= "" (render "{{name|default:@foo.bar}}" context-map))
      {:foo {:bar nil}}
      {:foo {"bar" nil}}
      {"foo" {:bar nil}}
      {"foo" {"bar" nil}}
      {"foo" (sorted-map "bar" nil)})
    (are [context-map] (= "@foo.bar" (render "{{name|default:@foo.bar}}" context-map))
      {:foo nil}
      {"foo" nil}
      {"foo" {"baz" nil}}
      {"foo" (sorted-map "baz" nil)}))
  (testing "only dots is a literal too"
    (are [arg] (= arg (render (str "{{name|default:" arg "}}") {}))
      "@."
      "@.."
      "@...")))

(deftest sorted-map-lookup
  (testing "the keys are compared, so a keyword can't be looked up in a map with strings"
    (are [expected s context-map] (= expected (render s context-map))
      "1"    "{{m.a}}"               {:m (sorted-map "a" 1)}
      "1"    "{{m.a/b}}"             {:m (sorted-map "a/b" 1)}
      "2"    "{{m.a.b}}"             {:m (sorted-map "a" (sorted-map "b" 2))}
      "1"    "{{m.0}}"               {:m (sorted-map 0 1)}
      "1"    "{{m.a}}"               {:m (sorted-map-by #(compare (name %1) (name %2)) "a" 1)}
      "1"    "{{m.a}}"               {:m (java.util.TreeMap. {"a" 1})}
      "b"    "{{m.b|default:b}}"     {:m (sorted-map :a 1)}
      "b"    "{{m.b|default:b}}"     {:m (sorted-map "a" 1)}
      "b"    "{{m.b|default:b}}"     {:m (sorted-map 0 1)}
      "b"    "{{m.0|default:b}}"     {:m (sorted-map :a 1)}
      "b"    "{{m.b|default:b}}"     {:m (sorted-set "b")}
      "b"    "{{b|default:b}}"       (sorted-map :a 1)
      "1"    "{{b|default:@m.a}}"    {:m (sorted-map "a" 1)}
      "@m.b" "{{b|default:@m.b}}"    {:m (sorted-map :a 1)}
      "@b"   "{{b|default:@b}}"      (sorted-map :a 1)
      "3"    "{% sum m.a m.b %}"     {:m (sorted-map "a" 1 "b" 2)}
      "no"   "{% if m.b %}yes{% else %}no{% endif %}" {:m (sorted-map :a 1)}))
  (testing "other errors aren't hidden"
    (is (thrown? ClassCastException
                 (render "{{m.a}}" {:m (reify clojure.lang.ILookup
                                         (valAt [_ k] (throw (ClassCastException. (str k))))
                                         (valAt [_ k _] (throw (ClassCastException. (str k)))))})))))

(deftest sorted-context-map
  (testing "tags add keywords to it, next to the strings"
    (are [expected s] (= expected (render s (sorted-map "a" "<" "xs" [1 2] "m" (sorted-map "b" 3))))
      "&lt;"      "{{a}}"
      "&lt;"      "{{c|default:@a}}"
      "<"         "{% safe %}{{a}}{% endsafe %}"
      "1/2 2/2 "  "{% for x in xs %}{{x}}/{{forloop.length}} {% endfor %}"
      "&lt;"      "{% with c=a %}{{c}}{% endwith %}"
      "34"        "{% with m.c=4 %}{{m.b}}{{m.c}}{% endwith %}"
      "yes"       "{% if a = \"<\" %}yes{% endif %}")))

(deftest names-that-are-string-keys-too
  (testing "nil isn't the value from outside of the tag"
    (are [expected s context-map] (= expected (render s context-map))
      "[1][][3]" "{% for x in xs %}[{{x}}]{% endfor %}"      {"xs" [1 nil 3] "x" "outer"}
      "[a=]"     "{% for k,v in m %}[{{k}}={{v}}]{% endfor %}" {"m" {"a" nil} "v" "outer"}
      "[1,]"     "{% for x,y in xs %}[{{x}},{{y}}]{% endfor %}" {"xs" [[1]] "y" "outer"}
      "[]"       "{% with x=nope %}[{{x}}]{% endwith %}"     {"x" "outer"}
      "[]"       "{% with m.x=nope %}[{{m.x}}]{% endwith %}" {"m" {"x" "outer"}}))
  (testing "a name with a dot only sets one of the values"
    (are [expected s context-map] (= expected (render s context-map))
      "1 2" "{% with m.a=1 %}{{m.a}} {{m.b}}{% endwith %}"      {"m" {"b" 2}}
      "1 2" "{% with m.a.b=1 %}{{m.a.b}} {{m.a.c}}{% endwith %}" {"m" {"a" {"c" 2}}}
      "1 2" "{% for m.a in xs %}{{m.a}} {{m.b}}{% endfor %}"    {"m" {"b" 2} "xs" [1]}
      "1 2" "{% with xs.0=1 %}{{xs.0}} {{xs.1}}{% endwith %}"   {"xs" [0 2]}))
  (testing "nil in a loop that's inside of another one with the same name"
    (is (= "(1[][2])" (render "{% for x in xs %}({{x}}{% for x in ys %}[{{x}}]{% endfor %}){% endfor %}"
                              {"xs" [1] "ys" [nil 2] "x" "outer"}))))
  (testing "a custom tag gets the same value for the string"
    (add-tag! :string-keys (fn [ks context-map] (pr-str (map #(get-in context-map (string/split % #"/")) ks))))
    (try
      (are [expected s] (= expected (render s {"x" "outer" "xs" [1 nil] "m" {"a" 0 "b" 2}}))
        "(\"5\")"   "{% with x=\"5\" %}{% string-keys x %}{% endwith %}"
        "(1)(nil)"  "{% for x in xs %}{% string-keys x %}{% endfor %}"
        "(\"5\" 2)" "{% with m.a=\"5\" %}{% string-keys m/a m/b %}{% endwith %}"
        "(nil 2)"   "{% with m.a=nope %}{% string-keys m/a m/b %}{% endwith %}")
      (finally (remove-tag! :string-keys)))))

(deftest numbers-in-names
  (testing "an index works for any list, not only for vectors"
    (doseq [->list [vec
                    #(apply list %)
                    #(map identity %)
                    #(java.util.ArrayList. ^java.util.Collection %)
                    #(java.util.LinkedList. ^java.util.Collection %)
                    #(into-array Object %)]]
      (are [expected s] (= expected (render s {:xs (->list [1 (->list [2 3]) {:a 4} nil])}))
        "1"     "{{xs.0}}"
        "2"     "{{xs.01.00}}"
        "2"     "{{xs.1.0}}"
        "4"     "{{xs.2.a}}"
        "23"    "{% for x in xs.1 %}{{x}}{% endfor %}"
        "yes"   "{% if xs.0 = 1 %}yes{% endif %}"
        "3"     "{% sum xs.0 xs.1.0 %}"
        "1"     "{{y|default:@xs.0}}"
        ""      "{{y|default:@xs.3}}"
        "@xs.4" "{{y|default:@xs.4}}"
        ""      "{{xs.4}}"
        ""      "{{xs.99999999999}}")))
  (testing "a key can be a keyword or a string, the same as for other names"
    (are [expected s m] (= expected (render s {:m m}))
      "a"    "{{m.1}}"                    {1 "a"}
      "a"    "{{m.1}}"                    {:1 "a"}
      "a"    "{{m.1}}"                    {"1" "a"}
      "a"    "{{m.1}}"                    (sorted-map "1" "a")
      "a"    "{{m.1}}"                    (java-map "1" "a")
      "a"    "{{m.1}}"                    (java-map 1 "a")
      "a"    "{{m.1}}"                    (java-map (int 1) "a")
      "a"    "{{m.1}}"                    (java.util.TreeMap. ^java.util.Map (java-map (int 1) "a"))
      "a"    "{{m.2024.06.x}}"            {:2024 {:06 {:x "a"}}}
      "a"    "{{m.2024.06.x}}"            {"2024" {"06" {"x" "a"}}}
      "a"    "{{m.99999999999999999999}}" {"99999999999999999999" "a"}
      "a"    "{{m.007.x}}"                {"007" {"x" "a"} 7 {:x "b"}}
      "b"    "{{m.007.x}}"                {7 {:x "b"}}
      "a"    "{{m.1}}"                    {1 "a" :1 "b" "1" "c"}
      "b"    "{{m.1}}"                    {:1 "b" "1" "c"}
      ""     "{{y|default:@m.1}}"         {"1" nil}
      "@m.1" "{{y|default:@m.1}}"         {"2" nil}))
  (testing "with only sets one of the values"
    (doseq [m [{5 2 6 3} {:5 2 :6 3} {"5" 2 "6" 3}
               (sorted-map 5 2 6 3) (sorted-map :5 2 :6 3) (sorted-map "5" 2 "6" 3)]]
      (is (= "1 3" (render "{% with m.5=1 %}{{m.5}} {{m.6}}{% endwith %}" {:m m}))))
    (doseq [xs [[1 2] '(1 2) (map inc [0 1]) (java.util.ArrayList. [1 2]) (int-array [1 2])]]
      (is (= "5 2" (render "{% with xs.0=5 %}{{xs.0}} {{xs.1}}{% endwith %}" {:xs xs})))
      (is (= "1 5" (render "{% with xs.01=5 %}{{xs.0}} {{xs.1}}{% endwith %}" {:xs xs}))))
    (is (= "5 2" (render "{% with m.01=5 %}{{m.01}} {{m.02}}{% endwith %}" {:m {"01" 1 "02" 2}})))
    (testing "and 01 is the same as 1 if there's no key like that"
      (are [expected m] (= expected (render "{% with m.01=5 %}{{m.01}} {{m.1}}{% endwith %}" {:m m}))
        "5 5" nil
        "5 5" {1 2}
        "5 5" {:1 2}
        "5 5" (sorted-map "1" 2)
        "5 2" {1 2 "01" 3}
        "5 2" {1 2 :01 3}
        "5 2" (sorted-map :1 2 :01 3)))
    (testing "and there's only one value for the key"
      (is (= "[5 1]" (render "{% with m.5=\"1\" %}{% for k,v in m %}[{{k}} {{v}}]{% endfor %}{% endwith %}" {:m {5 2}})))
      (add-tag! :values (fn [_ context-map] (pr-str (distinct (vals (:m context-map))))))
      (try
        (are [m] (= "(\"1\")" (render "{% with m.5=\"1\" %}{% values %}{% endwith %}" {:m m}))
          {5 2}
          {:5 2}
          {"5" 2})
        (are [m] (= "(\"1\")" (render "{% with m.05=\"1\" %}{% values %}{% endwith %}" {:m m}))
          {5 2}
          {:5 2}
          {:05 2}
          {"05" 2})
        (finally (remove-tag! :values)))))
  (testing "a sorted map stays in order, unless the key can't be compared with the others"
    (let [numbers (range 1 13)]
      (are [expected m] (= expected (render "{% with m.3=0 %}{% for k,v in m %}{{k}} {% endfor %}{% endwith %}" {:m m}))
        "1 2 3 4 5 6 7 8 9 10 11 12 " (into (sorted-map) (zipmap numbers numbers))
        "12 11 10 9 8 7 6 5 4 3 2 1 " (into (sorted-map-by >) (zipmap numbers numbers)))
      (is (= "0 12" (render "{% with m.a=0 %}{{m.a}} {{m.12}}{% endwith %}" {:m (into (sorted-map) (zipmap numbers numbers))}))))))

(deftest java-maps
  (testing "a loop over a map"
    (are [expected s] (= expected (render s {:m (java-map "b" 2 "c" 3 "a" 1)}))
      "b2 c3 a1 " "{% for k,v in m %}{{k}}{{v}} {% endfor %}"
      "b2 c3 a1 " "{% for e in m %}{{e.0}}{{e.1}} {% endfor %}"
      "b2 c3 a1 " "{% for k,v,z in m %}{{k}}{{v}}{{z}} {% endfor %}"
      "a1 b2 c3 " "{% for k,v in m|sort %}{{k}}{{v}} {% endfor %}"
      "c3 b2 a1 " "{% for k,v in m|sort-reversed %}{{k}}{{v}} {% endfor %}"
      "a1 b2 c3 " "{% for k,v in m|sort-by:0 %}{{k}}{{v}} {% endfor %}"
      "c3 b2 "    "{% for k,v in m|sort-by-reversed:1|take:2 %}{{k}}{{v}} {% endfor %}"
      "b c "      "{% for k,v in m %}{% if forloop.previous %}{{forloop.previous.k}} {% endif %}{% endfor %}"
      "b2"        "{% with e=m|first %}{{e.0}}{{e.1}}{{e.2}}{% endwith %}"
      "a1"        "{{m|last|get:0}}{{m|last|get:1}}"))
  (testing "with sets a value in a map"
    (let [m (java-map "x" 1 "y" (java-map "z" 2))]
      (are [expected s] (= expected (render s {:m m}))
        "5 2" "{% with m.x=5 %}{{m.x}} {{m.y.z}}{% endwith %}"
        "1 5" "{% with m.y.z=5 %}{{m.x}} {{m.y.z}}{% endwith %}"
        "1 5" "{% with m.w=5 %}{{m.x}} {{m.w}}{% endwith %}")
      (is (= (java-map "x" 1 "y" (java-map "z" 2)) m) "but not in the original"))
    (testing "and it's still the same key that's used for a number"
      (is (= "a a" (render "{{m.0}} {% with m.x=1 %}{{m.0}}{% endwith %}" {:m (java-map "0" "c" :0 "b" (int 0) "a")})))))
  (testing "the context map"
    (are [expected s] (= expected
                         (render s (java-map "a" 1 "xs" [1 2] "s" "<b>"))
                         (render s (java-map :a 1 :xs [1 2] :s "<b>")))
      "1"     "{{a}}"
      "11 21" "{% for x in xs %}{{x}}{{a}}{% if not forloop.last %} {% endif %}{% endfor %}"
      "1 1"   "{% with b=a %}{{a}} {{b}}{% endwith %}"
      "5"     "{% with a=5 %}{{a}}{% endwith %}"
      "<b>"   "{% safe %}{{s}}{% endsafe %}"
      "1"     "{{y|default:@a}}")
    (is (= "1 2" (render-files {"main.txt" "{% include \"part.txt\" with b=2 %}"
                                "part.txt" "{{a}} {{b}}"}
                               (java-map "a" 1))))))

(deftest filter-numbers-from-the-context-map
  (are [expected s] (= expected
                       (render s {:n 2 :xs [1 2] :name "Sean" :width 6 :digits 123})
                       (render s {:n "2" :xs [1 2] :name "Sean" :width "6" :digits "123"}))
    "true"   "{{xs|length-is:@n}}"
    "true"   "{{xs|count-is:@n}}"
    "false"  "{{name|length-is:@n}}"
    "false"  "{{name|count-is:@n}}"
    "2"      "{{digits|get-digit:@n}}"
    " Sean " "{{name|center:@width}}"
    "(2 3 4 5)" "{{width|range:@n}}"
    "13"     "{{digits|remove:@n}}"
    "1n3"    "{{digits|replace:@n:n}}"
    "163"    "{{digits|replace:2:@width}}"
    "yes"    "{% if xs|length-is:@n %}yes{% endif %}"))

(deftest filters-with-lazy-lists
  (testing "only the items that are needed are realized"
    (are [expected s] (= expected (render s {:xs (concat [3 1 2] (lazy-seq (throw (Exception. "not needed"))))}))
      "[3 1]" "{{xs|take:2}}"
      "3-1"   "{{xs|take:2|join:-}}"
      "31"    "{% for x in xs|take:2 %}{{x}}{% endfor %}"
      "3"     "{{xs|first}}"))
  (testing "the error for the wrong type has the value"
    (are [msg s] (thrown-with-msg? Exception msg (render s {:x 5 :y "abc"}))
      #"Expected '5' to be a collection of some sort" "{{x|first}}"
      #"Expected 'abc' to be a number"                "{{y|double-format}}")))

(deftest filter-get-tests
  (is (= "bar"
         (render "{{data|get:\"foo\"}}" {:data {"foo" "bar" "baz" "quux"}})))
  (is (= "quux"
         (render "{{data|get:\"baz\"}}" {:data {"foo" "bar" "baz" "quux"}})))
  (is (= ""
         (render "{{data|get:\"nonexistent\"}}" {:data {"foo" "bar" "baz" "quux"}})))
  (is (= "default-value"
         (render "{{data|get:\"nonexistent\":\"default-value\"}}" {:data {"foo" "bar" "baz" "quux"}})))
  (is (= "2"
         (render "{{my-map|get:@key}}" {:my-map {:a 1 :b 2} :key :b})))
  (let [data {:x {"a" 1 "b" 2} :ys ["a" "b"]}]
    (is (= "12"
           (render "{% for y in ys %}{{x|get:@y}}{% endfor %}" data)))))

(deftest get-with-any-key
  (are [expected s] (= expected (render s {:k   {:a 1 :p.q/n 2 :nothing nil}
                                          :s   {"a" 1 "p.q/n" 2 "nothing" nil}
                                          :h   (java.util.HashMap. {"a" 1 "p.q/n" 2 "nothing" nil})
                                          :t   (sorted-map :a 1 :p.q/n 2 :nothing nil)
                                          :col :a :col-name "a"}))
    "1111" "{{k|get:a}}{{s|get:a}}{{h|get:a}}{{t|get:a}}"
    "1111" "{{k|get:@col}}{{s|get:@col}}{{h|get:@col}}{{t|get:@col}}"
    "1111" "{{k|get:@col-name}}{{s|get:@col-name}}{{h|get:@col-name}}{{t|get:@col-name}}"
    "2222" "{{k|get:p.q/n}}{{s|get:p.q/n}}{{h|get:p.q/n}}{{t|get:p.q/n}}"
    "1111" "{{k|get:a:x}}{{s|get:a:x}}{{h|get:a:x}}{{t|get:a:x}}"
    "xxxx" "{{k|get:zz:x}}{{s|get:zz:x}}{{h|get:zz:x}}{{t|get:zz:x}}"
    ""     "{{k|get:zz}}{{s|get:zz}}{{h|get:zz}}{{t|get:zz}}"
    ;; nil is a value too
    ""     "{{k|get:nothing:x}}{{s|get:nothing:x}}{{h|get:nothing:x}}{{t|get:nothing:x}}")
  (testing "an index"
    (are [xs] (= "b b b x" (render "{{xs|get:1}} {{xs|get:@i}} {{xs|get:1:x}} {{xs|get:5:x}}" {:xs xs :i 1}))
      ["a" "b"]
      '("a" "b")
      (map str "ab")
      "ab"
      (java.util.ArrayList. ["a" "b"]))
    (are [xs i] (= "x" (render "{{xs|get:@i:x}}" {:xs xs :i i}))
      '("a" "b") -1
      '("a" "b") -99999999999
      ["a" "b"]  -1
      {1 "a"}    -1))
  (testing "a number in a map"
    (are [m] (= "a a x" (render "{{m|get:1}} {{m|get:@i}} {{m|get:2:x}}" {:m m :i 1}))
      {1 "a"}
      (java-map (int 1) "a")
      {:1 "a"}
      {"1" "a"}))
  (testing "the key as it is comes first"
    (is (= "s k" (render "{{m|get:a}} {{m|get:@k}}" {:m {"a" "s" :a "k"} :k :a})))
    (is (= "1" (render "{{m|get:a:@default}}" {:m {"a" 1 :a 2} :default 1})) "even if it's the same as the default"))
  (testing "a table"
    (is (= "1,2;3,;"
           (render "{% for row in rows %}{{row|get:@cols.0}},{{row|get:@cols.1}};{% endfor %}"
                   {:cols ["a" "b"] :rows [{:a 1 :b 2} {:a 3}]})
           (render "{% for row in rows %}{{row|get:@cols.0}},{{row|get:@cols.1}};{% endfor %}"
                   {:cols [:a :b] :rows [{"a" 1 "b" 2} {"a" 3}]})))))

(deftest custom-resource-path-setting
  (is (nil? *custom-resource-path*))
  (do
    (set-resource-path! "/some/path")
    (is (= "file:////some/path/" *custom-resource-path*)))
  (do (set-resource-path! "/any/other/path/")
      (is (= "file:////any/other/path/" *custom-resource-path*)))
  (do (set-resource-path! "file:////any/other/path/")
    (is (= "file:////any/other/path/" *custom-resource-path*)))
  (set-resource-path! nil)
  (is (nil? *custom-resource-path*)))

(deftest custom-resource-path-setting-url
  (set-resource-path! (clojure.java.io/resource "templates/inheritance"))
  (is (string? *custom-resource-path*))
  (is (= (fix-line-sep "Hello, World!\n") (render-file "foo.html" {:name "World"})))
  (set-resource-path! nil))

(deftest template-reloading
  (doseq [dir-name ["templates" "my templates" "a+b" "a%20b" "c#"]]
    (testing (str "in the directory " dir-name)
      (with-files {}
        (fn [{:keys [custom-resource-path]}]
          (let [file (io/file (io/as-file custom-resource-path) dir-name "main.txt")
                opts {:custom-resource-path (io/as-url (.getParentFile file))
                      :cache                true}
                save (fn [content time]
                       (spit file content)
                       (.setLastModified file time))]
            (io/make-parents file)
            (save "old" 1000000000000)
            (is (= ["old" "old" "old"]
                   (vec (repeatedly 3 #(render-file "main.txt" {} opts)))))
            (save "new" 1100000000000)
            (is (= "new" (render-file "main.txt" {} opts)))))))))

(deftest resource-paths-with-special-characters
  (testing "# and ? aren't the end of the path"
    (with-files {"c#.txt" "1"}
      (fn [opts]
        (is (= "1" (render-file "c#.txt" {} opts)))))
    (with-files {}
      (fn [{:keys [custom-resource-path]}]
        (let [dir (io/file (io/as-file custom-resource-path) "c#")]
          (io/make-parents (io/file dir "main.txt"))
          (spit (io/file dir "main.txt") "1")
          (is (= "1" (render-file "main.txt" {} {:custom-resource-path (.getPath dir)}))))))
    (binding [*custom-resource-path* "file:///templates/"]
      (is (= "file:/templates/what%3F%23.txt" (str (resource-path "what?#.txt")))))))

(deftest safe-filter
  (add-filter! :foo (fn [^String x] [:safe (.toUpperCase x)]))
  (is
    (= "<DIV>I'M SAFE</DIV>"
       (render "{{x|foo}}" {:x "<div>I'm safe</div>"})))
  (add-filter! :bar #(.toUpperCase ^String %))
  (is
    (= "&lt;DIV&gt;I&#39;M NOT SAFE&lt;/DIV&gt;"
       (render "{{x|bar}}" {:x "<div>I'm not safe</div>"}))))

(deftest remove-filter
  (testing "we can add and remove a filter"
    (add-filter! :temp (fn [x] (str "TEMP_" (clojure.string/upper-case x))))
    (is (= "TEMP_FOO_BAR" (render "{{x|temp}}" {:x "foo_bar"})))
    (remove-filter! :temp)
    (is (thrown? Exception (render "{{x|temp}}" {:x "foo_bar"})))))

(deftest linebreaks-test
  (testing "single newlines become <br />, double newlines become <p>"
    (is (= "<p><br />bar<br />baz</p>"
           (render "{{foo|linebreaks|safe}}" {:foo "\nbar\nbaz"})))))

(deftest linebreaks-br-test
  (testing "works like linebreaks, but no <p> tags"
    (is (= "<br />bar<br />baz"
           (render "{{foo|linebreaks-br|safe}}" {:foo "\nbar\nbaz"})))))

(deftest linebreaks-in-text-from-a-form
  (testing "browsers send \\r\\n"
    (is (= "<p>foo</p><p>bar<br />baz</p>"
           (render "{{x|linebreaks|safe}}" {:x "foo\r\n\r\nbar\r\nbaz"})))
    (is (= "foo<br /><br />bar"
           (render "{{x|linebreaks-br|safe}}" {:x "foo\r\n\r\nbar"})))))

(deftest linebreaks-escape-input
  (let [x "<b>\n&"]
    (is (= "<p>&lt;b&gt;<br />&amp;</p>" (render "{{x|linebreaks|safe}}" {:x x})))
    (is (= "&lt;b&gt;<br />&amp;" (render "{{x|linebreaks-br|safe}}" {:x x})))
    (is (= "&lt;b&gt;<br />&amp;" (render "{% safe %}{{x|linebreaks-br}}{% endsafe %}" {:x x})))
    (testing "safe isn't needed after the filter"
      (is (= "<p>&lt;b&gt;<br />&amp;</p>" (render "{{x|linebreaks}}" {:x x})))
      (is (= "&lt;b&gt;<br />&amp;" (render "{{x|linebreaks-br}}" {:x x})))
      (is (= "<p><b><br />&</p>" (render "{{x|safe|linebreaks}}" {:x x})))
      (is (= "<p>&lt;b&gt;<br />&amp;</p>"
             (render "{% with y=x|linebreaks %}{{y}}{% endwith %}" {:x x}))))
    (testing "input marked as safe is left alone"
      (is (= "<p><b><br />&</p>" (render "{{x|safe|linebreaks|safe}}" {:x x})))
      (is (= "<b><br />&" (render "{{x|safe|linebreaks-br|safe}}" {:x x}))))
    (testing "output can still be passed to string filters"
      (is (= "&lt;b&gt;<hr />&amp;" (render "{{x|linebreaks-br|replace:br:hr|safe}}" {:x x}))))
    (testing "other filters drop the safe marker"
      (is (= "&lt;B&gt;" (render "{{x|safe|upper}}" {:x "<b>"})))
      (is (= "&amp;lt;b&amp;gt;&lt;hr /&gt;&amp;amp;"
             (render "{{x|linebreaks-br|replace:br:hr}}" {:x x}))))
    (testing "escaping turned off"
      (is (= "<b><br />&" (without-escaping (render "{{x|linebreaks-br|safe}}" {:x x})))))))

(deftest linenumbers-test
  (testing "displays text with line numbers"
    (is (= "1. foo\n2. bar\n3. baz"
           (render "{{foo|linenumbers}}" {:foo "foo\nbar\nbaz"})))))

(deftest lower-test
  (testing "converts words to lower case"
    (is (= "foobar" (render "{{foo|lower}}" {:foo "FOOBaR"})))
    (is (= "foobar" (render "{{foo|lower}}" {:foo "foobar"})))))

(deftest literals-test
  (testing "converts words to lower case"
    (is (= "foobar" (render "{{\"FOObar\"|lower}}" {}))))
  (testing "numbers"
    (are [expected template] (= expected (render template {}))
      "5"       "{{5}}"
      "5.5"     "{{5.5}}"
      ".5"      "{{.5}}"
      "-5"      "{{ -5 }}"
      "6.5"     "{{5.5|add:1}}"
      "-4"      "{{ -5|add:1 }}"
      "1.5 -2"  "{% with x=1.5 y=-2 %}{{x}} {{y}}{% endwith %}"
      "2.5"     "{% firstof x 2.5 %}"))
  (testing "names with numbers in them"
    (is (= "123" (render "{{5a}}{{a.5}}{{1/a}}" {:5a 1, :a {5 2}, :1/a 3})))))

(deftest number-format-test
  (testing "formats the number with default locale"
    (let [locale-number (String/format (Locale/getDefault) "%.3f"
                                       (into-array Object [123.045]))]
      (is (= locale-number (render "{{amount|number-format:%.3f}}" {:amount 123.04455})))
      (is (= locale-number (render "{{amount|number-format:%.3f}}" {:amount 123.045})))))
  (testing "formats the number with specified locale"
    (is (= "123,045" (render "{{amount|number-format:%.3f:de}}" {:amount 123.04455})))))

(deftest default-if-empty-test
  (testing "default when empty behavior"
    (is (= "yogthos" (render "{{name|default-if-empty:\"I <3 ponies\"}}" {:name "yogthos"})))
    (is (= "I &lt;3 ponies" (render "{{name|default-if-empty:\"I <3 ponies\"}}" {:name nil})))
    (is (= "I &lt;3 ponies" (render "{{name|default-if-empty:\"I <3 ponies\"}}" {:name []})))
    (is (= "I &lt;3 ponies" (render "{{name|default-if-empty:\"I <3 ponies\"}}" {})))))

(deftest turn-off-escaping-test
  (testing "with escaping turned off"
    (try
      (turn-off-escaping!)
      (is (= "I <3 ponies" (render "{{name}}" {:name "I <3 ponies"})))
      (is (= "I <3 ponies" (render "{{name|default-if-empty:\"I <3 ponies\"}}" {})))
      (is (= "I <3 ponies" (render "{{name|default-if-empty:\"I <3 ponies\"|safe}}" {})))
      (finally (turn-on-escaping!)))))

(deftest script-style-attributes-escaped
  (let [x "\"><b>"]
    (is (= "<script src=\"/a.js\" type=\"&quot;&gt;&lt;b&gt;\"></script>"
           (render "{% script \"/a.js\" type=t %}" {:t x})
           (render "{% script \"/a.js\" %}" {:selmer/type x})))
    (is (= "<script src=\"&quot;&gt;&lt;b&gt;/a.js\" type=\"application/javascript\"></script>"
           (render "{% script \"/a.js\" %}" {:selmer/context x})))
    (is (= "<link href=\"&quot;&gt;&lt;b&gt;/a.css\" rel=\"stylesheet\" type=\"text/css\" />"
           (render "{% style \"/a.css\" %}" {:selmer/context x})))
    (testing "path from the context map is escaped once"
      (is (= "<script src=\"/app/a.js?x=1&amp;y=2\" type=\"application/javascript\"></script>"
             (render "{% script p %}" {:selmer/context "/app" :p "/a.js?x=1&y=2"}))))))

(deftest sum-escapes-non-numbers
  (is (= "&lt;b&gt;" (render "{% sum x %}" {:x "<b>"})))
  (is (= "" (render "{% sum x %}" {})))
  (is (= "3" (render "{% sum x y %}" {:x 1 :y 2}))))

(deftest literal-with-context-args-escaped
  (is (= "Hi &lt;b&gt;" (render "{{\"Hi \"|add:@n}}" {:n "<b>"})))
  (is (= "Hi &lt;b&gt;" (render "{{\"Hi \"|add:\"@n\"}}" {:n "<b>"})))
  (is (= "Hi <b>" (render "{{\"Hi \"|add:@n|safe}}" {:n "<b>"})))
  (is (= "Hi <b>" (render "{% safe %}{{\"Hi \"|add:@n}}{% endsafe %}" {:n "<b>"})))
  (testing "literals that only involve template text are left alone"
    (is (= "<I>" (render "{{\"<i>\"|upper}}" {})))))

(deftest safe-values-are-unwrapped
  (is (= "<a href='mailto:a@b.com'>a@b.com</a>"
         (render "{{\"a@b.com\"|email}}" {})
         (render "{% safe %}{{e|email}}{% endsafe %}" {:e "a@b.com"})))
  (is (= "<b>" (render "{% safe %}{{e|safe}}{% endsafe %}" {:e "<b>"})))
  (is (= "no" (render "{% safe %}{% if xs|length-is:3 %}yes{% else %}no{% endif %}{% endsafe %}" {:xs [1]}))))

(deftest without-escaping-test
  (testing "without-escaping macro"
    (without-escaping
      (is (= "I <3 ponies" (render "{{name}}" {:name "I <3 ponies"}))))
    ;; ensure escaping is on after the macro.
    (is (= "<tag>&lt;foo bar=&quot;baz&quot;&gt;\\&gt;</tag>"
           (render "<tag>{{f}}</tag>" {:f "<foo bar=\"baz\">\\>"})))))

(deftest with-escaping-test
  (testing "with-escaping macro when turn-off-escaping! has been called"
    (try
      (turn-off-escaping!)
      (is (= "I <3 ponies" (render "{{name}}" {:name "I <3 ponies"})))
      (with-escaping
        (is (= "<tag>&lt;foo bar=&quot;baz&quot;&gt;\\&gt;</tag>"
               (render "<tag>{{f}}</tag>" {:f "<foo bar=\"baz\">\\>"}))))
      (is (= "I <3 ponies" (render "{{name}}" {:name "I <3 ponies"})))
      (finally (turn-on-escaping!)))))

(deftest name-test
  (testing "converts keywords to strings"
    (is (= "foobar" (render "{{foo|name}}" {:foo :foobar})))
    (is (= "foobar" (render "{{foo/bar}}" {"foo/bar" "foobar"}))))
  (testing "leaves strings as they are"
    (is (= "foobar" (render "{{foo|name}}" {:foo "foobar"})))))

(deftest handler-metadata
  (testing "puts tag into FunctionNode handlers"
    (is (= {:tag {:tag-type :filter, :tag-value "foo"}}
           (as-> (parse-input (java.io.StringReader. "{{foo}}")) $
             (first $)
             (.handler ^selmer.node.FunctionNode $)
             (meta $))))))

(deftest testing-boolean-values
  (testing "Boolean value"
    (is (= "Hello true" (render "Hello {{name}}" {:name true})))
    (is (= "Hello false" (render "Hello {{name}}" {:name false})))
    (is (= "Hello " (render "Hello {{name}}" {:name nil})))))

(deftest missing-values
  (testing "Missing value - default behaviour"
    (is (= "" (render "{{missing}}" {})))
    (is (= "" (render "{{missing.too}}" {} ""))))

  (testing "Missing value - with custom missing value handlers"
    ;; Using bindings instead of set-missing-value-formatter! to avoid cleanup
    (binding [*missing-value-formatter* (constantly "XXX")
              *filter-missing-values* false]
      (is (= "XXX" (render "{{missing}}" {})))
      (is (= "XXX" (render "{{missing.too}}" {}))))
    (binding [*missing-value-formatter* (fn [tag context-map]
                                          (if (= (:tag-type tag) :filter)
                                            (str "<missing value: " (:tag-value tag) ">")
                                            (str "<missing value: " (:tag-name tag) ">")))
              *filter-missing-values* false]
      (is (= "Hi <missing value: name>" (render "Hi {{name}}" {})))
      (is (= "Hi mr. <missing value: name.lastname>" (render "Hi mr. {{name.lastname}}" {})))

      (let [custom-tag-handler (tag-handler
                                 (fn [_ context-map]
                                   (when-let [l (:list context-map)]
                                     (clojure.string/join ", " (:list context-map))))
                                 :bar)]
        (is (= "1, 2, 3, 4"
               (render-template
                 (parse parse-input (java.io.StringReader. "{% bar %}") {:custom-tags {:bar custom-tag-handler}})
                 {:list [1 2 3 4]})))
        (is (= "<missing value: :bar>"
               (render-template
                 (parse parse-input (java.io.StringReader. "{% bar %}") {:custom-tags {:bar custom-tag-handler}})
                 {}))))

      (is (= "<missing value: name|count>" (render "{{name|count}}" {})))))

  (testing "Missing value - custom missing value handler with filtering of missing values turned on"
    (binding [*missing-value-formatter* (constantly "XXX")
              *filter-missing-values* true]
      (is (= "XXX" (render "{{missing}}" {})))
      (is (= "XXX" (render "{{missing.too}}" {})))
      (is (= "0" (render "{{missing|count}}" {}))))))

(deftest testing-known-variables
  (testing "Basic variables"
    (is (= #{:name} (known-variables "{{name}}")))
    (is (= #{:name} (known-variables "{{name|capitalize}}")))
    (is (= #{:person} (known-variables "{{person.name|capitalize}}"))))

  (testing "If statements"
    (is (= #{:foo :bar :baz} (known-variables "{% if any foo bar baz %}hello{% endif %}")))
    (is (= #{:foo :bar :baz} (known-variables "{% if not any foo bar baz %}hello{% endif %}")))
    (is (= #{:foo :bar} (known-variables "{% if all foo bar %}hello{% endif %}")))
    (is (= #{:x} (known-variables "{% if 6 >= x %}yes!{% endif %}")))
    (is (= #{:x :y} (known-variables "{% if x <= y %}yes!{% endif %}")))
    (is (= #{:x} (known-variables "{% if x > 5 %}yes!{% else %}no!{% endif %}")))
    (is (= #{:vals} (known-variables "{% if vals|length <= 3 %}yes!{% else %}no!{% endif %}"))))

  (testing "ifequal"
    (is (= #{:foo :bar} (known-variables "{% ifequal foo bar %}yes!{% endifequal %}")))
    (is (= #{:foo :bar} (known-variables "{% ifequal foo bar %}yes!{% else %}no!{% endifequal %}")))
    (is (= #{:foo} (known-variables "{% ifequal foo \"this also works\" %}yes!{% endifequal %}"))))

  (testing "ifunequal"
    (is (= #{:foo :bar} (known-variables "{% ifunequal foo bar %}yes!{% endifunequal %}"))))

  (testing "for"
    (is (= #{:some-list} (known-variables "{% for x in some-list %}element: {{x}} first? {{forloop.first}} last? {{forloop.last}}{% endfor %}")))
    (is (= #{:items} (known-variables "{% for item in items %} <tr><td>{{item.name}}</td><td>{{item.age}}</td></tr> {% endfor %}")))
    (is (= #{:items} (known-variables "{% for x,y in items %}{{x}},{{y}}{% endfor %}"))))

  (testing "sum"
    (is (= #{:foo :bar :baz} (known-variables "{% sum foo bar baz %}"))))

  (testing "now"
    (is (= #{} (known-variables "{% now \"dd MM yyyy\" %}"))))

  (testing "custom tags"
    (is (= #{:var1 :var2 :var3} (known-variables "{% firstof var1 var2 var3 %}"))))

  (testing "verbatim"
    (is (= #{} (known-variables "{% verbatim %}{{if dying}}Still alive.{{/if}}{% endverbatim %}"))))

  (testing "nesting"
    (is (= #{:x :y :z} (known-variables "{% if x <= y %}{% if z = 2 %}yes!{% else %}not!{% endif %}{% endif %}")))
    (is (= #{:items :foo} (known-variables "{% for item,idx in items|sort %}
                                              <tr><td>{{item.name}}</td>
                                              <td>{{item.age}}</td></tr>
                                              {% ifequal item.middeName foo %}
                                                BOOM
                                              {% endifequal %}
                                            {% endfor %}"))))
  (testing "with"
    (is (= #{:item :foo :items}
           (known-variables "{% with a=items|sort %}
                                    <tr><td>{{item.name}}</td>
                                    <td>{{item.age}}</td></tr>
                                    {% ifequal a foo %}
                                      BOOM
                                    {% endifequal %}
                                  {% endwith %}")))))



(deftest testing-known-variable-paths
  (testing "Basic variables"
    (is (= #{[:name]} (known-variable-paths "{{name}}")))
    (is (= #{[:name]} (known-variable-paths "{{name|capitalize}}")))
    (is (= #{[:person :name]} (known-variable-paths "{{person.name|capitalize}}"))))

  (testing "If statements"
    (is (= #{[:foo] [:bar] [:baz]} (known-variable-paths "{% if any foo bar baz %}hello{% endif %}")))
    (is (= #{[:foo] [:bar] [:baz]} (known-variable-paths "{% if not any foo bar baz %}hello{% endif %}")))
    (is (= #{[:foo] [:bar]} (known-variable-paths "{% if all foo bar %}hello{% endif %}")))
    (is (= #{[:x]} (known-variable-paths "{% if 6 >= x %}yes!{% endif %}")))
    (is (= #{[:x] [:y]} (known-variable-paths "{% if x <= y %}yes!{% endif %}")))
    (is (= #{[:x]} (known-variable-paths "{% if x > 5 %}yes!{% else %}no!{% endif %}")))
    (is (= #{[:vals]} (known-variable-paths "{% if vals|length <= 3 %}yes!{% else %}no!{% endif %}"))))

  (testing "ifequal"
    (is (= #{[:foo] [:bar]} (known-variable-paths "{% ifequal foo bar %}yes!{% endifequal %}")))
    (is (= #{[:foo] [:bar]} (known-variable-paths "{% ifequal foo bar %}yes!{% else %}no!{% endifequal %}")))
    (is (= #{[:foo]} (known-variable-paths "{% ifequal foo \"this also works\" %}yes!{% endifequal %}"))))

  (testing "ifunequal"
    (is (= #{[:foo] [:bar]} (known-variable-paths "{% ifunequal foo bar %}yes!{% endifunequal %}"))))

  (testing "for"
    (is (= #{[:some-list]} (known-variable-paths
                             "{% for x in some-list %}element: {{x}} first? {{forloop.first}} last? {{forloop.last}}{% endfor %}")))

    (is (= #{[:some-list :nested1]}
           (known-variable-paths
             "{% for x in some-list.nested1 %}element: {{x.more.nested2}} first? {{forloop.first}} last? {{forloop.last}}{% endfor %}")))

    (is (= #{[:items]} (known-variable-paths "{% for item in items %} <tr><td>{{item.name}}</td><td>{{item.age}}</td></tr> {% endfor %}")))
    (is (= #{[:items]} (known-variable-paths "{% for x,y in items %}{{x}},{{y}}{% endfor %}"))))

  (testing "sum"
    (is (= #{[:foo] [:bar] [:baz]} (known-variable-paths "{% sum foo bar baz %}"))))

  (testing "now"
    (is (= #{} (known-variable-paths "{% now \"dd MM yyyy\" %}"))))

  (testing "custom tags"
    (is (= #{[:var1] [:var2] [:var3]} (known-variable-paths "{% firstof var1 var2 var3 %}"))))

  (testing "verbatim"
    (is (= #{} (known-variable-paths "{% verbatim %}{{if dying}}Still alive.{{/if}}{% endverbatim %}"))))

  (testing "nesting"
    (is (= #{[:x] [:y] [:z]} (known-variable-paths "{% if x <= y %}{% if z = 2 %}yes!{% else %}not!{% endif %}{% endif %}")))
    (is (= #{[:items :nested1] [:foo :nested2]}
           (known-variable-paths "{% for item,idx in items.nested1|sort %}
                                    <tr><td>{{item.name}}</td>
                                    <td>{{item.age}}</td></tr>
                                    {% ifequal item.middle-Name foo.nested2 %}
                                      BOOM
                                    {% endifequal %}
                                  {% endfor %}"))))

  (testing "with"
    (is (= #{[:items :nested1] [:foo :nested2]}
           (known-variable-paths "{% with a=items.nested1|sort %}
                                    {% ifequal a foo.nested2 %}
                                      BOOM
                                    {% endifequal %}
                                  {% endwith %}")))))

(deftest known-variables-without-literals
  (testing "strings, numbers and keywords"
    (are [template] (= #{:x} (known-variables template))
      "{{x}}{{\"foo\"|upper}}"
      "{{x}}{{5|add:3}}"
      "{{x}}{{1.5}}"
      "{% if x = 5.5 %}{% endif %}"
      "{% if x > -5 %}{% endif %}"
      "{% if x = :foo %}{% endif %}"
      "{% if x %}{% elif x = 2.5 %}{% endif %}"
      "{% ifequal x -1.5 %}{% endifequal %}"
      "{% ifunequal x :foo %}{% endifunequal %}"
      "{% firstof x \"foo\" 5 %}"
      "{% sum x \\1 \\1.1 %}"
      "{% with foo=\"a=b\" bar=5 %}{{foo}}{{bar}}{{x}}{% endwith %}"
      "{% for foo in \"abc\" %}{{foo}}{{x}}{% endfor %}"
      "{% script x type=\"module\" async=\"true\" %}"
      "{% style x %}"
      "{% if x|default:\"{{foo}}\" %}{% endif %}"
      "{% ifequal x \"{{foo}}\"|upper %}{% endifequal %}"
      "{% with foo=\"{{bar}}\"|upper %}{{x}}{% endwith %}"))
  (testing "names, formats and text"
    (are [template] (= #{:x} (known-variables template))
      "{% block foo %}{{x}}{% endblock foo %}"
      "{% block foo %}{{block.super}}{{x}}{% endblock %}"
      "{% for foo in x %}{% endfor foo %}"
      "{% cycle foo bar %}{{x}}"
      "{% now yyyy-MM-dd %}{{x}}"
      "{% comment %}{{foo}}{% endcomment %}{{x}}"
      "{# {{foo}} #}{{x}}"
      "{% verbatim %}{{foo}}{% endverbatim %}{{x}}"))
  (testing "words that are only operators in some places"
    (are [expected template] (= expected (known-variables template))
      #{:x :y}   "{% if not any x y %}{% endif %}"
      #{:x :y}   "{% if x %}{% elif all x y %}{% endif %}"
      #{:any}    "{% if any %}{% endif %}"
      #{:all}    "{% if not all %}{% endif %}"
      #{:x :all} "{% if x = all %}{% endif %}")))

(deftest known-variables-in-args
  (testing "args of filters"
    (are [template] (= #{:x :y} (known-variables template))
      "{{x|default:@y}}"
      "{{x|default:\"@y.z\"}}"
      "{{\"foo\"|replace:@x:@y}}"
      "{% if x|default:@y %}{% endif %}"
      "{% ifequal x|default:@y \"foo\" %}{% endifequal %}"
      "{% with z=x|default:@y %}{{z}}{% endwith %}"
      "{% for z in x|sort-by:@y %}{{z}}{% endfor %}"
      "{% for z in x|join:\",\"|default:@y %}{{z}}{% endfor %}"
      "{% for a ,b in \"a,b\"|default:@x %}{{a}}{{b}}{{y}}{% endfor %}"
      "{% for z in x %}{{z|default:@y}}{{y|default:@z}}{% endfor %}"))
  (testing "attributes of the script tag"
    (is (= #{:x :y :z} (known-variables "{% script x async=y defer = z|not-empty %}"))))
  (testing "args of custom tags"
    (let [opts {:custom-tags {:custom (tag-handler (fn [_ _] "") :custom)}}]
      (are [expected args] (= expected (known-variables (str "{% custom " args " %}") opts))
        #{:x}             "{{x}}"
        #{:x}             "{{ x.y|upper }}"
        #{:x :y}          "{{x|default:@y}}"
        #{:x :y}          "a{{x}}b{{y}}"
        #{:x :y}          "@x.a @y"
        #{:x :y}          "x y.z"
        #{}               "\"{{x}}\" \"@y\" 5 -5.5 :foo"
        #{:x :y :z}       "a={{x}} b=@y c=z d=\"e=f\""
        #{:x}             "a=\"b {{x}}\""
        #{:x :y}          "{{x}}={{y}}"
        #{:x :y :z}       "x + y * z"
        #{:x :y}          "not x | y"
        #{:any}           "{{any}} any"
        #{}               "@ a= b=\"\"")
      (is (= #{:x} (known-variables "[% custom [{ x }] %]" (assoc opts :tag-open \[ :tag-close \]))))
      (is (= #{:xs :y}
             (known-variables "{% for x in xs %}{% custom {{x}} @x x {{y}} %}{% endfor %}" opts)))))
  (testing "examples from #306"
    (add-tag! :ifendswith (fn [_ _ _] "") :else :endifendswith)
    (are [expected template] (= expected (known-variables template))
      #{:var :other-var} "{% if {{var}} %}{{other-var}}{% endif %}"
      #{:var}            "{% ifendswith {{var}} \"foo\" %}{{var}} ends with foo!{% endifendswith %}"
      #{:var1 :var2}     "{% ifendswith var1 \"foo\" %}{{var2}} ends with foo!{% endifendswith %}"
      #{:var1 :var2}     "{% ifendswith @var1 \"foo\" %}{{var2}} ends with foo!{% endifendswith %}")
    (remove-tag! :ifendswith)))

(deftest known-variables-scope
  (testing "for"
    (are [expected template] (= expected (known-variable-paths template))
      #{[:xs]}       "{% for x in xs %}{% for y in x.ys %}{{x.a}}{{y}}{% endfor %}{{x.a}}{% endfor %}"
      #{[:xs] [:ys]} "{% for x in xs %}{% for y in ys %}{{forloop.parentloop.first}}{% endfor %}{{forloop.first}}{% endfor %}"
      #{[:xs] [:x]}  "{{x}}{% for x in xs %}{{x}}{% endfor %}"
      #{[:xs] [:x]}  "{% for x in xs %}{{x}}{% endfor %}{{x}}"
      #{[:x]}        "{% for x in x %}{{x}}{% endfor %}"))
  (testing "there's no item in the empty part of a loop"
    (are [expected template] (= expected (known-variable-paths template))
      #{[:xs] [:x]}  "{% for x in xs %}{{x}}{% empty %}{{x}}{% endfor %}"
      #{[:xs] [:ys]} "{% for x in xs %}{% for y in ys %}{% empty %}{{x}}{% endfor %}{{x}}{% endfor %}"))
  (testing "with"
    (are [expected template] (= expected (known-variable-paths template))
      #{[:a] [:b]}    "{% with x=a y=b %}{{x}}{{y}}{% endwith %}"
      #{[:a]}         "{% with x = a %}{{x}}{% endwith %}"
      #{[:a]}         "{% with x=a y=x %}{{y}}{% endwith %}"
      #{[:x]}         "{% with x=x|upper %}{{x}}{% endwith %}"
      #{[:a] [:b]}    "{% with x=a %}{% with y=b %}{{x}}{{y}}{% endwith %}{{x}}{% endwith %}"
      #{[:a] [:xs]}   "{% with x=a %}{% for y in xs %}{{x}}{{y}}{% endfor %}{{x}}{% endwith %}"
      #{[:a] [:x :z]} "{% with x.y=a %}{{x.y}}{{x.y.w}}{{x.z}}{% endwith %}")))

(deftest known-variables-in-other-templates
  (testing "include"
    (is (= #{:url :gridid} (known-variables "{% include \"templates/snippet.html\" %}")))
    ;; url and gridid are only used as the defaults
    (is (= #{:url :gridid :x}
           (known-variables "{% include \"templates/snippet.html\" with url=\"a\" gridid=x %}"))))
  (with-files {"base.txt" "{% block a %}{{x}}{% endblock %}{% block b %}{{y}}{% endblock %}"
               "item.txt" "{{item.name}}{{z}}"}
    (fn [{:keys [custom-resource-path]}]
      (binding [*custom-resource-path* (str custom-resource-path)]
        (testing "extends"
          (is (= #{:y :z} (known-variables "{% extends \"base.txt\" %}{% block a %}{{z}}{% endblock %}")))
          (is (= #{:x :y} (known-variables "{% extends \"base.txt\" %}{% block a %}{{block.super}}{% endblock %}"))))
        (testing "variables that are set around an include"
          (is (= #{:items :z} (known-variables "{% for item in items %}{% include \"item.txt\" %}{% endfor %}"))))
        (testing "tags are only there once"
          (is (= [:for nil nil :endfor]
                 (->> (parse parse-str "{% for item in items %}{% include \"item.txt\" %}{% endfor %}")
                      meta :all-tags (map :tag-name)))))))))

(deftest debug-test
  (is (str/includes? (render "{% debug %}" {:debug-value 1})
                     "debug-value"))
  (testing "basic rendering escapes HTML"
    (is (str/includes? (basic-edn->html {:a "<pre>"}) "&quot"))))

(deftest resource-fn-test
  (is
   (= "foo - bar"
      (binding [*resource-fn* (fn [_path]
                                (.toURL (io/file "test/templates/snippet.html")))]
        (render-file "foobar" {:url "foo" :gridid "bar"})))))

(deftest allow-whitespace-in-filter-test
  (is (= "bar" (render "{{ foo | default:bar }}" {:dude 1})))
  (binding [*resource-fn* (fn [_path]
                            (.toURL (io/file "test/templates/filter-whitespace.html")))]
    (is (= "bar\n" (render-file "foobar" {:foo "bar"})))))

;; String interopolation

(deftest resolve-kw-local-var-test
  (def local-to-this-ns 42)
  (is (= "fourty two = 42"
         (<< "fourty two = {{local-to-this-ns}}")))
  (ns-unmap *ns* 'local-to-this-ns))

(deftest resolve-kw-unaliased-var-in-another-ns
  (is (= {:selmer.benchmark/user selmer.benchmark/user}
         (resolve-var-from-kw *ns* (env-map) :selmer.benchmark/user))))

(deftest resolve-kw-var-aliased-to-another-ns
  (require '[selmer.benchmark :as sb])
  (is (= {:sb/user
          [[{:name "test"}] [{:name "test"}] [{:name "test"}] [{:name "test"}]
           [{:name "test"}] [{:name "test"}] [{:name "test"}] [{:name "test"}]
           [{:name "test"}] [{:name "test"}]]}
         (resolve-var-from-kw *ns* (env-map) :sb/user)))
  (ns-unmap *ns* 'sb))

;; setup namespaces, vars + alias for << tests
(require '[selmer.benchmark :as sb])
(def one "one")
(def y 1)

(deftest string-interpolation-test
  (is (= "one plus one is two."
         (<< "{{one}} plus {{one}} is two.")))

  (let [one 1]
    (is (= "1 + 1 = 2"
           (<< "{{one}} + {{one}} = 2"))))

  (let [one 1
        one 11]
    (is (= "11 + 11 = 2"
           (<< "{{one}} + {{one}} = 2"))))

  (is (= "selmer.benchmark/user has 10 items."
         (<< "selmer.benchmark/user has {{selmer..benchmark/user|count}} items.")))

  (is (= "sb/user has 10 items."
         (<< "sb/user has {{sb/user|count}} items.")))

  (is (= "" (let [y nil] (<< "{{y}}")))
      "<< picks up local values even if they are nil")

  (is (= "false" (let [y false] (<< "{{y}}")))
      "<< picks up local values even if they are false")

  (testing "variables and literals in filters and tags"
    (is (= "1" (let [x nil, z 1] (<< "{{x|default:@z}}"))))
    (is (= "yes" (let [x 5.5] (<< "{% if x = 5.5 %}yes{% endif %}"))))
    (is (= "yes" (let [all true] (<< "{% if all %}yes{% endif %}"))))
    (is (= "12" (let [foo 1, bar 2] (<< "{% with a=foo b=bar %}{{a}}{{b}}{% endwith %}"))))
    (is (= "8" (<< "{{5|add:3}}")))
    (is (= "2" (as-> 1 $ (inc $) (<< "{{$}}"))))
    (is (= "" (<< "{{0.x}}"))))
  (testing "names of classes"
    (are [expected s] (= expected (<< s))
      ""  "{{String}}"
      ""  "{{String.foo}}"
      ""  "{{java..lang..String}}"
      ""  "{{there..is..no..such..Class}}"
      "x" "{{String|default:x}}")
    (is (= "foo" (let [String "foo"] (<< "{{String}}")))))

  (testing "other templates"
    (is (= (render "{% include \"templates/snippet.html\" %}" {:url "a" :gridid "b"})
           (let [url "a", gridid "b"] (<< "{% include \"templates/snippet.html\" %}"))))))

(deftest resolve-arg-test
  (is (= "John"
         (resolve-arg "{{variable}}" {:variable "John"}))
      "When arg is a variable, returns it substituted by its value.")
  (is (= "Hello John!"
         (resolve-arg "Hello {{variable}}!" {:variable "John"}))
      "When arg contains a variable, return it with the variable substituted by its value.")
  (is (= "JOHN"
         (resolve-arg "{{variable|upper}}" {:variable "John"}))
      "When arg is a filter, returns it where the filter was applied to its value.")
  (is (= "Hello JOHN!"
         (resolve-arg "Hello {{variable|upper}}!" {:variable "John"}))
      "When arg contains a filter, returns it where the filter was applied to its value.")
  (is (= "Mr John"
         (resolve-arg "{% if variable = \"John\" %}Mr {{variable}}{% endif %}" {:variable "John"}))
      "When arg is a tag, returns it where the tag was rendered to its value.")
  (is (= "Hello Mr John!"
         (resolve-arg "Hello {% if variable = \"John\" %}Mr {{variable}}{% endif %}!" {:variable "John"}))
      "When arg contains a tag, returns it where the tag was rendered to its value.")
  (is (= "Hello John!"
         (resolve-arg "\"Hello John!\"" {}))
      "When arg is a double quoted literal string, returns it without double quoting.")
  (is (= "Hello John!"
         (resolve-arg "Hello John!" {}))
      "When arg is a literal string, returns it as is.")
  (is (= "29.99"
         (resolve-arg "29.99" {}))
      "When arg is a literal number, returns it as is.")
  (testing "When arg starts with @, returns the value it refers to."
    (are [expected arg] (= expected (resolve-arg arg {:user {:name "<b>" :tags [1 2]} :none nil "key" 1}))
      "<b>"                      "@user.name"
      [1 2]                      "@user.tags"
      {:name "<b>" :tags [1 2]}  "@user"
      nil                        "@none"
      1                          "@key"))
  (testing "When there's no such value, it's just text."
    (are [expected arg] (= expected (resolve-arg arg {:name "John"}))
      "@user"      "@user"
      "@"          "@"
      "@user-John" "@user-{{name}}"
      "@name"      "\"@name\"")))

(deftest simple-embed
  (with-pattern-bindings
    (is
      (= (fix-line-sep "Before\nEmbed before\nEmbed content\nEmbed after\n\nAfter\n")
         (render-file "templates/embed/main.html" {})))
    (is
      (= (fix-line-sep "Before\nEmbed before\n\nEmbed before\n\nNested\n\nShould be overriden!\n\n\nEmbed after\n\n\nEmbed after\n\nAfter\n")
         (render-file "templates/embed/nested.html" {})))
    (is
      (= (fix-line-sep "\nEmbed before\n1\nEmbed after\n\n\n")
         (render-file "templates/embed/lexical.html" {})))
   (is
      (= (fix-line-sep "Render a block with value\n\n")
         (render-file "templates/embed/with.html" {}))))
  (testing "embed that isn't closed"
    (is (thrown-with-msg? Exception #"No closing tag found for :embed"
                          (render "{% embed \"templates/embed/embedded.html\" %} b" {})))))
