(ns fixture.core)

(defn public-helper [name] (str "Hello, " name))

(defn- greeting
  "Return a greeting."
  [name {:keys [punctuation]}]
  (str (public-helper name) punctuation))

(defn- echo-value [value] value)

{:vis/extension
 {:name "vis-fixture"
  :description "Return a greeting."
  :version "1.0.0"
  :category :tools
  :alias :fixture
  :tools [{:id :echo :doc "Return the value." :fn #'echo-value
           :parameters [{:name :value :type :string :required true :keyword-only true}]
           :result {:type :string}}]
  :groups [{:namespace :hello
            :methods [{:id :greet :fn #'greeting
                       :parameters [{:name :name :type :string :required true}
                                    {:name :punctuation :type :string :required false
                                     "keyword_only" true :aliases [:mark] :default "!"}]
                       :activity {:presenter :generic :label "Greet a person" :show-start false}
                       :result {:type :string}}]}]}}
