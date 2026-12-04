(ns vis-greeter.core)

(defn- greet
  "Return a greeting for a name."
  [name]
  (str "Hello, " name "!"))

{:vis/extension
 {:name "vis-greeter"
  :version "1.0.0"
  :description "Small greeting tools for Vis."
  :category :tools
  :alias :greeter
  :prompts {:python "Use greeter.greet(\"Ada\") to return a greeting."
            :babashka "Use (greeter/greet \"Ada\") to return a greeting."}
  :implementations {:python {:entry "extension.py"}}
  :tools [{:id :greet
           :fn #'greet
           :parameters [{:name :name :type :string :required true}]
           :result {:type :string}}]}}
