(ns vis-greeter.core)

(def vis-prompt "Call (greeter/greet \"Ada\").")

(defn- greet
  [name]
  (str "Hello, " name "!"))
