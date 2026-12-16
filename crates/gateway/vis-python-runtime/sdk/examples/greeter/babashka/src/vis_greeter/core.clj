(ns vis-greeter.core
  (:require [clojure.string :as str]))

(defn hello
  "Return a greeting for a nonblank name."
  [name {:keys [uppercase]}]
  (let [name (str/trim name)]
    (when (str/blank? name) (throw (ex-info "name must not be blank" {})))
    (let [greeting (str "Hello, " name "!")
          ^String text (if uppercase (.toUpperCase greeting java.util.Locale/ROOT) greeting)]

      {:text text :characters (.codePointCount text 0 (.length text))})))
