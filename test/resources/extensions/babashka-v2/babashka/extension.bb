(ns fixture.core)

(defn public-helper [name] (str "Hello, " name))

(defn- hello--greet
  "Return a greeting."
  [name {:keys [punctuation]}]
  (str (public-helper name) punctuation))

(defn- echo [value] value)
