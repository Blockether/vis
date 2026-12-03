(ns com.blockether.vis.internal.extension.native-declarations
  "Read the namespaces that each extension jar needs in the native image."
  (:require [charred.api :as json]))

(def ^:private resource-path "META-INF/vis/native-preload.json")

(defn- read-names
  [^java.net.URL url]
  (try (let [names (json/read-json (slurp url :encoding "UTF-8"))]
         (when-not (and (vector? names)
                        (every? #(and (string? %) (re-matches #"[A-Za-z_][A-Za-z0-9_.-]*" %))
                                names))
           (throw (ex-info "Expected an array of namespace names." {})))
         names)
       (catch Exception e
         (throw (ex-info (str "Invalid " resource-path ": " (ex-message e)) {:url (str url)} e)))))

(defn namespaces
  "Find the JSON declarations through the image builder's class loader."
  [^ClassLoader loader]
  (->> (enumeration-seq (.getResources loader resource-path))
       (mapcat read-names)
       distinct
       sort
       (mapv symbol)))
