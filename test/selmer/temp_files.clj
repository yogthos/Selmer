(ns selmer.temp-files
  "Helpers for tests that need several template files."
  (:require [clojure.java.io :as io]
            [selmer.parser :refer [render-file]])
  (:import java.nio.file.Files
           java.nio.file.attribute.FileAttribute))

(defn with-files
  "Writes the files, a map of names to content, to a temporary directory. Calls f
  with the options that make render-file look for templates there."
  [files f]
  (let [dir (.toFile (Files/createTempDirectory "selmer" (make-array FileAttribute 0)))]
    (try
      (doseq [[file-name content] files]
        (spit (io/file dir file-name) content))
      (f {:custom-resource-path (io/as-url dir)})
      (finally
        (run! io/delete-file (reverse (file-seq dir)))))))

(defn render-files
  "Renders main.txt, which can refer to the other files."
  [files context-map & [opts]]
  (with-files files #(render-file "main.txt" context-map (merge % opts))))
