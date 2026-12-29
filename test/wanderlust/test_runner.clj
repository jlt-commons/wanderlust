(ns wanderlust.test-runner
  "Discovers and runs every *_test.clj namespace under test/."
  (:require [clojure.test :as t]
            [clojure.java.io :as io]
            [clojure.string :as str]))

(defn- test-files [dir]
  (let [f (io/file dir)]
    (when (.exists f)
      (mapcat (fn [child]
                (if (.isDirectory child)
                  (test-files (.getPath child))
                  [(.getPath child)]))
              (seq (.listFiles f))))))

(defn- path->ns [test-root path]
  (let [rel (str/replace path (str test-root "/") "")
        rel (str/replace rel "\\" "/")
        without-ext (str/replace rel #"\.clj$" "")
        ns-str (-> without-ext
                   (str/replace "/" ".")
                   (str/replace "_" "-"))]
    (symbol ns-str)))

(defn -main [& _args]
  (let [root "test"
        files (->> (test-files root)
                   (filter #(str/ends-with? % "_test.clj"))
                   sort)
        namespaces (mapv #(path->ns root %) files)
        _ (when (empty? namespaces)
            (throw (ex-info "No test namespaces discovered under test/" {})))
        _ (doseq [n namespaces] (require n))
        report (apply t/run-tests namespaces)]
    (if (or (pos? (:fail report 0)) (pos? (:error report 0)))
      (System/exit 1)
      (System/exit 0))))
