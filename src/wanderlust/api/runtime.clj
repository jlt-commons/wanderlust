(ns wanderlust.api.runtime
  "Thread-local marker identifying threads executing search work/callbacks,
   used to avoid deadlocks when stop! is called from inside a callback or
   evaluation.")

(def ^:private ^ThreadLocal thread-flag (ThreadLocal.))

(defn in-search-thread? []
  (boolean (.get thread-flag)))

(defn with-search-flag
  [f]
  (let [prev (.get thread-flag)]
    (.set thread-flag true)
    (try
      (f)
      (finally
        (.set thread-flag prev)))))

(defmacro with-flag
  [& body]
  `(with-search-flag (fn [] ~@body)))
