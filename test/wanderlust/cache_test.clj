(ns wanderlust.cache-test
  "Port of SingleEvaluatedMoveCacheTest."
  (:require [clojure.test :refer [deftest is testing]]
            [wanderlust.search.cache :as cache]
            [wanderlust.subset.moves :as sm]
            [wanderlust.evaluation :as ev]
            [wanderlust.validation :as v]))

(deftest single-evaluated-move-cache-test
  (let [c (cache/single-evaluated-move-cache)
        m1 (sm/addition-move 1)
        m1b (sm/addition-move 1)
        m2 (sm/addition-move 2)
        e1 (ev/simple-evaluation 1.0)
        e2 (ev/simple-evaluation 2.0)
        v1 (v/simple-validation true)
        v2 (v/simple-validation false)]
    (testing "evaluation caching"
      (is (nil? (cache/get-cached-move-evaluation c m1)))
      (cache/cache-move-evaluation! c m1 e1)
      (is (= e1 (cache/get-cached-move-evaluation c m1)))
      (is (= e1 (cache/get-cached-move-evaluation c m1b)))
      (is (nil? (cache/get-cached-move-evaluation c m2)))
      (cache/cache-move-evaluation! c m2 e2)
      (is (= e2 (cache/get-cached-move-evaluation c m2)))
      (is (nil? (cache/get-cached-move-evaluation c m1)))
      (cache/clear-cache! c)
      (is (nil? (cache/get-cached-move-evaluation c m2))))
    (testing "validation caching is independent of evaluation caching"
      (cache/cache-move-validation! c m1 v1)
      (is (= v1 (cache/get-cached-move-validation c m1)))
      (is (nil? (cache/get-cached-move-validation c m2)))
      (is (nil? (cache/get-cached-move-evaluation c m1)))
      (cache/cache-move-validation! c m2 v2)
      (is (= v2 (cache/get-cached-move-validation c m2)))
      (is (nil? (cache/get-cached-move-validation c m1)))
      (cache/clear-cache! c)
      (is (nil? (cache/get-cached-move-validation c m2))))))
