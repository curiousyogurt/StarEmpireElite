(ns com.star-empire-elite.constants-test
  (:require [clojure.test :refer :all]
            [com.star-empire-elite.constants :as const]))

;;;;
;;;; kinds-where Tests
;;;;

(deftest test-kinds-where-defends
  (testing "every kind whose allies join the defending side — Defence and Full, the two
            kinds with :defends? true in treaty-kinds"
    (is (= #{:defence :full} (const/kinds-where :defends?)))))

(deftest test-kinds-where-attacks
  (testing "every kind whose allies join the attacking side — Offence and Full, the two
            kinds with :attacks? true in treaty-kinds"
    (is (= #{:offence :full} (const/kinds-where :attacks?)))))
