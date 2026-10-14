(ns mcn.util-normalize-test
  (:require [clojure.test :refer [deftest is testing]]
            [mcn.util :as util]))

(deftest normalize-display-value-trims-and-nulls-unavailable
  (is (= "12" (util/normalize-display-value "  12  ")))
  (is (nil? (util/normalize-display-value "-")))
  (is (nil? (util/normalize-display-value "  -  ")))
  (is (= "A" (util/normalize-display-value "<b>A</b>"))))

(deftest enlive-text-extracts-plain-text
  (testing "concatenates string content and ignores element maps"
    (is (= "13 of 17"
           (util/enlive-text
            ["\n\t\t13 of 17"
             {:tag :br :attrs nil :content nil}
             "\n\t\t"
             {:tag :a
              :attrs {:href "/insurance"}
              :content ["guide"]}])))
    (is (= "" (util/enlive-text {:tag :br :attrs nil :content nil})))
    (is (= "hello" (util/enlive-text "hello")))))

(deftest normalize-display-value-strips-stringified-enlive
  (testing "cache-shaped insuranceGroup values"
    (is (= "13 of 17"
           (util/normalize-display-value
            "\n\t\t\t\t\t\t13 of 17{:tag :br, :attrs nil, :content nil}\n\t\t\t\t\t\t\t{:tag :a, :attrs {:rel \"nofollow\"}, :content (\"link\")}")))
    (is (nil? (util/normalize-display-value
               "{:tag :br, :attrs nil, :content nil}")))
    (is (nil? (util/normalize-display-value
               "-{:tag :br, :attrs nil, :content nil}"))))

  (testing "walks bike maps"
    (is (= {:insurance-group "13 of 17"
            :used-price nil
            :bike-name "priced"}
           (util/normalize-display-value
            {:insurance-group "13 of 17{:tag :br, :attrs nil, :content nil}"
             :used-price "  -  "
             :bike-name "priced"})))))
