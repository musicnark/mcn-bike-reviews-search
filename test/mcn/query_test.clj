(ns mcn.query-test
  (:require [clojure.test :refer [deftest is testing]]
            [mcn.query :as query]))

(deftest parse-number-test
  (testing "parses numeric entries"
    (is (= 8300.0 (query/parse-number "\n\t\t£8,300\n\t")))
    (is (= 17.0 (query/parse-number "17 litres")))
    (is (= 47.5 (query/parse-number "47.5 bhp")))))

(def test-bike
  {:bike-name "test-bike"
   :fuel-capacity "17 litres"
   :seat-height "775mm"
   :max-power "47 bhp"
   :used-price "\n\t£3,100 - £3,500\n\t"})

(deftest compare-field-test
  (testing "evaluates a comparison query"
    (is (true? (query/compare-field test-bike
                                   {:type "comparison"
                                    :field "fuel-capacity"
                                    :op ">"
                                    :value 15})))))

(deftest matches-test
  (testing "evaluates query nodes"
    (is (true? (query/matches? test-bike
                              {:type "comparison"
                               :field "max-power"
                               :op "="
                               :value 47})))))

(def test-bikes
  {"bike-a" {:ok {:bike-name "bike-a"
                  :fuel-capacity "17 litres"
                  :used-price "£3,000"}}
   "bike-b" {:ok {:bike-name "bike-b"
                  :fuel-capacity "3.8 litres"
                  :used-price "£2,500"}}})

(deftest query-bikes-test
  (testing "filters and sorts"
    (let [response (query/query-bikes
                    test-bikes
                    {:filter {:type "comparison"
                              :field "fuel-capacity"
                              :op "<"
                              :value 5}
                     :sort {:field "used-price"
                            :direction "asc"}
                     :limit 1})
          results (get-in response [:ok :results])]
      (is (= 1 (get-in response [:ok :count])))
      (is (= "bike-b" (:bike-name (first results)))))))

(def cache-shaped-bikes
  {"missing" {:ok {:bike-name "missing"
                   :used-price "-"
                   :insurance-group "-"
                   :seat-height "800mm"}}
   "priced" {:ok {:bike-name "priced"
                  :used-price "£2,500"
                  :insurance-group "\n\t\t13 of 17{:tag :br, :attrs nil, :content nil}\n\t\t"
                  :seat-height "780mm"}}
   "expensive" {:ok {:bike-name "expensive"
                     :used-price "  £9,000  "
                     :insurance-group "3 of 17{:tag :br, :attrs nil, :content nil}"
                     :seat-height "790mm"}}
   "enlive-only" {:ok {:bike-name "enlive-only"
                       :used-price "{:tag :br, :attrs nil, :content nil}"
                       :insurance-group "{:tag :br, :attrs nil, :content nil}"
                       :seat-height "800mm"}}})

(deftest query-bikes-nulls-sort-last
  (testing "ascending used-price places unavailable values last"
    (let [response (query/query-bikes
                    cache-shaped-bikes
                    {:filter {:type "comparison"
                              :field "seat-height"
                              :op "<="
                              :value 800}
                     :sort {:field "used-price"
                            :direction "asc"}})
          names (mapv :bike-name (get-in response [:ok :results]))]
      (is (= ["priced" "expensive" "missing" "enlive-only"] names))
      (is (nil? (:used-price (last (get-in response [:ok :results])))))
      (is (= "£2,500" (:used-price (first (get-in response [:ok :results])))))))

  (testing "descending used-price still places unavailable values last"
    (let [response (query/query-bikes
                    cache-shaped-bikes
                    {:filter {:type "comparison"
                              :field "seat-height"
                              :op "<="
                              :value 800}
                     :sort {:field "used-price"
                            :direction "desc"}})
          names (mapv :bike-name (get-in response [:ok :results]))]
      (is (= ["expensive" "priced" "missing" "enlive-only"] names)))))

(deftest query-bikes-normalises-insurance-group
  (testing "stringified Enlive insurance values filter on the numeric group"
    (let [response (query/query-bikes
                    cache-shaped-bikes
                    {:filter {:type "comparison"
                              :field "insurance-group"
                              :op "<"
                              :value 10}
                     :sort {:field "insurance-group"
                            :direction "asc"}})
          results (get-in response [:ok :results])]
      (is (= ["expensive"] (mapv :bike-name results)))
      (is (= "3 of 17" (:insurance-group (first results))))))

  (testing "unavailable insurance does not match numeric comparisons"
    (let [response (query/query-bikes
                    cache-shaped-bikes
                    {:filter {:type "comparison"
                              :field "insurance-group"
                              :op ">="
                              :value 1}})]
      (is (= #{"priced" "expensive"}
             (set (map :bike-name (get-in response [:ok :results]))))))))
