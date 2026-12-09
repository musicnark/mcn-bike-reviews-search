(ns mcn.query
  (:require [clojure.string :as string]
            [mcn.util :as util]))

(defn parse-number [value]
  (cond
    (number? value)
    value
    (string? value)
    (let [normalized (util/normalize-display-value value)]
      (when (string? normalized)
        (let [cleaned (string/replace normalized #"," "")]
          (when-let [match (re-find #"-?\d+(\.\d+)?" cleaned)]
            (Double/parseDouble (first match))))))
    :else
    nil))

(def operators
  {"<" <
   ">" >
   "<=" <=
   ">=" >=
   "=" ==})

(defn compare-field [bike {:keys [field op value]}]
  (let [field-key (keyword field)
        actual-value (get bike field-key)
        actual-number (parse-number actual-value)
        target-number (parse-number value)
        operator (get operators op)]
    (boolean
     (and operator
          actual-number
          target-number
          (operator actual-number target-number)))))

(defn matches? [bike query]
  (case (:type query)
    "comparison"
    (compare-field bike query)

    "and"
    (every? #(matches? bike %) (:clauses query))

    "or"
    (boolean
     (some #(matches? bike %) (:clauses query)))

    "not"
    (not (matches? bike (:clause query)))

    false))

(defn sort-value [bike field]
  (parse-number (get bike (keyword field))))

(defn sort-results
  "Sort by numeric field. Unavailable/nil values always sort last."
  [results {:keys [field direction]}]
  (let [desc? (= direction "desc")
        decorated (map (fn [bike]
                         {:bike bike :v (sort-value bike field)})
                       results)
        present (filter #(some? (:v %)) decorated)
        absent (filter #(nil? (:v %)) decorated)
        cmp (if desc?
              #(- (compare (:v %1) (:v %2)))
              #(compare (:v %1) (:v %2)))]
    (mapv :bike (concat (sort cmp present) absent))))

(defn query-bikes [bikes {:keys [filter sort limit]}]
  (let [matches
        (->> bikes
             (keep (fn [[bike-id result]]
                     (when-let [bike (:ok result)]
                       ;; Normalise before filter/sort so cache-shaped raw values
                       ;; (whitespace, "-", stringified Enlive) don't skew results.
                       (let [bike (util/normalize-display-value bike)]
                         (when (matches? bike filter)
                           (assoc bike :id bike-id))))))
             vec)

        sorted-results
        (if sort
          (vec (sort-results matches sort))
          matches)

        limited-results
        (if limit
          (vec (take limit sorted-results))
          sorted-results)]

    {:ok {:results limited-results
          :count (count limited-results)
          :total-matches (count matches)}}))
