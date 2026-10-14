(ns mcn.util
  (:require [clojure.string :as string]))

(defn clean-keyword [s]
  (-> s
      string/trim
      (string/replace #":" "")
      string/lower-case
      (string/replace #" " "-")
      (string/replace #"1/4" "quarter")
      (string/replace #"/" "-")
      keyword))

;; TODO make this more robust
(defn url? [s]
  (try
    (some? (java.net.URL. s))
    (catch Exception _ false)))

(defn strip-bom
  "Strips the byte-order mark from the beginning of string `s`, in preparation for XML parsing."
  [s]
  (if (.startsWith s "\uFEFF")
    (subs s 1)
    s))

;; TODO improve parsing logic
(defn clean-bike-name [s]
  (when (url? s)
    (-> s
        (string/split #"bike-reviews/")
        second
        (string/replace #"/" " ")
        string/trim
        (string/replace #" " "-"))))

(defn first-token [s]
  (let [i (.indexOf s " ")]
    (if (neg? i)
      s
      (subs s 0 i))))

(defn ok? [res] (contains? res :ok))
(defn err? [res] (contains? res :err))

(defn bind
  "Binds the the value inside `{:ok value}` to the function `f`, or propagates an error of this shape:
  `{:err {:type :foo
          :message \"bar\"}}`"
  [res f]
  (if (ok? res)
    (f (:ok res))
    res))



(defn enlive-text
  "Extract plain text from Enlive node content, ignoring nested element maps
  (e.g. :br and insurance quote links so only the facts value remains)."
  [x]
  (cond
    (nil? x) ""
    (string? x) x
    ;; Skip nested tags entirely — do not pull link/button label text.
    (map? x) ""
    (sequential? x) (string/trim (apply str (map enlive-text x)))
    :else (str x)))

(defn- strip-stringified-enlive
  "Drop stringified Enlive maps accidentally embedded via (apply str content)."
  [s]
  (let [idx (.indexOf ^String s "{:tag")]
    (if (neg? idx)
      s
      (string/trim (subs s 0 idx)))))

(defn- clean-string-value
  [s]
  (let [s (-> s
              string/trim
              strip-stringified-enlive
              (string/replace #"(?i)<[^>]+>" "")
              string/trim)]
    (when-not (or (empty? s)
                  (= s "-")
                  (= s "—")
                  (= s "N/A")
                  (= s "n/a"))
      s)))

(defn normalize-display-value
  "Trim strings, map unavailable markers like \"-\" to nil, strip HTML, and
  remove stringified Enlive debris from malformed cache/source values."
  [v]
  (cond
    (nil? v) nil
    (string? v) (clean-string-value v)
    (map? v) (into {} (map (fn [[k val]] [k (normalize-display-value val)]) v))
    (vector? v) (mapv normalize-display-value v)
    (seq? v) (map normalize-display-value v)
    :else v))
