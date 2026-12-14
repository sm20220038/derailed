(ns derailed.core
  (:require [clojure.java.io :as io]
            [clojure.string :as str]))

(def zemun {:id :zemun :name "Zemun" :offset 10})

(def stations
  [{:id :batajnica :name "Batajnica" :offset 0}
   {:id :zemun :name "Zemun" :offset 10}
   {:id :novi-beograd :name "Novi Beograd" :offset 16}
   {:id :vukov-spomenik :name "Vukov Spomenik" :offset 26}
   {:id :ovca :name "Ovča" :offset 41}])

(def station-index
  (into {} (map (fn [station] [(:id station) station]) stations)))

(def train {:number 8001 :departs 370})

(def last-departure (* 23 60))

(defn next-train
  [train]
  {:number (+ (:number train) 2)
   :departs (+ (:departs train) 30)})

(def all-trains (iterate next-train train))

(def timetable
  (take-while #(<= (:departs %) last-departure) all-trains))

(def report {:user "marko"
             :train 8001
             :type :seen
             :station :zemun
             :at 384})

(defn scheduled-time
  [train station]
  (+ (:departs train) (:offset station)))

(defn report-delay
  [report train station]
  (- (:at report) (scheduled-time train station)))

(defn average
  [numbers]
  (quot (reduce + numbers) (count numbers)))

(defn cancelled?
  [cancel-reports]
  (>= (count (set (map :user cancel-reports))) 2))

(defn expected-arrival
  [train station delay]
  (+ (scheduled-time train station) delay))

(defn find-station
  [id]
  (get station-index id))

(defn- find-train*
  [number]
  (loop [trains timetable]
    (let [train (first trains)]
      (cond
        (nil? train) nil
        (= (:number train) number) train
        :else (recur (rest trains))))))

(def find-train (memoize find-train*))

(defn clock
  [minutes]
  (format "%02d:%02d" (quot minutes 60) (mod minutes 60)))

(defn parse-clock
  [s]
  (let [parts (str/split (or s "") #":")]
    (when (= 2 (count parts))
      (let [h (parse-long (first parts))
            m (parse-long (second parts))]
        (when (and h m (<= 0 h 23) (<= 0 m 59))
          (+ (* 60 h) m))))))

(def report-keys [:user :train :type :station :at])

(def conversions
  {:user str/trim
   :train parse-long
   :type keyword
   :station keyword
   :at parse-clock})

(def unconversions
  {:user identity
   :train str
   :type name
   :station name
   :at clock})

(defn convert
  [conversion-map report-key value]
  ((get conversion-map report-key) value))

(defn parse
  [csv]
  (map #(str/split % #",") (rest (str/split-lines csv))))

(defn mapify
  [rows]
  (map (fn [row]
         (reduce (fn [report [report-key value]]
                   (assoc report report-key (convert conversions report-key value)))
                 {}
                 (map vector report-keys row)))
       rows))

(defn ->csv
  [reports]
  (str/join "\n"
            (cons (str/join "," (map name report-keys))
                  (map (fn [report]
                         (str/join "," (map #(convert unconversions % (get report %))
                                            report-keys)))
                       reports))))

(def validators
  {:user #(and (string? %) (not (str/blank? %)))
   :train find-train
   :type #{:seen :cancelled}
   :station station-index
   :at #(and (integer? %) (<= 0 % 1439))})

(defn valid-report?
  [report]
  (every? (fn [[report-key valid?]] (valid? (get report report-key))) validators))

(defn read-reports
  [csv]
  (filter valid-report? (mapify (parse csv))))

(defn reports-for
  [reports train-number type]
  (filter #(and (= (:train %) train-number) (= (:type %) type)) reports))

(defn delay-of
  [report]
  (report-delay report (find-train (:train report)) (find-station (:station report))))

(defn believable?
  [report]
  (< -3 (delay-of report) 90))

(defn estimated-delay
  [reports train-number]
  (let [delays (map delay-of (filter believable? (reports-for reports train-number :seen)))]
    (if (empty? delays) 0 (average delays))))

(defn suspicious-reports
  [reports]
  (filter (complement believable?) (filter #(= (:type %) :seen) reports)))

(defn latest-reports
  [reports n]
  (take n (reverse (sort-by :at reports))))

(defn board
  [reports station-id]
  (let [station (find-station station-id)]
    (map (fn [train]
           {:train (:number train)
            :planned (scheduled-time train station)
            :expected (expected-arrival train station (estimated-delay reports (:number train)))
            :cancelled (cancelled? (reports-for reports (:number train) :cancelled))})
         timetable)))

(defn -main
  [& args]
  (let [csv (slurp (io/resource "reports.csv"))
        reports (read-reports csv)]
    (println "should be at Zemun:" (scheduled-time train zemun))
    (println "marko says it is late:" (report-delay report train zemun) "min")
    (println "trains today:" (count timetable))
    (println "reports loaded:" (count reports) "rejected:" (- (count (parse csv)) (count reports)))
    (println "board at Vukov Spomenik:" (take 3 (board reports :vukov-spomenik)))
    (println "ignored reports:" (map :user (suspicious-reports reports)))
    (println "latest 2 reports:" (map :user (latest-reports reports 2)))))
