(ns derailed.core-test
  (:require [clojure.string :as str]
            [derailed.core :refer :all]
            [midje.sweet :refer :all]))

(def sample-csv
  (str/join "\n"
            ["user,train,type,station,at"
             "marko,8001,seen,zemun,06:24"
             "ana,8001,seen,novi-beograd,06:31"
             "ghost,9999,seen,mars,25:99"]))

(def reports (read-reports sample-csv))

(fact "stations are looked up by id"
  (:name (find-station :zemun)) => "Zemun"
  (find-station :mars) => nil)

(fact "the timetable is lazy"
  (map :number (take 3 all-trains)) => [8001 8003 8005]
  (count timetable) => 34)

(tabular
  (fact "find-train looks a train up by number"
    (find-train ?number) => ?train)
  ?number  ?train
  8003     {:number 8003 :departs 400}
  8002     nil
  9999     nil)

(tabular
  (fact "parse-clock turns HH:MM into minutes"
    (parse-clock ?text) => ?minutes)
  ?text    ?minutes
  "06:24"  384
  "25:99"  nil
  "soon"   nil)

(facts "about reading the CSV"
  (first (mapify (parse sample-csv))) => {:user "marko" :train 8001 :type :seen :station :zemun :at 384}
  (valid-report? (last (mapify (parse sample-csv)))) => falsey
  (map :user reports) => ["marko" "ana"])

(fact "->csv writes back what mapify read"
  (read-reports (->csv reports)) => reports)

(fact "the board uses the reports from the CSV"
  (first (board reports :vukov-spomenik)) => {:train 8001 :planned 396 :expected 400 :cancelled false})
