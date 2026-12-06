(ns derailed.core-test
  (:require [derailed.core :refer :all]
            [midje.sweet :refer :all]))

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

(fact "the board still works with the longer timetable"
  (first (board reports :vukov-spomenik)) => {:train 8001 :planned 396 :expected 400 :cancelled false})
