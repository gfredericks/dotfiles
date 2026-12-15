(ns com.gfredericks.org-agenda-test
  (:require
   [clojure.java.io :as io]
   [clojure.string :as string]
   [clojure.test :refer [are deftest is]]
   [com.gfredericks.org-agenda :as oa])
  (:import
   (java.time Duration LocalDate LocalDateTime ZonedDateTime)
   (java.nio.file Files)))

(defn lines
  [& lines]
  (apply str (mapcat vector lines (repeat \newline))))

(defn LDT [s] (LocalDateTime/parse s))
(defn LD [s] (LocalDate/parse s))

(deftest parse-org-datetime-test
  (is (= (LDT "2022-06-11T11:14:00")
         (oa/parse-org-datetime "[2022-06-11 Sat 11:14]"))))

(deftest timestamp-finder-test
  (are [format-str line out] (= out ((oa/timestamp-finder format-str) line))
    "%s" "[2022-06-11 Sat 11:14]" {:base (LDT "2022-06-11T11:14:00") :active? false}
    "%s" "<2022-06-18>" {:base (LD "2022-06-18") :active? true}
    " heyo %s.*" " heyo <2022-01-01 Sat 08:00-10:43> anything" {:base [(LDT "2022-01-01T08:00")
                                                                       (LDT "2022-01-01T10:43")]
                                                                :active? true}
    "%s" "<2022-06-18 Sat +3d>" {:repeater ["+" 3 "d"] :base (LD "2022-06-18") :active? true}
    "%s" "<2022-06-18 Sat ++3d>" {:repeater ["++" 3 "d"] :base (LD "2022-06-18") :active? true}
    "%s" "<2022-06-18 Sat 19:00 .+1w>" {:repeater [".+" 1 "w"] :base (LDT "2022-06-18T19:00") :active? true}))

(deftest make-org-link-test
  (is (= "[[file:/fake-file.org::*TODO this has an extra TODO][TODO TODO this has an extra TODO]]"
         (oa/make-org-link
          {:header "TODO this has an extra TODO"
           :file "/fake-file.org"}
          "TODO TODO this has an extra TODO")))
  (is (= "[[file:/fake-file.org::*TODO this headline has \\[brackets\\]][TODO this headline has 〚brackets〛]]"
         (oa/make-org-link
          {:header "TODO this headline has [brackets]"
           :file "/fake-file.org"}
          "TODO this headline has [brackets]"))))

(let [empty-file-attrs (make-array java.nio.file.attribute.FileAttribute 0)]
  (defn do-integration
    [filenames->contents now agenda-validator]
    (let [dir (Files/createTempDirectory "org-agenda-tests-" empty-file-attrs)
          agenda (Files/createTempFile "org-agenda-tests-" ".org" empty-file-attrs)]
      (try
        (doseq [[filename contents] filenames->contents]
          (spit (str dir "/" filename) contents))
        (oa/do-once {:directory (str dir)
                     :agenda-file (str agenda)
                     :frontlog-effort-specs (constantly [{:budget 1/3}])}
                    now)
        (-> agenda
            str
            slurp
            ;; remove ansi tags
            (string/replace #"\x1b\[.*?m" "")
            (agenda-validator))
        (finally
          (doseq [filename (keys filenames->contents)]
            (Files/delete (.resolve dir filename)))
          (Files/delete dir)
          (Files/delete agenda))))))

(deftest ordered-test
  ;; testing that ORDERED works correctly with descendents
  (do-integration
   {"only-file.org"
    (lines
     "* Hello"
     "  :PROPERTIES:"
     "  :ORDERED: t"
     "  :END:"
     "** TODO Aaa"
     "*** TODO Bbb"
     "** TODO Ccc"
     "*** TODO Ddd")}
   ;; doesn't matter
   (ZonedDateTime/of 2022 7 10 16 22 15 0 oa/CHICAGO)
   (fn [agenda]
     (is (= 1 (count (re-seq #"TODO\b" agenda))))
     (is (re-find #"Bbb" agenda)))))

(deftest calendar-reference-test
  (let [now (ZonedDateTime/of 2022 7 10 16 22 15 0 oa/CHICAGO)]
    (do-integration
     {"only-file.org"
      "* Something is happening on <2022-07-10 Sun>"}
     now
     (fn [agenda]
       ;; 2 because the link contains it as well
       (is (= 2 (count (re-seq #"Something is happening" agenda))))))
    (do-integration
     {"only-file.org"
      (lines
       "* Something is happening!"
       "But not until <2022-07-10 Sun>")}
     now
     (fn [agenda]
       (is (= 2 (count (re-seq #"Something is happening" agenda))))))))


(deftest regression-test-2022-12-23
  (let [now (ZonedDateTime/of 2022 12 23 16 22 15 0 oa/CHICAGO)]
    ;; fixing an issue with UPDATED_AT being just a date, not a
    ;; datetime
    (do-integration
     {"only-file.org"
      (lines
       "* TODO heyo heyo"
       "  :PROPERTIES:"
       "  :UPDATED_AT: [2022-12-20 Tue]"
       "  :END:")}
     now
     (fn [agenda]
       (is (re-find #"heyo heyo" agenda))))))

(deftest show-shadowed-deadlines
  (let [now (ZonedDateTime/of 2022 12 23 16 22 15 0 oa/CHICAGO)]
    (do-integration
     {"only-file.org"
      (lines
       "* TODO heyo heyo"
       "  DEADLINE: <2022-12-25 Sun>"
       "** TODO This is shadowing it")}
     now
     (fn [agenda]
       (is (re-find #"heyo heyo" agenda))))))

(deftest calendar-overlap-test
  (let [now (ZonedDateTime/of 2022 12 23 9 22 15 0 oa/CHICAGO)]
    (do-integration
     {"only-file.org"
      (lines
       "* Thing one <2022-12-23 Fri 12:00-13:00>"
       "* Thing two <2022-12-23 Fri 12:30-14:00>")}
     now
     (fn [agenda]
       (is (re-find #"!!" agenda))))
    (do-integration
     {"only-file.org"
      (lines
       "* Thing one <2022-12-23 Fri 08:00-08:30>"
       "* Thing two <2022-12-23 Fri 08:20-09:03>")}
     now
     (fn [agenda]
       ;; no indicator when it's in the past
       (is (not (re-find #"!!" agenda)))))
    (do-integration
     {"only-file.org"
      (lines
       "* Thing one <2022-12-23 Fri 12:00-13:00>")}
     now
     (fn [agenda]
       (is (not (re-find #"!!" agenda)))))))


(deftest calendar-gap-test
  (let [now (ZonedDateTime/of 2022 12 23 9 22 15 0 oa/CHICAGO)]
    (do-integration
     {"only-file.org"
      (lines
       "* Thing one <2022-12-23 Fri 12:00-13:00>"
       "* Thing two <2022-12-23 Fri 14:30-16:00>")}
     now
     (fn [agenda]
       (is (re-find #"01:30 free!" agenda))))))

(deftest deadline-daycount-test
  (let [now (ZonedDateTime/of 2022 12 23 9 22 15 0 oa/CHICAGO)]
    (do-integration
     {"only-file.org"
      (lines
       "* TODO This thing"
       "  DEADLINE: <2022-12-25 Sun>")}
     now
     (fn [agenda]
       (is (re-find #"TODO.+This thing.*\n.+in 2 days" agenda)))))
  (let [now (ZonedDateTime/of 2022 12 23 9 22 15 0 oa/CHICAGO)]
    (do-integration
     {"only-file.org"
      (lines
       "* TODO This thing"
       "  DEADLINE: <2022-12-14 Wed>")}
     now
     (fn [agenda]
       (is (re-find #".+TODO.+This thing.*\n.+9 days overdue!" agenda))))))

(deftest deadline-hiding-rules-test
  (let [now (ZonedDateTime/of 2022 12 23 9 22 15 0 oa/CHICAGO)
        deadline-section #(second (re-matches #"(?s)(.*?)══✦ FREE ✦══.*" %))]
    ;; default warning period is 14 days
    (do-integration
     {"only-file.org"
      (lines
       "* TODO This thing"
       "  DEADLINE: <2023-02-03 Fri>")}
     now
     (fn [agenda]
       (is (not (re-find #"days.+This thing" (deadline-section agenda))))))
    ;; can set a custom warning period
    (do-integration
     {"only-file.org"
      (lines
       "* TODO This thing"
       "  DEADLINE: <2022-12-30 Fri -3d>")}
     now
     (fn [agenda]
       (is (not (re-find #"7 days.+This thing" (deadline-section agenda))))))
    ;; hidden deadlines can still show up as regular TODOs
    (do-integration
     {"only-file.org"
      (lines
       "* TODO This thing"
       "  DEADLINE: <2023-02-03 Fri>"
       "  :PROPERTIES:"
       "  :BACKLOG_PRIORITY: 125"
       "  :END:")}
     now
     (fn [agenda]
       (is (re-find #"(?s)backlog.*TODO.+This thing" agenda))))))

(deftest deadline-with-scheduled-test
  (let [now (ZonedDateTime/of 2022 12 23 9 22 15 0 oa/CHICAGO)]
    (do-integration
     {"only-file.org"
      (lines
       "* TODO This thing"
       "  SCHEDULED: <2023-02-01 Wed> DEADLINE: <2023-02-03 Fri>")}
     now
     (fn [agenda]
       ;; doesn't show up at all, because the SCHEDULED date is
       ;; way in the future as well
       (is (not (re-find #"days.+This thing" agenda)))))))

(deftest todos-with-time-ranges-appear-in-calendar
  (let [now (ZonedDateTime/of 2022 12 23 9 22 15 0 oa/CHICAGO)]
    (do-integration
     {"only-file.org"
      (lines
       "* TODO This thing"
       "  <2022-12-23 Fri 12:00-13:30>")}
     now
     (fn [agenda]
       (is (re-find #"12:00-13:30: TODO This thing" agenda))))))

(deftest blocked-by-test
  (let [now (ZonedDateTime/of 2023 4 5 7 37 15 221 oa/CHICAGO)]
    (do-integration
     {"file-1.org"
      (lines
       "* TODO This one is blocked by the last one in this file"
       "  :PROPERTIES:"
       "  :BLOCKED_BY: 8cbae507-9b29-4b4a-9a55-1265c3f2b57f"
       "  :END:"
       "* TODO This one is blocked by the one in the other file"
       "  :PROPERTIES:"
       "  :BLOCKED_BY: 2d0ed083-7922-489f-b77c-8009320ec3b0"
       "  :CUSTOM_ID: 1d55b951-41d1-4876-bde8-603f086adb1e"
       "  :END:"
       "* TODO The first one is blocked by this one"
       "  :PROPERTIES:"
       "  :CUSTOM_ID: 8cbae507-9b29-4b4a-9a55-1265c3f2b57f"
       "  :END:"
       "* TODO This one DOES show up because its blocker is DONE"
       "  :PROPERTIES:"
       "  :BLOCKED_BY: 5ae318cc-ce9e-41cd-93bf-958d6432d29d"
       "  :END:"
       "* DONE See this one shouldn't be blocking anything anymore"
       "  :PROPERTIES:"
       "  :CUSTOM_ID: 5ae318cc-ce9e-41cd-93bf-958d6432d29d"
       "  :END:"
       "* TODO This one DOES show up because its blocker does not exist"
       "  :PROPERTIES:"
       "  :BLOCKED_BY: fb237be2-9ce7-43c7-981c-55a018b45974"
       "  :END:"
       "* TODO This one is blocked by another task that is blocked"
       "  :PROPERTIES:"
       "  :BLOCKED_BY: 1d55b951-41d1-4876-bde8-603f086adb1e"
       "  :END:"
       "* TODO This one blocks two different items"
       "  :PROPERTIES:"
       "  :CUSTOM_ID: 39c604ec-206b-4c6b-9453-074e5ba85a12"
       "  :END:"
       "* TODO This one is blocked by two items"
       "  :PROPERTIES:"
       "  :BLOCKED_BY: 39c604ec-206b-4c6b-9453-074e5ba85a12,1d55b951-41d1-4876-bde8-603f086adb1e"
       "  :END:"
       "* TODO This one is blocked by one done item and another undone item"
       "  :PROPERTIES:"
       "  :BLOCKED_BY: 5ae318cc-ce9e-41cd-93bf-958d6432d29d,39c604ec-206b-4c6b-9453-074e5ba85a12"
       "  :END:")
      "file-2.org"
      (lines
       "* TODO This blocker is in a different file"
       "  :PROPERTIES:"
       "  :CUSTOM_ID: 2d0ed083-7922-489f-b77c-8009320ec3b0"
       "  :END:")}
     now
     (fn [agenda]
       (is (re-find #"\[blocks 1 item\] .*The first one is blocked by this one" agenda))
       (is (re-find #"This blocker is in a different file" agenda))
       (is (not (re-find #"This one is blocked" agenda)))
       (is (re-find #"This one DOES show up because its blocker is DONE" agenda))
       (is (re-find #"This one DOES show up because its blocker does not exist" agenda))
       (is (re-find #"\[blocks 2 items\] .*This one blocks two different items" agenda))
       (is (not (re-find #"This one is blocked by two items" agenda)))
       (is (not (re-find #"This one is blocked by one done item and another undone item" agenda)))))))

(defn subsequence?
  [xs ys]
  (cond (empty? xs)
        true

        (empty? ys)
        false

        :else
        (let [[x & xs'] xs
              [y & ys'] ys]
          (if (= x y)
            (recur xs' ys')
            (recur xs ys')))))

(deftest urgency-test
  (let [today (LD "2026-08-10")
        item (fn [scheduled & [extra]]
               (merge {:scheduled (LD scheduled)} extra))]
    (is (= 6M (oa/urgency today (item "2026-08-05"))))
    (is (= 6000M (oa/urgency today
                             (item "2026-08-05" {:priority-cookie "[#A]"}))))
    (is (= 15.0M (oa/urgency today
                             (item "2026-08-05"
                                   {:properties {"URGENCY_FACTOR" "2.5"}}))))
    ;; An explicit property overrides the [#A] compatibility default.
    (is (= 12M (oa/urgency today
                           (item "2026-08-05"
                                 {:priority-cookie "[#A]"
                                  :properties {"URGENCY_FACTOR" "2"}}))))
    (is (= 1M (oa/urgency today {})))))

(deftest split-frontlog-by-effort-test
  (let [todos (for [[id minutes] [[:a 7]
                                  [:b 3]
                                  [:c 10]
                                  [:d 1]
                                  [:e 5]]]
                {:id id, :effort (Duration/ofMinutes minutes)})]
    (are [proportion chosen-ids]
        (let [[today later] (oa/split-frontlog-by-effort todos [{:budget proportion}])]
          (and (= chosen-ids (map :id today))
               (= (set (map :id todos))
                  (set (map :id (concat today later))))
               (subsequence? (map :id today)
                             (map :id todos))
               (subsequence? (map :id later)
                             (map :id todos))))
      0 [:d]
      1/5 [:b :d]
      1/4 [:b :d]
      1/3 [:a :d]
      2/5 [:a :b]
      1/2 [:a :b :d]
      2/3 [:a :b :d :e])))

(deftest future-scheduled-completions-do-not-affect-todays-queue
  (let [file (Files/createTempFile "org-agenda-future-completion-" ".org"
                                   (make-array java.nio.file.attribute.FileAttribute 0))
        now (ZonedDateTime/of 2026 10 19 2 0 0 0 oa/CHICAGO)
        today (LD "2026-10-18")
        tasks (apply lines
                     (mapcat (fn [n]
                               [(str "* TODO Task " n)
                                "  SCHEDULED: <2026-10-18 Sun>"
                                "  :PROPERTIES:"
                                "  :Effort: 0:30"
                                "  :END:"])
                             (range 3)))
        closed (fn [scheduled last-scheduled]
                 (lines "* DONE Completed early"
                        (str "  CLOSED: [2026-10-18 Sun 12:00]"
                             (when scheduled (str " SCHEDULED: " scheduled)))
                        "  :PROPERTIES:"
                        "  :Effort: 2:00"
                        (when last-scheduled (str "  :LAST_SCHEDULED: " last-scheduled))
                        "  :END:"))
        repeated (fn [last-scheduled]
                   (lines "* TODO Repeated early"
                          "  SCHEDULED: <2026-10-25 Sun +1w>"
                          "  :PROPERTIES:"
                          "  :Effort: 2:00"
                          "  :LAST_REPEAT: [2026-10-18 Sun 12:00]"
                          (when last-scheduled (str "  :LAST_SCHEDULED: " last-scheduled))
                          "  :END:"))
        agenda (fn [extra budget]
                 (spit (str file) (str tasks extra))
                 (oa/calculate-agenda
                  {(str file) (oa/agenda-data-for-file (str file) today)}
                  {:agenda-date-fn (constantly today)
                   :frontlog-effort-specs (constantly [{:budget budget}])}
                  now))
        selected-tasks (fn [a]
                         (->> (:frontlog-today a)
                              (filter :todo)
                              (mapv :header)))]
    (try
      (let [baseline (selected-tasks (agenda "" 1/2))]
        (is (= ["Task 0"] baseline))
        ;; LAST_SCHEDULED applies even when CLOSED has no SCHEDULED timestamp.
        (is (= baseline (selected-tasks (agenda (closed nil "[2026-10-19 Mon]") 1/2))))
        (is (= baseline (selected-tasks (agenda (repeated "[2026-10-19 Mon 09:00 +1w]") 1/2))))
        ;; With no usable property, preserve the existing completion behavior.
        (is (= 3 (count (selected-tasks (agenda (closed nil nil) 1/2)))))
        (is (= 3 (count (selected-tasks (agenda (closed nil "unknown") 1/2)))))
        (is (= 3 (count (selected-tasks (agenda (repeated nil) 1/2)))))
        ;; Completed work scheduled today or earlier remains in the budget.
        (doseq [date ["[2026-10-18 Sun]" "[2026-10-17 Sat]"]]
          (is (= 3 (count (selected-tasks (agenda (closed nil date) 1/2)))))
          (is (= 3 (count (selected-tasks (agenda (repeated date) 1/2))))))
        ;; The existing SCHEDULED-based exclusion still works without the property.
        (is (= baseline (selected-tasks (agenda (closed "<2026-10-19 Mon>" nil) 1/2))))
        ;; A fixed budget also shouldn't be consumed by a future completion.
        (is (= (selected-tasks (agenda "" (Duration/ofMinutes 60)))
               (selected-tasks (agenda (closed nil "[2026-10-19 Mon]")
                                       (Duration/ofMinutes 60))))))
      (finally
        (Files/delete file)))))

(deftest agenda-frontlog-section-excluded-from-effort-queue
  (let [now (ZonedDateTime/of 2023 4 5 7 37 15 0 oa/CHICAGO)
        header-line (fn [title]
                      (format "═════════✦ %s ✦═════════" title))
        section-text (fn [agenda title next-title]
                       (let [header (header-line title)
                             start (.indexOf agenda header)]
                         (is (not= -1 start)
                             (format "Missing %s header" title))
                         (let [after (+ start (count header) 1)
                               end (if next-title
                                     (let [next-header (header-line next-title)
                                           idx (.indexOf agenda next-header)]
                                       (is (not= -1 idx)
                                           (format "Missing %s header" next-title))
                                       idx)
                                     (count agenda))]
                           (subs agenda after end))))]
    (do-integration
     {"only-file.org"
      (lines
       "* TODO Hidden from queue"
       "  :PROPERTIES:"
       "  :Effort: 0:30"
       "  :AGENDA_FRONTLOG_SECTION: Special"
       "  :END:"
       "* TODO Normal item"
       "  :PROPERTIES:"
       "  :Effort: 0:15"
       "  :END:")}
     now
     (fn [agenda]
       (let [today (section-text agenda "TODAY" "CALENDAR")
             later (section-text agenda "LATER" "TRIAGE")]
         (is (re-find #"TODO .*Normal item" today))
         (is (not (re-find #"Hidden from queue" today)))
         (is (not (re-find #"Hidden from queue" later))))))))

(deftest configurable-agenda-date-test
  (let [now (ZonedDateTime/of 2026 10 19 2 59 0 0 oa/CHICAGO)
        date-fn (fn [now] (if (< (.getHour now) 3)
                            (.minusDays (.toLocalDate now) 1)
                            (.toLocalDate now)))
        seen (atom [])
        cfg {:agenda-date-fn date-fn
             :frontlog-effort-specs (fn [date]
                                      (swap! seen conj date)
                                      [{:budget 0}])}]
    (is (= (LD "2026-10-18") (:today-date (oa/calculate-agenda {} cfg now))))
    (is (= [(LD "2026-10-18")] @seen))
    (is (= (LD "2026-10-19")
           (:today-date (oa/calculate-agenda {} cfg (.plusMinutes now 1)))))
    (is (= (LD "2026-10-19")
           (:today-date (oa/calculate-agenda {} (dissoc cfg :agenda-date-fn) now))))
    ;; The one-shot path must parse files using the same agenda date.
    (let [dir (Files/createTempDirectory "org-agenda-date-" (make-array java.nio.file.attribute.FileAttribute 0))
          file (.resolve dir "test.org")
          output (Files/createTempFile "org-agenda-date-" ".org" (make-array java.nio.file.attribute.FileAttribute 0))]
      (try
        (spit (str file) "* Event <2026-10-18 Sun>\n")
        (oa/do-once (assoc cfg :directory (str dir) :agenda-file (str output)) now)
        (is (re-find #"Event" (slurp (str output))))
        (finally
          (Files/delete file)
          (Files/delete dir)
          (Files/delete output))))))

(deftest frontlog-effort-specs-test
  (let [mk (fn [id minutes tags]
             {:id id :effort (Duration/ofMinutes minutes) :own-tags (set tags)})
        home (mk :home 30 ["home-only"])
        away (mk :away 30 [])
        specs [{:budget (Duration/ofMinutes 30)}
               {:budget (Duration/ofHours 2)
                :item-allowed? #(not (contains? (:own-tags %) "home-only"))}]]
    (is (= [[:away :home] []]
           (mapv #(mapv :id %) (oa/split-frontlog-by-effort [away home] specs))))
    (is (= [[:home] [:away]]
           (mapv #(mapv :id %)
                 (oa/split-frontlog-by-effort
                  [(assoc home :deadline true) away]
                  [{:budget (Duration/ZERO)}]))))
    (is (= [[:away] [:home]]
           (mapv #(mapv :id %)
                 (oa/split-frontlog-by-effort
                  [away (assoc home :deadline true)]
                  [{:budget (Duration/ofMinutes 30)
                    :item-allowed? #(not (contains? (:own-tags %) "home-only"))}]))))
    (is (= [[] [:home]]
           (mapv #(mapv :id %)
                 (oa/split-frontlog-by-effort
                  [(assoc home :priority-cookie "[#A]")]
                  [{:budget 0 :item-allowed? #(not (contains? (:own-tags %) "home-only"))}]))))
    (is (= [[:away] []]
           (mapv #(mapv :id %)
                 (oa/split-frontlog-by-effort [away] [{:budget 1/2}]))))
    (is (= [[:home] []]
           (mapv #(mapv :id %)
                 (oa/split-frontlog-by-effort [home] [{:budget (Duration/ZERO)}]))))
    (is (thrown? clojure.lang.ExceptionInfo
                 (oa/split-frontlog-by-effort [home] [{:budget 2}])))))

(deftest five-minute-budget-with-earlier-eligible-item-test
  (let [mk (fn [id minutes]
             {:id id :effort (Duration/ofMinutes minutes) :own-tags #{}})
        earlier (mk :earlier 3)
        three (mk :three 3)
        two (mk :two 2)
        ids (fn [budget todos]
              (mapv #(mapv :id %)
                    (oa/split-frontlog-by-effort
                     todos [{:budget (Duration/ofMinutes budget)
                             :item-allowed? #(not (contains? (:own-tags %) "agenda_context_home"))}])))]
    ;; Two eligible tasks really do fit in five minutes in isolation.
    (is (= [[:three :two] []] (ids 5 [three two])))
    ;; A preceding eligible three-minute task takes priority. All three
    ;; cannot appear together until the budget reaches eight minutes.
    (is (= [[:earlier :two] [:three]] (ids 5 [earlier three two])))
    (is (= [[:earlier :three :two] []] (ids 8 [earlier three two])))))


(deftest recursive-display-parent-header-test
  (let [file (Files/createTempFile "org-agenda-parents-" ".org"
                                   (make-array java.nio.file.attribute.FileAttribute 0))]
    (try
      (spit (str file)
            (lines
             "* TODO [#A] Top :example:"
             "  :PROPERTIES:"
             "  :DISPLAY_PARENT_HEADER: t"
             "  :END:"
             "** TODO Parent :example:"
             "   :PROPERTIES:"
             "   :DISPLAY_PARENT_HEADER: t"
             "   :END:"
             "*** TODO Child"
             "    :PROPERTIES:"
             "    :DISPLAY_PARENT_HEADER: t"
             "    :END:"
             "**** TODO Leaf"
             "     :PROPERTIES:"
             "     :DISPLAY_PARENT_HEADER: t"
             "     :END:"
             "*** TODO Stopper"
             "**** TODO Stopped child"
             "     :PROPERTIES:"
             "     :DISPLAY_PARENT_HEADER: t"
             "     :END:"
             "*** TODO No opt-in"))
      (let [items (->> (oa/all-sections (.toFile file))
                       (mapcat #(oa/parse-section-for-agenda* % (str file) (LD "2026-01-01"))))
            headers (into {} (map (juxt :header :agenda-header)) items)]
        (is (= {"Top" "Top"
                "Parent" "Parent  ⬤  Top"
                "Child" "Child  ⬤  Parent  ⬤  Top"
                "Leaf" "Leaf  ⬤  Child  ⬤  Parent  ⬤  Top"
                "Stopper" "Stopper"
                "Stopped child" "Stopped child  ⬤  Stopper"
                "No opt-in" "No opt-in"}
               headers)))
      (finally
        (Files/delete file)))))
