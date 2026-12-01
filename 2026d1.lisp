;;; Advent of Code 2026 day 1

(in-package :aoc-2026)

(defday 1
  :test-input
  (str:lines "57
57
55
57
76
78
57
45
43
78
43
76
43
78
57
45
57
76
43
43
76")
  :parse ((mapcar #'parse-integer input))
  :p1 ((reduce #'*
               (sort (a:hash-table-alist
                      (s:frequencies (day-1-parse input)))
                     #'>
                     :key #'cdr)
               :key #'car
               :end 3))
  :p1-test-expected 186276
  :p1-test ((= %p1-expect% (day-1-p1 %test-input%)))
  :p2 ((reduce #'*
               (sort (a:hash-table-alist
                      (s:frequencies (day-1-parse input)))
                     #'<
                     :key #'cdr)
               :key #'car
               :end 3))
  :p2-test-expected 193050
  :p2-test ((= %p2-expect% (day-1-p2 %test-input%))))



(defun day-1-p1-run ()
  (day-1-p1 (uiop:read-file-lines *day1input*)))

(defun day-1-p2-run ()
  (day-1-p2 (uiop:read-file-lines *day1input*)))
