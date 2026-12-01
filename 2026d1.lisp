;;; Advent of Code 2026 day 1

(in-package :aoc-2026)

(defday 1
  :test-input
  (str:lines
   "57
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
  :p1 ())
