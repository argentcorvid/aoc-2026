;;; Advent of Code 2026 day 2
;;; cycle through roygbv
;;; start on r
;;; input is string of next one to land on
;;; output is total number of letters passed over

(in-package :aoc-2026)

(defun d2-letter-to-num (char)
  (declare (character char)
           (values (or null (integer 0 5))))
  (position char "roygbv"))

(defday 2
  :test-input
  (list "obbvb"
        "roygbv"
        "vbgyor"
        "vvvvvv")
  :p1-test-expected
  (list 16
        11
        30
        35)
  :parse ()
  :p1 ())
