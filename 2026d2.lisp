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

(defun d2-steps (from to)
  (declare ((mod 12) from to)
           (values (mod 7)))
  (when (<= to from)
    (incf to 6))
  (- to from))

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
  :p1 ((iterate
         (for ch in-vector input)
         (for pos initially 0 then (mod (+ pos steps) 6))
         (for steps = (d2-steps pos (d2-letter-to-num ch)))
         (summing steps)))
  :p1-test ((every #'=
                   (mapcar #'day-2-p1 %test-input%)
                   %p1-expect%)))

(defun day-2-p1-run ()
  (day-2-p1 (s:slice (uiop:read-file-string *day2input*) 0 -1)))
