;;; Advent of Code 2026 day 2
;;; cycle through roygbv
;;; start on r
;;; input is string of next one to land on
;;; output is total number of letters passed over

;;; part 2: consume the steps such that the greatest distance is taken each time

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
                   %p1-expect%))
  :p2 ((let (bins
             (pos 0)
             (total-steps 0))
         (iterate
           (for c in-vector input)
           (for n = (d2-letter-to-num c))
           (for b = (assoc n bins))
           (if (and n b)
               (incf (cdr b))
               (setf bins (acons n 1 bins))))
         ;; find key in bins that will move the most steps from pos
         ;; remove it from bins to prevent repeats
         ;; increment pos and steps that many steps
         ;; increment steps (* 6 (- value 1)
         (loop
           (when (null bins)
             (return total-steps))
           (let ((inst (iterate
                         (for b in bins)
                         (finding b maximizing (d2-steps pos (car b))))))
             (setq bins (remove inst bins))
             (destructuring-bind (target . times)
                 inst
               (let ((steps (d2-steps pos target)))
                 (setq pos (mod (+ pos steps) 6))
                 (setq total-steps (+ total-steps steps)))
               (incf total-steps (* 6 (1- times))))))))

  :p2-test ((let ((ip '("vrvbvg"
                        "groovyyoyo"
                        "roygbvroygbvroygbv")))
              (every #'=
                     (mapcar #'day-2-p2 ip)
                     %p2-expect%)))

  :p2-test-expected (list 33 55 103))


(defun day-2-p1-run ()
  (day-2-p1 (s:slice (uiop:read-file-string *day2input*) 0 -1))) 

(defun day-2-p2-run ()
  (day-2-p2 (s:slice (uiop:read-file-string *day2input*) 0 -1)))
