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
  :parse ((sort (a:hash-table-alist
                      (s:frequencies
                       (mapcar #'parse-integer input)))
                     #'>
                     :key #'cdr))
  :p1 ((reduce #'*
               input
               :key #'car
               :end 3))
  :p1-test-expected 186276
  :p1-test ((= %p1-expect% (day-1-p1 (day-1-parse %test-input%))))
  :p2 ((reduce #'*
               (reverse input)
               :key #'car
               :end 3))
  :p2-test-expected 193050
  :p2-test ((= %p2-expect% (day-1-p2 (day-1-parse %test-input%)))))


(let ((ip (day-1-parse (uiop:read-file-lines *day1input*))))
  (defun day-1-p1-run ()
    (day-1-p1 ip))

  (defun day-1-p2-run ()
    (day-1-p2 ip)))

(defun d1-alternate (input-lines &aux bins)
  (dolist (l input-lines)
    (let* ((n (parse-integer l))
           (b (assoc n bins)))
      (if b
          (incf (cdr b))
          (setf bins (acons n 1 bins)))))
  (values (reduce #'* (s:bestn 3 bins #'> :key #'cdr) :key #'car)
          (reduce #'* (s:bestn 3 bins #'< :key #'cdr) :key #'car)))
