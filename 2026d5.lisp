;;; Advent of Code 2026 day 5

(in-package :aoc-2026)

(defun d3-sq-bkt-reader (stream char)
  (declare (ignore char))
  (let ((button (iterate
                  (for c = (read-char stream t nil t))
                  (until (eql c #\]))
                  (collect c result-type 'string))))
    (match button
      ((string ch)
       (lambda (digits)
         (concatenate 'string digits (string ch)))) 
      ((string #\* x) ;problem statement implies this could be multiple digits, but my input does not
       (let ((num (parse-integer (string x))))
         (lambda (digits)
           (format nil "~d"
                   (* (parse-integer digits)
                      num)))))
      ((string #\/ x) 
       (let ((num (parse-integer (string x))))
         (lambda (digits)
           (format nil "~d"
                   (floor (parse-integer digits)
                      num)))))
      ((string from #\- #\> to)
       (lambda (digits)
         (substitute to from digits)))
      ("oct"
       (lambda (digits)
         (format nil "~o" (parse-integer digits))))
      ("bksp"
       (lambda (digits)
         (subseq digits 0 (1- (length digits))))))
    ))

(defday 5
  :test-input "[9] [*9] [/2] [1->9] [oct] [bksp]"
  :parse
  ((unwind-protect
        (let ((*readtable* (copy-readtable)))
          (set-macro-character #\[ #'d3-sq-bkt-reader nil)
          (set-macro-character #\] (get-macro-character #\)))
          (iterate
            (for button in-file input)
            (collect button result-type 'vector)))
     (with-standard-io-syntax
       (setf *readtable* (copy-readtable nil)))))
  :p1 ((let ((reachables (list)))
         (declare (fixnum sum))
         (a:map-permutations ;no, need to be able to duplicate
          (lambda (comb)
            (iterate
              (with disp = "0")
              (for button in-vector comb)
              (setf disp (funcall button disp))
              (finally (incf sum (parse-integer disp)))))
          input
          :length 3
          :copy nil)
         sum)))
