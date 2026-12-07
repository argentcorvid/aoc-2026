;;; Advent of Code 2026 day 5

(in-package :aoc-2026)

(defun d5-sq-bkt-reader (stream char)
  (declare (ignore char))
  (let ((button (iterate
                  (for c = (read-char stream t nil t))
                  (until (eql c #\]))
                  (collect c result-type 'string))))
    (match button
      ((string ch)
       (lambda (digits)
         (if (string= digits "0")
             (string ch)
             (concatenate 'string digits (string ch))))) 
      ((string* #\* x) ;problem statement implies this could be multiple digits, but my input does not
       (let ((num (parse-integer (string x))))
         (lambda (digits)
           (format nil "~d"
                   (* (parse-integer digits)
                      num)))))
      ((string* #\/ x) 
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
         (if (= (length digits) 1)
             "0"
             (subseq digits 0 (1- (length digits)))))))))

(defun d5-button-presses (in-list length)
  (iterate 
    (for number from 1 to length)
    (nconcing (apply #'a:map-product #'list (make-list number :initial-element in-list)))))

(defun d5-do-presses (press-list &optional (initial-display "0"))
  (iterate
    (with out = (copy-seq initial-display))
    (for f in press-list)
    (setf out (funcall f out))
    (finally (return out))))

(defday 5
  :test-input "[9] [*9] [/2] [1->9] [oct] [bksp]"

  :p1-test ((let ((buttons (with-input-from-string (s %test-input%)
                             (day-5-parse s))))
              (= (day-5-p1 buttons)
                 %p1-expect%)))
  :p1-test-expected 4268

  :parse
  ((let ((*readtable* (copy-readtable)))
     (set-macro-character #\[ #'d5-sq-bkt-reader nil)
     (set-macro-character #\] (get-macro-character #\)))
     (iterate
       (for button in-stream input)     ;defaults to (read)
       (collect button))))

  :p1 ((iterate
         (for button-comb in (d5-button-presses input 3))
         (adjoining (parse-integer (d5-do-presses button-comb)))))

  :p2 ((let ((cont t) ;;https://old.reddit.com/r/adventofcode/comments/1yd9869/2026_day_5_solutions/19tnz07nztrfk/
                      )
         (iterate
           (with seen = (s:dict "0" t))
           (while cont)
           (setf cont nil)
           (iterate
             (for button in input)
             (loop :for s :being :the :hash-keys :of seen
                   :for num := (funcall button s)
                   :when (< (length num) 4)
                     :do (unless (gethash num seen)
                           (setf cont t)
                           (setf (gethash num seen) t)))
             ;; (iterate
             ;;   (for (s nil) in-hashtable seen)
             ;;   (when (numberp s) (break)) ;; i dont know why this is happening
             ;;   (for num = (funcall button s))
             ;;   (when (> (length num) 4)
             ;;     (next-iteration))
             ;;   (unless (gethash num seen)
                 
             ;;     (setf cont t)
             ;;     (setf (gethash num seen) t)))
             )
           (finally (return (mapcar #'parse-integer (a:hash-table-keys seen))))))))


(defun day-5-p1-run ()
  (with-open-file (f *day5input*)
    (reduce '+ (day-5-p1 (day-5-parse f)))))

(defun day-5-p2-run ()
  (with-open-file (f *day5input*)
    (reduce '+ (day-5-p2 (day-5-parse f)))))
