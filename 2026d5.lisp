;;; Advent of Code 2026 day 5

(in-package :aoc-2026)

(defun d3-sq-bkt-reader (stream char)
  (declare (ignore char))
  (let ((button (iterate
                  (for c = (read-char stream t nil t))
                  (until (eql c #\]))
                  (collect c into str)
                  (finally (coerce str 'string)))))
    (macrolet
       ((append (num)
          `(lambda (digits)
             (str:concat digits ,num)))
        (mult (num)
          `(lambda (digits)
             (format nil "~d"
                     (* (parse-integer digits)
                        ,num))))
        (div (num)
          `(lambda (digits)
             (format nil "~d"
                     (floor (parse-integer digits)
                            ,num))))
        (repl (from to)
          `(lambda (digits)
             (str:replace-all ,from ,to digits)))
        (oct ()
          `(lambda (digits)
             (format nil "~o" digits)))
        (bksp ()
          `(lambda (digits)
             (s:slice digits 0 -1))))
      (trivia:match button
        (ppcre "(\\d)"
               (append g1));what is syntax?
        (string * (mult rest))
        (string / (div rest))
        (ppcre "(\\d)->(\\d)"
               (repl g1 g2))
        (string "oct"
                (oct))
        (string "bksp"
                (bksp)))
      )))

(defday 5
  :test-input "[9] [*9] [/2] [1->9] [oct] [bksp]"
  :parse
  ()
  :p1 ())
