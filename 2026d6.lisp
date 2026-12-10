;;; Advent of Code 2026 day 6

(in-package :aoc-2026)

(defday 6
  :test-input
  (str:lines
   "7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3")
  :parse ((let ((graph (s:dict 'eql)))
            (mapc (lambda (line)
                    (destructuring-bind (first . rest)
                        (mapcar #'parse-integer
                                (str:split "[,-]" line :regex t))
                      (a:appendf (gethash first graph (list))
                                 rest)
                      (mapc (lambda (k)
                              (s:addhash k first graph))
                            rest)))
                  input)
            graph))
  :p1 ((iterate outer
         (with q = (s:queue (first corners)))
         (with dist-map = (list (first corners) 0))
         (for distance from 1)
         (iterate (for (k v) in-hashtable input)
           (case (length v)
             (2 (in outer (collecting k into corners)))
             (3 (in outer (collecting k into edges)))))
         (until (s:queue-empty-p q))
         ()
         )))
