;;; Advent of Code 2026 day 6
;;; https://old.reddit.com/r/adventofcode/comments/1ye1n5c/2026_day_6_solutions/19tpdcuvw7s0y/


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
  
  :p1 ( (multiple-value-bind (corners edges)
            (iterate (for (k v) in-hashtable input)
              (case (length v)
                (2 (collecting k into corners))
                (3 (collecting k into edges)))
              (finally (return (values corners edges))))
          (declare (ignorable edges))
          (let* ((corner-a (first corners))
                 (dist-from-corner-a (d6-bfs input corner-a))
                 (corner-b (a:extremum corners #'<
                                       :key (lambda (k)
                                              (gethash k dist-from-corner-a))
                                       :start 1))
                 (grid-width (gethash corner-b dist-from-corner-a))
                 (dist-from-corner-b (d6-bfs input corner-b))
                 (grid-with-coords (s:dict)))
            (maphash (lambda (num _)
                       (declare (ignore _))
                       (let ((d-a (gethash num dist-from-corner-a))
                             (d-b (gethash num dist-from-corner-b)))
                         (setf (gethash (cons (floor (+ d-a (- d-b) grid-width) 2)
                                              (floor (+ d-a d-b (- grid-width)) 2))
                                        grid-with-coords)
                               num)))
                     input)
            (gethash (cons (floor grid-width 2)
                           (floor grid-width 2))
                     grid-with-coords)))))

(defun d6-bfs (connection-map start )
  (iterate
    (with q = (list start))                         ;(s:queue start)
    (with dist-map = (s:dict 'eql start 0))
    (for distance from 1)
    (until (null q)) ;(s:queue-empty-p q)
    (setf q (set-difference
             (reduce #'union q
                     :key (lambda (k)
                            (gethash k connection-map)))
             (a:hash-table-keys dist-map)))

    (iter (for k in q)
      (setf (gethash k dist-map) distance))

    ;; (s:maphash-into dist-map (lambda (k) (values k distance)) q)

    ;; (mapc (lambda (k)
    ;;         (setf (gethash k dist-map) distance))
    ;;       q)
    (finally (return dist-map))))
