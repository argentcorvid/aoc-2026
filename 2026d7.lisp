;;; Advent of Code 2026 day 7

(in-package :aoc-2026)

(defday 7
  :test-input
  (str:lines
   "A is at 10606,13707
B is +17,-161 from A
C is -91,+60 from D
E is at 10379,13888
G is +0,-0 from H
SHOVEL is between F and C
F is at 9960,13817
D is between E and B")

  :parse ((iterate
            (for line in input)
            (with conns = (make-hash-table :size (length input)))
            (for (pt . def) = (str:split #\space line))
            (setf (gethash (a:make-keyword pt) conns)
                  (cond ((search "at" line)
                         (apply #'complex (mapcar #'parse-integer
                                                  (str:split #\, (third def)))))
                        ((search "between" line)
                         (list :b
                               (a:make-keyword (third def))
                               (a:make-keyword (fifth def))))
                        ((search "from" line)
                         (list :f
                               (apply #'complex (mapcar #'parse-integer
                                                        (str:split #\, (second def))))
                               (a:make-keyword (fourth def))))))
            (finally (return conns))))

  :p1 ;; given SHOVEL, walk connections, return coords
  ((let ((p (get-posn input :shovel t)))
     (fresh-line)
     (princ "SHOVEL: ")
     (princ (realpart p))
     (princ ",")
     (princ (imagpart p)))))

(defun parse-complex (string-in)
  (let ((comma-pos (position #\, string-in)))
    (complex (parse-integer string-in :start 0 :end comma-pos)
             (parse-integer string-in :start (1+ comma-pos)))))


;;; https://old.reddit.com/r/adventofcode/comments/1yeuk5m/2026_day_7_solutions/19ts5hb0z7erk/
(defun d7-p2-parse (input-lines)
  (iterate
    (with known-points = (s:dict))
    (with midpoints = (s:dict))
    (with outsides = (s:dict))
    (with relatives = (s:dict))
    (for line in input-lines)
    (for (pt nil . def) = (str:split #\space line))
    (setf pt (a:make-keyword pt))
    (match def
      ((list "at" pos)
       (setf (gethash pt known-points)
             (parse-complex pos)))
      ((list "between" pt-a _ pt-b)
       (let ((pt-a (a:make-keyword pt-a))
             (pt-b (a:make-keyword pt-b)))
         (s:addhash pt
                    (list pt-a pt-b)
                    midpoints)
         (s:addhash pt
                    (list pt-b pt-a)
                    midpoints)
         (s:addhash pt-a
                    (list pt pt-b)
                    outsides)
         (s:addhash pt-b
                    (list pt pt-a)
                    outsides)))
      
      ((list dist "from" pt-b)
       (let ((dist (parse-complex dist))
             (pt-b (a:make-keyword pt-b)))
         (s:addhash pt
                    (list dist pt-b)
                    relatives)
         (s:addhash pt-b
                    (list (- dist) pt)
                    relatives))))
    (finally (return (d7-reconstruct known-points
                                     midpoints
                                     outsides
                                     relatives)))))

(defun d7-reconstruct (known-points midpoints outsides relatives)
  (let ((known-points (a:copy-hash-table known-points))
        changes-made)
    (macrolet ((do-pairs (table label-a-name label-b-name label-c-name &body body)
                 (let ((body-b (intern (subseq (symbol-name label-b-name) 0 1)))
                       (body-c (intern (subseq (symbol-name label-c-name) 0 1))))
                   `(iterate
                      (for (,label-a-name pairs-list) in-hashtable ,table)
                      (unless (gethash ,label-a-name known-points)
                        (iterate
                          (for (,label-b-name ,label-c-name) in pairs-list)
                          (a:when-let ((,body-b (gethash ,label-b-name known-points))
                                       (,body-c (gethash ,label-c-name known-points)))
                            (setf (gethash ,label-a-name known-points)
                                  ,@body)))
                        (setf changes-made t))))) )
      (flet ((relatives ()
               (iterate
                 (for (from-label dist-list) in-hashtable relatives)
                 (a:when-let (from (gethash from-label known-points))
                   (iterate
                     (for (dist to-label) in dist-list)
                     (unless (gethash to-label known-points)
                       (setf (gethash to-label known-points)
                             (+ from dist))))
                   (setf changes-made t))))
             (midpoints ()
               (do-pairs midpoints midpoint-label a-label b-label
                 (/ (+ a b) 2)))
             (outsides ()
               (do-pairs outsides a-label midpoint-label b-label
                 (+ m (- m b))))
             (parallelograms ()
               (iter (for (mid-a-label a-pair-list) in-hashtable midpoints)
                 (unless (gethash mid-a-label known-points)
                   (iter (for (end1-a-label end2-a-label) in a-pair-list)
                     (iter (for (dist1 end1-b-label) in (gethash end1-a-label relatives))
                       (iter (for (dist2 end2-b-label) in (gethash end2-a-label relatives))
                         (when (= dist1 dist2)
                           (iter (for (mid-b-label x) in (gethash end1-b-label outsides))
                             (when (and (eql x end1-b-label)
                                        (not (gethash mid-b-label known-points)))
                               (let ((refpt (gethash mid-a-label known-points)))
                                 (setf (gethash mid-b-label known-points)
                                       (+ refpt dist1))
                                 (setf changes-made t)))))))))))
             (betweens ()
               (iter (for (nil outside-list) in-hashtable outsides)
                 (iter (for (mid1-label end1-label) in outside-list)
                   (iter (for (mid2-label end2-label) in outside-list)
                     (unless (and (eq end1-label end2-label)
                                  (not (eq mid1-label mid2-label))
                                  (gethash mid1-label known-points)
                                  (not (gethash mid2-label known-points)))
                       (setf (gethash mid2-label known-points)
                             (gethash mid1-label known-points))
                       (setf changes-made t))
                     (unless (and (eq mid1-label mid2-label)
                                  (not (eq end1-label end2-label))
                                  (gethash end1-label known-points)
                                  (not (gethash end2-label known-points)))
                       (setf (gethash end2-label known-points)
                             (gethash end1-label known-points))
                       (setf changes-made t)))))))
        (iter
          (setf changes-made nil)
          (for count from 0)
          (relatives)
          (midpoints)
          (outsides)
          (parallelograms)
          (betweens)
          (while changes-made)
          (when (zerop (mod count 1000))
            (vformat "."))
          (finally (vformat "~d reconstruction loops done." count)))
        known-points))))

(let ((posn-cache (s:dict)))
  (defun get-posn-pt2 (table label &optional clear)
    (when clear
      (setf (posn-cache (s:dict))))
    (let ((entries (gethash label table)))
      (a:if-let ((cached (gethash label posn-cache)))
        cached
        (setf (gethash label posn-cache)
              (iter
                (for connection in entries)
                (finding (match connection
                           ((type number) connection)
                           ((list :b a b)
                            (/ (+ (get-posn-pt2 table b)
                                  (get-posn-pt2 table a))
                               2))
                           ((list :f dist pt-b)
                            (+ dist
                               (get-posn-pt2 table pt-b)))
                           ((list :e mid pt-bb)
                            (let* ((mid (get-posn-pt2 mid))
                                   (dist (- (get-posn-pt2 pt-b)
                                            mid)))
                              (+ mid dist)))
                           )
                         such-that #'numberp)
                ))))))

(let ((posn-cache (s:dict)))
  (defun get-posn (table label &optional clear)
    (declare (hash-table table)
             (keyword label))
    (when clear
      (setf posn-cache (s:dict)))
    (let ((entry (gethash label table)))
      (a:if-let ((cached (gethash entry posn-cache)))
        (return-from get-posn cached)
        (setf (gethash entry posn-cache)
              (etypecase entry
                (number entry)
                (cons (destructuring-bind (kind a b)
                          entry
                        (case kind
                          (:b (+ (get-posn table a)
                                 (/ (- (get-posn table b)
                                       (get-posn table a))
                                    2)))
                          (:f (+ a
                                 (get-posn table b))))))))))))
