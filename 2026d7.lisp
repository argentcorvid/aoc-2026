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
