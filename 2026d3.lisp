;;; Advent of Code 2026 day 3
;;; count number of square patterns on a grid


(in-package :aoc-2026)

(defun position-in-array (object arr &rest position-args)
  (a:when-let* ((start (getf position-args :start))
                (_ (consp start)))
    (setf (getf position-args :start)
          (apply #'array-row-major-index arr start)))
  (apply #'position object (sb-ext:array-storage-vector arr) position-args))

(defun squares-at-row-major-index (arr idx); pt2: &optional (rotation #c(1 0))
  (declare ((array * 2) arr)
           (a:array-length idx)
           (values fixnum))
  ;;find index of corners on same row to right
  ;;- (row-major-index -> limit to max column * 1+ current row
  ;;for each possible corner
  ;;-get difference (subtract indices) -> length of sides
  ;;-count if row+length and row&col + length are #
  (destructuring-bind (max-row max-col)
      (mapcar #'1- (array-dimensions arr))
    (destructuring-bind (current-row current-col)
        (s:array-index-row-major arr idx)
      (declare (a:array-index current-row current-col
                              max-row     max-col))
      (unless (and (eql (row-major-aref arr idx) #\#)
                   (< current-col max-col)
                   (< current-row max-row))
        (return-from squares-at-row-major-index 0))
      (let ((upper-right-candidates
              (iterate
                (for cont
                     in-vector (sb-ext:array-storage-vector arr)
                     from (1+ idx)
                     to (array-row-major-index arr current-row max-col)
                     with-index i)
                (when (eql cont #\#)
                  (collect i)))))
        (iterate
          (for cand in upper-right-candidates)
          (for length = (- cand idx))
          (when (< max-row (+ current-row length))
            (next-iteration))
          (for bot-lt-idx = (array-row-major-index arr (+ current-row length) current-col))
          (for bot-rt-idx = (array-row-major-index arr (+ current-row length) (+ current-col length)))
          (counting (and (eql #\# (row-major-aref arr bot-lt-idx))
                         (eql #\# (row-major-aref arr bot-rt-idx)))))))))

(defun day-3-p2-parse (string-in)
  (declare (string string-in)
           (values list))
  (iterate
    (for c in-vector string-in)
    (for col from 0)
    (with row = 0)
    (when (eql c #\#)
      (collect (cons row col)))
    (when (eql c #\newline)
      (incf row)
      (setf col -1))))

(defun day3-p2-ur-candidates (point point-set)
  (remove-if-not (lambda (cand)
                   (destructuring-bind (ref-row ref-col)
                       point
                     (destructuring-bind (cand-row cand-col)
                         cand
                       (declare (fixnum ref-row ref-col
                                        cand-row cand-col))
                       (and (<= ref-row cand-row)
                            (<  ref-col cand-col)))))
                 point-set))

(defun day3-p2-squarep (point-set ul-point ur-point)
  (destructuring-bind (ul-row . ul-col)
      ul-point
    (destructuring-bind (ur-row . ur-col)
        ur-point
      (let ((dr (- ur-row ul-row))
            (dc (- ur-col ul-col)))
        (and (find-if (lambda (ll-point)) point-set)
             (find-if (lambda (lr-point)) point-set)))
      )
    ))

(defday 3
  :test-input
  '("#.###
.##.#
##.##
.#.#.
.##.#"
    "#.#.#
.....
#.#.#
.....
#.#.#"
    "#####
#####
#####
#####
#####")

  :p1-test-expected '(1 5 30)
  
  :parse ((make-array (list (length input) (length (first input)))
                      :initial-contents input
                      :element-type 'character))
  :p1 ((iterate
         (for i below (array-total-size input))
         (summing (squares-at-row-major-index input i))))
  :p1-test ((every #'=
                   (mapcar
                    (a:compose #'day-3-p1 #'day-3-parse #'str:lines)
                    %test-input%)
                   %p1-expect%)))

(defun day-3-p1-run ()
  (day-3-p1 (day-3-parse (uiop:read-file-lines *day3input*))))
