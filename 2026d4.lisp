;;; Advent of Code 2026 day 4

(in-package :aoc-2026)

(defun d4-reddit-solution (input)
  (declare (simple-string input))
  ;; https://www.reddit.com/r/adventofcode/comments/1ycflkl/2026_day_4_solutions/19tlodig55zxf/
  ;; https://www.reddit.com/r/adventofcode/comments/1ycflkl/2026_day_4_solutions/19tlx2ganynfo/
  (iterate
    (for pat-length from 1 to (length input))
    (finding pat-length
             such-that
             (iterate
               (for position to pat-length)
               (for colors-used = (iterate
                                    (for i index-of-string input
                                         from position by pat-length)
                                    (adjoining (char input i))))
               (never (s:length> (set-difference colors-used '(#\?)) 1))))))

(defday 4
  :test-input
  "rgbrgbrgbr
?rv
o??v???y
??bg?v??
??b?????
???"

  :p1-test-expected 16
  
  :parse ((str:lines input))
  :p1 ((reduce #'+ (day-4-parse input) :key #'d4-reddit-solution))
  :p2 ((reduce #'+ (remove #\newline input) :key #'d4-reddit-solution)))

