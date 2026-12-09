(defsystem "aoc-2026"
  :version "0.0.1"
  :author "ArgentCorvid"
  :mailto "khokanson@gmail.com"
  :license "BSD 2-clause"
  :depends-on ("cl-ppcre"
               "alexandria"
               "serapeum"
               "str"
               "defclass-std"
               "trivia"
               "trivia.ppcre"
               "iterate"
;               "sb-simd"
               "cl-aoc-helpers")
  :serial t
  :components ((:module "src"
                :components
                ((:file "main")))
               (:file "2026d1")
               (:file "2026d2")
               (:file "2026d3")
               (:file "2026d4")
               (:file "2026d5"))
  :description "code for Advent of Code 2026")

