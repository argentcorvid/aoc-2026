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
               "iterate"
               "cl-aoc-helpers")
  :components ((:module "src"
                :components
                ((:file "main"))))
  :description "code for Advent of Code 2026")

