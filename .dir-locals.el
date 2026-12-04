;;; Directory Local Variables            -*- no-byte-compile: t -*-
;;; For more information see (info "(emacs) Directory Variables")

((nil . ((auto-insert-mode . t)
         (auto-insert-query . nil)
         (auto-insert-alist . (("\\([[:digit:]]\\{4\\}\\)d\\([[:digit:]]\\{1,2\\}\\)\\.lisp" nil
                                (let ((fn (file-name-nondirectory buffer-file-name)))
                                  (string-match "\\([[:digit:]]\\{4\\}\\)d\\([[:digit:]]\\{1,2\\}\\)\\.lisp"
                                                fn)
                                  (setq v1 (match-string 1 fn)) (setq v2 (match-string 2 fn)) nil)
                                ";;; Advent of Code " v1 " day " v2 "\n\n" "(in-package :aoc-" v1 ")\n\n"
                                "(defday " v2 n > ":test-input \"" _ "\"" n > ":parse ()" n > ":p1 ())"))))))
