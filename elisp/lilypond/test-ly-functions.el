;;; test-ly-functions.el --- LilyPond fragments -*- lexical-binding: t; -*-

(require 'ert)
(require 'ly-functions)

(ert-deftest ly-functions-strings-and-commands ()
  "Strings, Scheme values, and commands keep their LilyPond spelling."
  (should (equal (ly-string 'qwe) "\"qwe\""))
  (should (equal (ly-string "qwe") "\"qwe\""))
  (should (equal (ly-scheme 1) "#1"))
  (should (equal (ly-scheme-string 'qwe) "#\"qwe\""))
  (should (equal (ly-variable 'qwe) "\\qwe"))
  (should (equal (ly-variable "qwe") "\\qwe"))
  (should (equal ly-flat "\\flat"))
  (should (equal ly-smaller "\\smaller"))
  (should (equal ly-include "\\include"))
  (should (equal (ly-include "oboe.ily") "\\include \"oboe.ily\""))
  (should (equal (ly-clef 'bass) "\\clef bass"))
  (should (equal (ly-transpose "\\hornStaff" "f,")
                 "\\transpose f, c \\hornStaff"))
  (should (equal (ly-layout-block) "\\layout {}"))
  (should (equal (ly-midi-block) "\\midi {}")))

(ert-deftest ly-functions-music-lists ()
  "Sequential and simultaneous music keep the current spacing."
  (should (equal (ly-list '("qwe" "qwe" "qwe")) "{ qwe qwe qwe }"))
  (should (equal (ly-list '("a" "b") t) "{\na\nb\n}"))
  (should (equal (ly-list nil) "{  }"))
  (should (equal (ly-sequential-music "a" "b") "{ a b }"))
  (should (equal (ly-sequential-music-lines "a" "b") "{\na\nb\n}"))
  (should (equal (ly-sequential-music* '("c" "e")) "{ c e }"))
  (should (equal (ly-simultaneous-music "a" "b") "<< a b >>"))
  (should (equal (ly-simultaneous-music-lines "a" "b") "<<\na\nb\n>>"))
  (should (equal (ly-simultaneous-music* '("a") t) "<<\na\n>>")))

(ert-deftest ly-functions-markup ()
  "Markup, columns, and with-blocks use the existing line breaks."
  (should (equal (ly-markup "string") "\\markup {\nstring\n}"))
  (should (equal (ly-line "qwe" "qwe" "qwe") "\\line { qwe qwe qwe }"))
  (should (equal (ly-concat "qwe" "qwe") "\\concat { qwe qwe }"))
  (should (equal (ly-column (ly-string "string") (ly-string "string"))
                 "\\column {\n\"string\"\n\"string\"\n}"))
  (should (equal (ly-variable-definition 'qwe (ly-string "string"))
                 "qwe = \"string\""))
  (should (equal (ly-with (list (ly-string "string")))
                 "\\with {\n\"string\"\n}")))

(ert-deftest ly-functions-score ()
  "Staves and scores assemble the fragments make-source uses."
  (let ((definition (ly-variable-definition 'instrumentName
                                            (ly-string "Horn"))))
    (should (equal (ly-new-staff "{ c }" "horn" (list definition))
                   (concat "\\new Staff = \"horn\" \\with {\n"
                           "instrumentName = \"Horn\"\n"
                           "}\n{ c }")))
    (should (equal (ly-new-staff-group
                    (list (ly-new-staff "{ c }" "horn"))
                    "group")
                   (concat "\\new StaffGroup = \"group\"\n<<\n"
                           "\\new Staff = \"horn\"\n{ c }\n"
                           ">>"))))
  (should (equal (ly-new-score (ly-sequential-music "c" "e" "g"))
                 "\\score { c e g }")))

(provide 'test-ly-functions)

;;; test-ly-functions.el ends here
