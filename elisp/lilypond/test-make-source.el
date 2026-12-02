;;; test-make-source.el --- LilyPond scores -*- lexical-binding: t; -*-

(require 'ert)
(require 'make-source)

(defconst ly-test-all-instruments
  '(flauto oboe clarinetto fagotto corno violinoI violinoII viola
           bassi violoncello contrabasso)
  "Instrument symbols in table order.")

(ert-deftest ly-make-source-lookup ()
  "Filenames, clefs, names, and abbreviations keep the table."
  (should (equal (ly-instrument-filename 'flauto)
                 "flauto-eksamen-H12.ily"))
  (should (equal (ly-score-filename) "score-eksamen-H12.ly"))
  (should (equal (ly-get-default-clef) 'treble))
  (should (equal (ly-get-default-clef 'fagotto) 'bass))
  (should (equal (ly-get-midi-instrument-name 'flauto) "#\"flute\""))
  (should (equal (ly-instrument-key (ly-get-instrument 'corno)) "f,"))
  (should (equal (ly-instrument-abbrevation-symobol
                  (ly-get-instrument 'violinoI))
                 'vnI))
  (should (equal (mapcar #'ly-instrument-symbol
                         (ly-get-instruments 'strings))
                 '(violinoI violinoII viola bassi violoncello
                            contrabasso)))
  (should (equal (mapcar #'ly-abbrevate-symbol
                         '(flauto strings tutti))
                 '(fl strings tutti)))
  (should (equal (ly-make-buffer-name 'bassi 'a) "bassi-A.ly"))
  (should (equal (ly-make-buffer-name '(flauto strings tutti) '(a b c))
                 "fl-strings-tutti-ABC.ly"))
  (should (equal (ly-make-global-varible '(a b c) 'global)
                 "global = { \\globalA \\globalB \\globalC }"))
  (should (equal (ly-make-includes '(oboe corno))
                 "\\include \"oboe.ily\"\n\\include \"corno.ily\""))
  (should-error (ly-get-instrument 'oboea) :type 'user-error))

(ert-deftest ly-make-source-expansion ()
  "`tutti' and groups expand in table order; unknown symbols drop."
  (should (equal (ly-expand-instrument-symbols 'tutti)
                 ly-test-all-instruments))
  (should (equal (ly-expand-instrument-symbols
                  '(bassi winds strings brass tutti))
                 ly-test-all-instruments))
  (should (equal (ly-expand-instrument-symbols '(corno flauto))
                 '(flauto corno)))
  (should (equal (ly-expand-instrument-symbols '(nope flauto))
                 '(flauto)))
  (should (equal (ly-expand-instrument-symbols 'winds)
                 '(flauto oboe clarinetto fagotto)))
  (should (equal (ly-expand-instrument-symbols nil) nil)))

(ert-deftest ly-make-source-score ()
  "A one-part score and a transposing group keep their spelling."
  (should (equal (ly-make-staff-group 'winds nil) nil))
  (should (equal (ly-make-staff-group 'winds '(oboe clarinetto))
                 (concat "\\new StaffGroup = \"Winds\"\n<<\n"
                         "\\oboeStaff\n"
                         "\\transpose bes, c \\clarinettoStaff\n"
                         ">>")))
  (should (equal (ly-voices-sections-variable
                  (ly-get-instrument 'oboe) '(a b))
                 '("\\oboeVoicesA" "\\oboeVoicesB")))
  (should (equal (ly-make-source 'violoncello '(c) 'global)
                 (concat "\\include \"violoncello.ily\"\n"
                         "\n"
                         "\\Header\n"
                         "\n"
                         "global = { \\globalC }\n"
                         "\n"
                         "violoncelloStaff = \\new Staff = "
                         "\"violoncello Staff\" \\with {\n"
                         "instrumentName = #\"Violoncello\"\n"
                         "shortInstrumentName = #\"Vlc.\"\n"
                         "midiInstrument = #\"cello\"\n"
                         "}\n"
                         "{\n"
                         "\\clef bass\n"
                         "<< \\global { \\violoncelloVoicesC } >>\n"
                         "}\n"
                         "\n"
                         "\\score {\n"
                         "<<\n"
                         "\\new StaffGroup = \"Strings\"\n"
                         "<<\n"
                         "\\violoncelloStaff\n"
                         ">>\n"
                         ">>\n"
                         "\\layout {}\n"
                         "}\n"
                         "\n"
                         "\\score {\n"
                         "<<\n"
                         "\\violoncelloStaff\n"
                         ">>\n"
                         "\\midi {}\n"
                         "}\n"
                         "\n"
                         "\\Footer"))))

(ert-deftest ly-make-source-compile-guard ()
  "Compiling needs a directory, and `.ily' buffers are recognized."
  (should (null ly-source-directory))
  (should-error (ly-make-and-compile '(bassi) '(d)) :type 'user-error)
  (with-temp-buffer
    (rename-buffer "oboe-eksamen-H12.ily" t)
    (should (ly-ily-buffer-p))
    (insert "oboeNotesA rest")
    (goto-char (point-max))
    (should (equal (ly-find-part-at-buffer-position "oboe") "A")))
  (with-temp-buffer
    (rename-buffer "score-eksamen-H12.ly" t)
    (should (null (ly-ily-buffer-p)))))

(provide 'test-make-source)

;;; test-make-source.el ends here
