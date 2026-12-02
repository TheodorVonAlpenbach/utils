;;; make-source.el --- LilyPond score builder -*- lexical-binding: t; -*-

;;; Commentary:

;; Builds a score from the Host-2012 instrument table.  The generated
;; spelling matches the previous builders, including the project tag
;; "-eksamen-H12".  `ly-source-directory' stays unset until a compile
;; should write files.  LilyPond mode supplies the compile commands.

;;; Code:

(require 'cl-lib)
(require 'ly-functions)

(declare-function LilyPond-command-lilypond nil)
(declare-function LilyPond-command-select-master nil)
(declare-function LilyPond-command nil (command file-function))
(declare-function LilyPond-command-query nil (file))
(declare-function LilyPond-get-master-file nil)

(defvar ly-source-directory nil
  "Directory for generated LilyPond scores, or nil when unset.")

(defconst ly-project-tag "-eksamen-H12"
  "Filename tag for this score project.")

(defconst ly-instrument-file-extension ".ily"
  "Extension of an instrument include file.")

(defconst ly-score-file-extension ".ly"
  "Extension of a generated score file.")

(defconst ly-instrument-groups '(winds brass strings)
  "Instrument classes, in score order.")

(defconst ly-score-sections '(a b c d e)
  "Section symbols used by the score.")

(defconst ly-instruments
  (list
   (list 'flauto
         (ly-scheme-string "2 Flauti")
         (ly-scheme-string "2 Fl.")
         (ly-scheme-string "flute")
         'treble 'winds nil 'fl)
   (list 'oboe
         (ly-scheme-string "2 Oboi")
         (ly-scheme-string "2 Ob.")
         (ly-scheme-string "oboe")
         'treble 'winds nil 'ob)
   (list 'clarinetto
         (ly-markup
          (ly-column (ly-string "2 Clarinetti")
                     (ly-line (ly-string "in Si ")
                              ly-smaller ly-flat)))
         (ly-markup
          (ly-column (ly-string "2 Cl.")
                     (ly-concat (ly-string "(Si ")
                                ly-smaller ly-flat
                                (ly-string ")"))))
         (ly-scheme-string "clarinet")
         'treble 'winds "bes," 'cl)
   (list 'fagotto
         (ly-scheme-string "2 Fagotti")
         (ly-scheme-string "2 Fg.")
         (ly-scheme-string "bassoon")
         'bass 'winds nil 'fg)
   (list 'corno
         (ly-scheme-string "2 Corni in Fa")
         (ly-markup (ly-column (ly-string "2 Cor.")
                               (ly-string "(Fa)")))
         (ly-scheme-string "french horn")
         'treble 'brass "f," 'cor)
   (list 'violinoI
         (ly-scheme-string "Violino I")
         (ly-scheme-string "Vl. I")
         (ly-scheme-string "violin")
         'treble 'strings nil 'vnI)
   (list 'violinoII
         (ly-scheme-string "Violino II")
         (ly-scheme-string "Vl. II")
         (ly-scheme-string "violin")
         'treble 'strings nil 'vnII)
   (list 'viola
         (ly-scheme-string "Viola")
         (ly-scheme-string "Vla")
         (ly-scheme-string "viola")
         'alto 'strings nil 'vla)
   (list 'bassi
         (ly-markup (ly-column (ly-string "Violoncello e")
                               (ly-string "contrabasso")))
         (ly-scheme-string "Bassi")
         (ly-scheme-string "cello")
         'bass 'strings nil 'bassi)
   (list 'violoncello
         (ly-scheme-string "Violoncello")
         (ly-scheme-string "Vlc.")
         (ly-scheme-string "cello")
         'bass 'strings nil 'vlc)
   (list 'contrabasso
         (ly-scheme-string "Contrabasso")
         (ly-scheme-string "Cb.")
         (ly-scheme-string "contrabass")
         'bass 'strings nil 'cb))
  "Known instruments, in score order.
Each entry is (symbol long-name short-name midi-name clef class
key abbrev).")

(defun ly-instrument-symbol (instrument)
  "Return the symbol of INSTRUMENT."
  (nth 0 instrument))

(defun ly-long-instrument-name (instrument)
  "Return the long name of INSTRUMENT."
  (nth 1 instrument))

(defun ly-short-instrument-name (instrument)
  "Return the short name of INSTRUMENT."
  (nth 2 instrument))

(defun ly-midi-instrument-name (instrument)
  "Return the MIDI name of INSTRUMENT."
  (nth 3 instrument))

(defun ly-default-clef (instrument)
  "Return the default clef of INSTRUMENT."
  (nth 4 instrument))

(defun ly-instrument-class (instrument)
  "Return the class of INSTRUMENT."
  (nth 5 instrument))

(defun ly-instrument-key (instrument)
  "Return the transposition key of INSTRUMENT, or nil."
  (nth 6 instrument))

(defun ly-instrument-abbrevation-symobol (instrument)
  "Return the filename abbreviation of INSTRUMENT."
  (nth 7 instrument))

(defun ly-find-instrument (instrument-symbol)
  "Return the entry for INSTRUMENT-SYMBOL, or nil."
  (assoc instrument-symbol ly-instruments))

(defun ly-get-instrument (instrument-symbol)
  "Return the entry for INSTRUMENT-SYMBOL.
Signal `user-error' when the symbol is unknown."
  (or (ly-find-instrument instrument-symbol)
      (user-error "No such instrument as %S" instrument-symbol)))

(defun ly-get-long-instrument-name (instrument-symbol)
  "Return the long name of INSTRUMENT-SYMBOL."
  (ly-long-instrument-name (ly-get-instrument instrument-symbol)))

(defun ly-get-short-instrument-name (instrument-symbol)
  "Return the short name of INSTRUMENT-SYMBOL."
  (ly-short-instrument-name (ly-get-instrument instrument-symbol)))

(defun ly-get-midi-instrument-name (instrument-symbol)
  "Return the MIDI name of INSTRUMENT-SYMBOL."
  (ly-midi-instrument-name (ly-get-instrument instrument-symbol)))

(defun ly-get-default-clef (&optional instrument-symbol)
  "Return the clef of INSTRUMENT-SYMBOL, or treble when omitted."
  (if instrument-symbol
      (ly-default-clef (ly-get-instrument instrument-symbol))
    'treble))

(defun ly-get-instrument-class (instrument-symbol)
  "Return the class of INSTRUMENT-SYMBOL."
  (ly-instrument-class (ly-get-instrument instrument-symbol)))

(cl-defun ly-get-instruments (instrument-class
                              &optional (instruments ly-instruments))
  "Return entries in INSTRUMENTS of class INSTRUMENT-CLASS.
INSTRUMENTS defaults to `ly-instruments' when omitted."
  (cl-loop for instrument in instruments
           when (eq (ly-instrument-class instrument) instrument-class)
           collect instrument))

(cl-defun ly-instrument-symbols (&optional (instruments ly-instruments))
  "Return the symbols of INSTRUMENTS, which default to the table."
  (mapcar #'ly-instrument-symbol instruments))

(defun ly-instrument-filename (ly-instrument)
  "Return the include filename for LY-INSTRUMENT."
  (format "%s%s%s"
          (symbol-name ly-instrument)
          ly-project-tag
          ly-instrument-file-extension))

(defun ly-score-filename ()
  "Return the score filename for this project."
  (format "score%s%s" ly-project-tag ly-score-file-extension))

(defun ly-voices-sections-variable (instrument sections)
  "Return voice commands for INSTRUMENT and SECTIONS.
SECTIONS is one section symbol or a list of them."
  (if (symbolp sections)
      (format "\\%sVoices%s"
              (ly-instrument-symbol instrument)
              (upcase (symbol-name sections)))
    (cl-loop for section in sections
             collect (ly-voices-sections-variable instrument section))))

(defun ly-with-staff-args (instrument)
  "Return the with-block definitions for INSTRUMENT."
  (list (ly-variable-definition 'instrumentName
                                (ly-long-instrument-name instrument))
        (ly-variable-definition 'shortInstrumentName
                                (ly-short-instrument-name instrument))
        (ly-variable-definition 'midiInstrument
                                (ly-midi-instrument-name instrument))))

(defun ly-make-staff (instrument sections global-symbol)
  "Return a Staff for INSTRUMENT, SECTIONS, and GLOBAL-SYMBOL."
  (ly-new-staff
   (ly-sequential-music-lines
    (ly-clef (ly-default-clef instrument))
    (ly-simultaneous-music
     (ly-variable global-symbol)
     (ly-sequential-music*
      (ly-voices-sections-variable instrument sections))))
   (format "%S Staff" (ly-instrument-symbol instrument))
   (ly-with-staff-args instrument)))

(defun ly-staff-variable-name (instrument-symbol)
  "Return the staff variable name for INSTRUMENT-SYMBOL."
  (concat (symbol-name instrument-symbol) "Staff"))

(defun ly-staff-variable (instrument-symbol)
  "Return the staff variable command for INSTRUMENT-SYMBOL."
  (ly-variable (ly-staff-variable-name instrument-symbol)))

(defun ly-make-staff-variables (instrument-symbols sections global-symbol)
  "Return staff assignments for INSTRUMENT-SYMBOLS.
SECTIONS and GLOBAL-SYMBOL are passed to each staff."
  (concat* (cl-loop for symbol in instrument-symbols
                    collect (ly-variable-definition
                             (ly-staff-variable-name symbol)
                             (ly-make-staff (ly-get-instrument symbol)
                                            sections global-symbol)))
           :in "\n\n"))

(defun ly-make-staff-group (instrument-group instrument-symbols)
  "Return a staff group for INSTRUMENT-GROUP and INSTRUMENT-SYMBOLS.
Return nil when INSTRUMENT-SYMBOLS is empty.  A non-nil instrument
key wraps that staff in a transpose to c."
  (when instrument-symbols
    (ly-new-staff-group
     (cl-loop for symbol in instrument-symbols
              for key = (ly-instrument-key (ly-get-instrument symbol))
              for staff-variable = (ly-staff-variable symbol)
              collect (if key
                          (ly-transpose staff-variable key)
                        staff-variable))
     (capitalize (sstring instrument-group)))))

(defun ly-make-staff-groups (instrument-symbols)
  "Return staff groups for INSTRUMENT-SYMBOLS, dropping empty ones."
  (cl-loop for group in ly-instrument-groups
           for instruments = (ly-get-instruments
                              group
                              (mapcar #'ly-get-instrument
                                      instrument-symbols))
           for staff-group = (ly-make-staff-group
                              group
                              (mapcar #'ly-instrument-symbol instruments))
           when staff-group
           collect staff-group))

(defun ly-make-global-varible (sections global-symbol)
  "Return the assignment of section variables to GLOBAL-SYMBOL."
  (ly-variable-definition
   global-symbol
   (ly-sequential-music*
    (cl-loop for section in sections
             collect (ly-variable
                      (concat (sstring global-symbol)
                              (capitalize (sstring section))))))))

(defun ly-make-layout-score (instrument-symbols)
  "Return the layout score for INSTRUMENT-SYMBOLS."
  (ly-new-score
   (ly-sequential-music-lines
    (ly-simultaneous-music* (ly-make-staff-groups instrument-symbols) t)
    (ly-layout-block))))

(defun ly-make-midi-score (instrument-symbols)
  "Return the MIDI score for INSTRUMENT-SYMBOLS."
  (ly-new-score
   (ly-sequential-music-lines
    (ly-simultaneous-music* (mapcar #'ly-staff-variable instrument-symbols)
                            t)
    (ly-midi-block))))

(defun ly-make-include (instrument-symbol)
  "Return an include of INSTRUMENT-SYMBOL's `.ily' file."
  (ly-include (concat (symbol-name instrument-symbol)
                      ly-instrument-file-extension)))

(defun ly-make-includes (instrument-symbols)
  "Return includes for INSTRUMENT-SYMBOLS, one per line."
  (concat* (mapcar #'ly-make-include instrument-symbols) :in "\n"))

(defun ly-expand-instrument-symbols (instrument-symbols)
  "Return INSTRUMENT-SYMBOLS as known instruments in table order.
A symbol is treated as a one-element list.  `tutti' anywhere in
the list expands to every instrument and ignores the other
entries.  A group symbol expands to that group.  Unknown symbols
are dropped."
  (if (symbolp instrument-symbols)
      (ly-expand-instrument-symbols (list instrument-symbols))
    (let ((all-symbols (ly-instrument-symbols)))
      (sort
       (cl-remove-duplicates
        (cl-loop for symbol in instrument-symbols
                 if (eq symbol 'tutti)
                 return (cl-loop for group in ly-instrument-groups
                                 append (ly-expand-instrument-symbols
                                         group))
                 else if (member symbol ly-instrument-groups)
                 append (mapcar #'ly-instrument-symbol
                                (ly-get-instruments symbol))
                 else if (member symbol all-symbols)
                 collect symbol))
       (lambda (a b)
         (let ((pos-a (cl-position a all-symbols))
               (pos-b (cl-position b all-symbols)))
           (and pos-a pos-b (< pos-a pos-b))))))))

(cl-defun ly-make-source (instrument-symbols sections
                           &optional (global-symbol 'global))
  "Return a score for INSTRUMENT-SYMBOLS and SECTIONS.
GLOBAL-SYMBOL defaults to `global' when the argument is omitted."
  (let ((symbols (ly-expand-instrument-symbols instrument-symbols)))
    (concat* (list (ly-make-includes symbols)
                   (ly-variable 'Header)
                   (ly-make-global-varible sections global-symbol)
                   (ly-make-staff-variables symbols sections
                                            global-symbol)
                   (ly-make-layout-score symbols)
                   (ly-make-midi-score symbols)
                   (ly-variable 'Footer))
             :in "\n\n")))

(defun ly-find-part-at-buffer-position (instrument-name)
  "Return the section after the nearest preceding Notes marker.
INSTRUMENT-NAME is the prefix of that marker."
  (let ((regexp (format "%s.*Notes\\([^[[:space:]]]*\\)"
                        instrument-name)))
    (save-excursion
      (re-search-backward regexp)
      (substring-no-properties (match-string 1)))))

(defun ly-abbrevate-symbol (instrument-symbol)
  "Return the abbreviation of INSTRUMENT-SYMBOL.
An unknown symbol is returned unchanged."
  (let ((instrument (ly-find-instrument instrument-symbol)))
    (if instrument
        (ly-instrument-abbrevation-symobol instrument)
      instrument-symbol)))

(defun ly--as-list (value)
  "Return VALUE as a list.
A list, including nil, is returned unchanged.  Any other value
becomes a one-element list."
  (if (listp value)
      value
    (list value)))

(defun ly-make-buffer-name (instrument-symbols sections)
  "Return a buffer name for INSTRUMENT-SYMBOLS and SECTIONS.
Instruments stay in the given order.  Unknown symbols keep their
names.  Sections are capitalized and concatenated."
  (let ((instruments-part
         (concat* (mapcar #'ly-abbrevate-symbol
                          (ly--as-list instrument-symbols))
                  :in "-" :key #'symbol-name))
        (sections-part
         (concat* (ly--as-list sections)
                  :key (lambda (section)
                         (capitalize (symbol-name section))))))
    (concat instruments-part "-" sections-part ".ly")))

(cl-defun ly-make-and-compile (instrument-symbols sections
                                 &optional (global-symbol 'global))
  "Write and compile a score for INSTRUMENT-SYMBOLS and SECTIONS.
GLOBAL-SYMBOL defaults to `global' when the argument is omitted.
Signal `user-error' when `ly-source-directory' is nil."
  (unless ly-source-directory
    (user-error "Set `ly-source-directory' before compiling"))
  (let* ((buffer-name (ly-make-buffer-name instrument-symbols sections))
         (path (expand-file-name buffer-name ly-source-directory)))
    (find-file-noselect path)
    (switch-to-buffer buffer-name)
    (erase-buffer)
    (insert (ly-make-source (ly--as-list instrument-symbols)
                            (ly--as-list sections)
                            global-symbol))
    (indent-region (point-min) (point-max))
    (write-file path nil)
    (LilyPond-command-lilypond)))

(defun ly-make-and-compile-part ()
  "Compile the part named by the current `.ily' buffer."
  (let* ((instrument-name (file-name-sans-extension (buffer-name)))
         (section (ly-find-part-at-buffer-position instrument-name)))
    (ly-make-and-compile (intern instrument-name) (intern section))))

(defun LilyPond-command-master ()
  "Run command on the current document."
  (interactive)
  (when (ly-ily-buffer-p)
    (ly-make-and-compile-part))
  (LilyPond-command-select-master)
  (LilyPond-command (LilyPond-command-query (LilyPond-get-master-file))
                    'LilyPond-get-master-file))

(defun ly-ily-buffer-p ()
  "Return non-nil when the current buffer name ends in `.ily'."
  (string= (file-name-extension (buffer-name) t)
           ly-instrument-file-extension))

(provide 'make-source)

;;; make-source.el ends here
