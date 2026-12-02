;;; ly-functions.el --- LilyPond source fragments -*- lexical-binding: t; -*-

;;; Commentary:

;; Small builders for LilyPond strings.  Music lists keep the spacing
;; produced by `concat*', including "{  }" for an empty list.

;;; Code:

(require 'cl-lib)
(require 'mb-utils-strings)

(defun ly-string (symbol-or-string)
  "Return SYMBOL-OR-STRING as a LilyPond string literal."
  (format "\"%s\"" (sstring symbol-or-string)))

(defun ly-scheme (string)
  "Return STRING as a LilyPond Scheme value."
  (format "#%s" string))

(defun ly-scheme-string (string)
  "Return STRING as a quoted LilyPond Scheme string."
  (ly-scheme (ly-string string)))

(defun ly-variable (variable-symbol-or-string)
  "Return VARIABLE-SYMBOL-OR-STRING as a LilyPond command."
  (format "\\%s" (sstring variable-symbol-or-string)))

(defun ly-markup (markup)
  "Return MARKUP inside a LilyPond markup block."
  (format "%s {\n%s\n}" (ly-variable 'markup) markup))

(defun ly-list (list &optional with-line-breaks)
  "Return LIST as a LilyPond brace list.
Line breaks separate the elements when WITH-LINE-BREAKS is non-nil."
  (concat* list
           :pre (if with-line-breaks "{\n" "{ ")
           :in (if with-line-breaks "\n" " ")
           :suf (if with-line-breaks "\n}" " }")))

(defun ly-sequential-music* (list &optional with-line-breaks)
  "Return LIST as sequential music."
  (ly-list list with-line-breaks))

(defun ly-sequential-music (&rest musics)
  "Return MUSICS as sequential music on one line."
  (ly-sequential-music* musics))

(defun ly-sequential-music-lines (&rest musics)
  "Return MUSICS as sequential music, one element per line."
  (ly-sequential-music* musics t))

(defun ly-simultaneous-music* (list &optional with-line-breaks)
  "Return LIST as simultaneous music."
  (concat* list
           :pre (if with-line-breaks "<<\n" "<< ")
           :in (if with-line-breaks "\n" " ")
           :suf (if with-line-breaks "\n>>" " >>")))

(defun ly-simultaneous-music (&rest musics)
  "Return MUSICS as simultaneous music on one line."
  (ly-simultaneous-music* musics))

(defun ly-simultaneous-music-lines (&rest musics)
  "Return MUSICS as simultaneous music, one element per line."
  (ly-simultaneous-music* musics t))

(defun ly-line (&rest markups)
  "Return MARKUPS as a LilyPond line."
  (concat "\\line " (ly-list markups)))

(defun ly-concat (&rest markups)
  "Return MARKUPS as a LilyPond concat."
  (concat "\\concat " (ly-list markups)))

(defun ly-column (&rest columns)
  "Return COLUMNS as a LilyPond column."
  (concat "\\column " (ly-list columns t)))

(defconst ly-flat (ly-variable 'flat)
  "LilyPond flat command.")

(defconst ly-smaller (ly-variable 'smaller)
  "LilyPond smaller command.")

(defconst ly-include (ly-variable 'include)
  "LilyPond include command.")

(defun ly-clef (clef-symbol)
  "Return a clef command for CLEF-SYMBOL."
  (format "\\clef %S" clef-symbol))

(cl-defun ly-transpose (music from-note &optional (to-note "c"))
  "Return MUSIC transposed from FROM-NOTE to TO-NOTE.
TO-NOTE defaults to \"c\"."
  (format "%s %s %s %s"
          (ly-variable 'transpose) from-note to-note music))

(defun ly-include (filename)
  "Return an include command for FILENAME."
  (format "%s %s" ly-include (ly-string filename)))

(defun ly-layout-block ()
  "Return an empty layout block."
  (format "%s {}" (ly-variable 'layout)))

(defun ly-midi-block ()
  "Return an empty MIDI block."
  (format "%s {}" (ly-variable 'midi)))

(defun ly-variable-definition (name value)
  "Return a LilyPond assignment of VALUE to NAME."
  (format "%s = %s" (sstring name) value))

(defun ly-with (variable-definitions)
  "Return VARIABLE-DEFINITIONS as a LilyPond with-block."
  (concat "\\with " (ly-list variable-definitions t)))

(defun ly-new-staff (music &optional name with)
  "Return a Staff containing MUSIC.
NAME is an optional staff name.  WITH is a list of variable
definitions."
  (format "\\new Staff%s%s\n%s"
          (if name (format " = %s" (ly-string name)) "")
          (if with (concat " " (ly-with with)) "")
          music))

(defun ly-new-staff-group (staffs &optional name with)
  "Return a StaffGroup containing STAFFS.
NAME is an optional group name.  WITH is a list of variable
definitions."
  (format "\\new StaffGroup%s%s\n%s"
          (if name (format " = %s" (ly-string name)) "")
          (if with (concat " " (ly-with with)) "")
          (ly-simultaneous-music* staffs t)))

(defun ly-new-score (sequential-music)
  "Return a score command around SEQUENTIAL-MUSIC."
  (format "%s %s" (ly-variable 'score) sequential-music))

(provide 'ly-functions)

;;; ly-functions.el ends here
