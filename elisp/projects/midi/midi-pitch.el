;;; midi-pitch.el --- MIDI pitch, key, and mode conversions -*- lexical-binding: t; -*-

;;; Commentary:

;; Pitch names use sharps, as in "C#1" and "C-1".  MIDI note 0 is "C-1"
;; and note 100 is "E7".  Key signatures use the circle of fifths: -1 is
;; F major and D minor.

;;; Code:

(require 'cl-lib)
(require 'midi-constants)

(defun midi-pitch--check-byte (pitch-byte)
  "Signal a user error unless PITCH-BYTE is an integer from 0 through 127."
  (unless (and (integerp pitch-byte) (<= 0 pitch-byte 127))
    (user-error "MIDI pitch byte out of range: %S" pitch-byte))
  pitch-byte)

(defun midi-chrome-from-byte (pitch-byte)
  "Return the pitch class of PITCH-BYTE, from 0 for C through 11 for B."
  (mod (midi-pitch--check-byte pitch-byte) 12))

(defun midi-octave-byte (pitch-byte)
  "Return the octave of PITCH-BYTE.  MIDI note 0 is octave -1."
  (1- (/ (midi-pitch--check-byte pitch-byte) 12)))

(defun midi-split-pitch-byte (pitch-byte)
  "Split PITCH-BYTE into (PITCH-CLASS OCTAVE)."
  (list (midi-chrome-from-byte pitch-byte)
        (midi-octave-byte pitch-byte)))

(defun midi-split-pitch-string (pitch-string)
  "Split PITCH-STRING into (CHROME OCTAVE).
CHROME is a pitch-class name such as \"C#\".  OCTAVE is the octave
text, including a leading minus when the octave is negative."
  (unless (and (stringp pitch-string)
               (string-match "\\`\\([A-G]#?\\)\\(-?[0-9]\\)\\'"
                             pitch-string))
    (user-error "Invalid MIDI pitch name: %S" pitch-string))
  (list (match-string 1 pitch-string)
        (match-string 2 pitch-string)))

(defun midi-chrome-string (chrome-int)
  "Return the pitch-class name for CHROME-INT."
  (unless (and (integerp chrome-int) (<= 0 chrome-int 11))
    (user-error "MIDI pitch class out of range: %S" chrome-int))
  (nth chrome-int midi-chromees))

(defun midi-chrome-byte (chrome-string)
  "Return the pitch-class index of CHROME-STRING."
  (or (midi-chrome-id chrome-string)
      (user-error "Unknown MIDI pitch class: %S" chrome-string)))

(defun midi-pitch-string (pitch-byte)
  "Return the pitch name of PITCH-BYTE, such as \"E7\" for 100."
  (cl-destructuring-bind (chrome octave) (midi-split-pitch-byte pitch-byte)
    (format "%s%d" (midi-chrome-string chrome) octave)))

(defun midi-pitch-byte-from-parts (chrome-byte octave-byte)
  "Join CHROME-BYTE and OCTAVE-BYTE into a MIDI note number."
  (unless (and (integerp chrome-byte) (<= 0 chrome-byte 11))
    (user-error "MIDI pitch class out of range: %S" chrome-byte))
  (unless (integerp octave-byte)
    (user-error "MIDI octave must be an integer: %S" octave-byte))
  (midi-pitch--check-byte (+ chrome-byte (* 12 (1+ octave-byte)))))

(defun midi-pitch-byte (pitch-string)
  "Convert PITCH-STRING to a MIDI note number from 0 through 127."
  (cl-destructuring-bind (chrome octave) (midi-split-pitch-string pitch-string)
    (midi-pitch-byte-from-parts (midi-chrome-byte chrome)
                                (string-to-number octave))))

(defun midi-pitch--key-chromes (mode)
  "Return the circle-of-fifths names for MODE."
  (unless (memq mode '(major minor))
    (user-error "MIDI mode must be major or minor: %S" mode))
  (cadr (assq mode midi-key-chromees)))

(defun midi-key-to-chrome (key mode)
  "Return the key name for KEY accidentals in MODE.
KEY is an integer from -7 through 7.  MODE is `major' or `minor'."
  (unless (and (integerp key) (<= -7 key 7))
    (user-error "MIDI key signature out of range: %S" key))
  (nth (+ key 7) (midi-pitch--key-chromes mode)))

(defun midi-chrome-to-key (chrome mode)
  "Return the accidental count, from -7 through 7, for CHROME in MODE."
  (let ((index (cl-position chrome (midi-pitch--key-chromes mode)
                            :test #'equal)))
    (unless index
      (user-error "Unknown MIDI key name %S for mode %s" chrome mode))
    (- index 7)))

(defun midi-mode (mode-byte)
  "Return `major' for MODE-BYTE 0 and `minor' for MODE-BYTE 1."
  (cond ((eql mode-byte 0) 'major)
        ((eql mode-byte 1) 'minor)
        (t (user-error "MIDI mode byte must be 0 or 1: %S" mode-byte))))

(defun midi-mode-byte (mode)
  "Return 0 for `major' and 1 for `minor'."
  (cond ((eq mode 'major) 0)
        ((eq mode 'minor) 1)
        (t (user-error "MIDI mode must be major or minor: %S" mode))))

(provide 'midi-pitch)

;;; midi-pitch.el ends here
