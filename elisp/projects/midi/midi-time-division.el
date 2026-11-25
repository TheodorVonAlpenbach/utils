;;; midi-time-division.el --- MIDI header time-division coding -*- lexical-binding: t; -*-

;;; Commentary:

;; A Standard MIDI File division is a 16-bit word.  Bit 15 clear means
;; `ticks-per-beat': the low 15 bits are ticks per quarter note.  Bit 15
;; set means `frames-per-second': the low 15 bits are the SMPTE payload.
;; The old decoder tested bit 16, so every 16-bit word was reported as
;; frames per second, and the old encoder set bit 15 for ticks per beat.

;;; Code:

(require 'cl-lib)

(cl-defstruct (time-division (:type list) :named (:conc-name td-))
  "MIDI header division.
TYPE is `ticks-per-beat' or `frames-per-second'.  VALUE is the
unsigned low 15 bits of the division word."
  (type)
  (value))

(defconst midi-time-division--types '(ticks-per-beat frames-per-second)
  "Division types.  The first leaves bit 15 clear.")

(defun midi-time-division--check-type (type)
  "Signal a user error unless TYPE is a known division type."
  (unless (memq type midi-time-division--types)
    (user-error "MIDI time division type must be ticks-per-beat or frames-per-second: %S"
                type))
  type)

(defun midi-time-division--check-value (value)
  "Signal a user error unless VALUE fits in 15 unsigned bits."
  (unless (and (integerp value) (<= 0 value #x7fff))
    (user-error "MIDI time division value out of range: %S" value))
  value)

(defun bytes-to-time-division (bytes)
  "Convert two MIDI division BYTES into a time-division struct."
  (unless (and (consp bytes)
               (consp (cdr bytes))
               (null (cddr bytes)))
    (user-error "MIDI time division must be two bytes: %S" bytes))
  (cl-destructuring-bind (high low) bytes
    (unless (and (integerp high) (<= 0 high 255)
                 (integerp low) (<= 0 low 255))
      (user-error "MIDI time division bytes must be integers from 0 through 255: %S"
                  bytes))
    (let ((word (+ (* high 256) low)))
      (make-time-division
       :type (if (zerop (logand word #x8000))
                 'ticks-per-beat
               'frames-per-second)
       :value (logand word #x7fff)))))

(defun time-division-to-bytes (td)
  "Convert time-division struct TD into two MIDI division bytes."
  (unless (time-division-p td)
    (user-error "Not a MIDI time division: %S" td))
  (let* ((value (midi-time-division--check-value (td-value td)))
         (word (logior value
                       (if (eq (midi-time-division--check-type (td-type td))
                               'frames-per-second)
                           #x8000
                         0))))
    (list (ash word -8) (logand word #xff))))

(defun time-division-to-string (td)
  "Return a short description of time-division struct TD."
  (unless (time-division-p td)
    (user-error "Not a MIDI time division: %S" td))
  (midi-time-division--check-type (td-type td))
  (midi-time-division--check-value (td-value td))
  (format "Time division: %d %S" (td-value td) (td-type td)))

(provide 'midi-time-division)

;;; midi-time-division.el ends here
