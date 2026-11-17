;;; midi-time-division.el --- MIDI time division -*- lexical-binding: t; -*-

;;; Commentary:

;; Convert the two-byte standard MIDI file time-division field.

;;; Code:

(require 'cl-lib)
(require 'mb-utils-math)

(cl-defstruct (time-division (:type list) :named (:conc-name td-))
  (type) ;'ticks-per-beat or 'frames-per-second
  (value))

(cl-defun bytes-to-time-division (bytes)
  "Converts a list of two BYTES to a time-division struct.
First bit defines time division type while the remaining 15 bits
defines the value itself."
  (let* ((td-int (bytes-to-int bytes))
	 (type-bit (nth-bit td-int 15))
	 (value (logand td-int #x7FFF)))
    (make-time-division
     :type (nth type-bit '(ticks-per-beat frames-per-second))
     :value value)))

(cl-defun time-division-to-bytes (td)
  "Converts a time-division struct to MIDI file bytes."
  (int-to-bytes (+ (* (cl-position (td-type td)
				     '(ticks-per-beat frames-per-second))
			(expt 2 15))
		     (td-value td))
		2))
;;(time-division-to-bytes (mf-time-division (test-midi)))

(cl-defun time-division-to-string (td)
  (format "Time division: %d %S" (td-value td) (td-type  td)))
;;(time-division-to-string (mf-time-division (test-midi)))

(provide 'midi-time-division)

;;; midi-time-division.el ends here
