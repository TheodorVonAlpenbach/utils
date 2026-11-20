;;; midi-time-division.el --- MIDI time division -*- lexical-binding: t; -*-

;;; Commentary:

;; Convert the two-byte standard MIDI file time-division field.

;;; Code:

(require 'cl-lib)
(require 'mb-utils-math)

(defconst midi-smpte-frame-rates '(24 25 29 30)
  "Frame rates supported by the MIDI SMPTE time-division format.")

(cl-defstruct (time-division (:type list) :named (:conc-name td-))
  (type)
  (value)
  (ticks-per-frame))

(cl-defun bytes-to-time-division (bytes)
  "Convert the two-byte MIDI time division field BYTES to a structure."
  (cl-destructuring-bind (high-byte low-byte) bytes
    (if (< high-byte #x80)
      (make-time-division
       :type 'ticks-per-beat
       :value (bytes-to-int bytes))
      (let ((frame-rate (- (signed-byte-to-int high-byte))))
        (unless (memq frame-rate midi-smpte-frame-rates)
          (error "Invalid MIDI SMPTE frame rate: %d" frame-rate))
        (make-time-division
         :type 'frames-per-second
         :value frame-rate
         :ticks-per-frame low-byte)))))

(cl-defun time-division-to-bytes (td)
  "Convert time division structure TD to its two MIDI file bytes."
  (cl-case (td-type td)
    (ticks-per-beat
     (unless (and (integerp (td-value td))
                  (<= 1 (td-value td) #x7fff))
       (error "Invalid MIDI ticks per beat: %S" (td-value td)))
     (int-to-bytes (td-value td) 2))
    (frames-per-second
     (unless (memq (td-value td) midi-smpte-frame-rates)
       (error "Invalid MIDI SMPTE frame rate: %S" (td-value td)))
     (unless (and (integerp (td-ticks-per-frame td))
                  (<= 1 (td-ticks-per-frame td) #xff))
       (error "Invalid MIDI ticks per frame: %S" (td-ticks-per-frame td)))
     (list (int-to-signed-byte (- (td-value td)))
           (td-ticks-per-frame td)))
    (otherwise
     (error "Invalid MIDI time division type: %S" (td-type td)))))
;;(time-division-to-bytes (mf-time-division (test-midi)))

(cl-defun time-division-to-string (td)
  (cl-case (td-type td)
    (ticks-per-beat
     (format "Time division: %d ticks per beat" (td-value td)))
    (frames-per-second
     (format "Time division: %d frames per second, %d ticks per frame"
             (td-value td)
             (td-ticks-per-frame td)))
    (otherwise
     (error "Invalid MIDI time division type: %S" (td-type td)))))
;;(time-division-to-string (mf-time-division (test-midi)))

(provide 'midi-time-division)

;;; midi-time-division.el ends here
