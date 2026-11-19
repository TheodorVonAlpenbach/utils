;;; midi-system-exclusive-event.el --- MIDI system exclusive events -*- lexical-binding: t; -*-

;;; Commentary:

;; Reading and writing system exclusive events in standard MIDI files.

;;; Code:

(require 'cl-lib)
(require 'midi-utils)

(cl-defstruct (midi-system-exclusive-event
               (:type list) :named (:conc-name mse-))
  "Represent a system exclusive event in a standard MIDI file."
  (status-byte #xf0)
  (data))

(cl-defun read-midi-system-exclusive-event (status-byte)
  "Read a system exclusive event beginning with STATUS-BYTE.
STATUS-BYTE must be either #xf0 or #xf7."
  (unless (memq status-byte '(#xf0 #xf7))
    (error "Invalid system exclusive status byte: %#x" status-byte))
  (let ((length (car (midi-read-variable-length-integer))))
    (make-midi-system-exclusive-event
     :status-byte status-byte
     :data (read-bytes length))))

(cl-defun midi-system-exclusive-event-to-bytes (event)
  "Encode system exclusive EVENT as standard MIDI file bytes."
  (let ((status-byte (mse-status-byte event))
        (data (mse-data event)))
    (unless (memq status-byte '(#xf0 #xf7))
      (error "Invalid system exclusive status byte: %#x" status-byte))
    (append (list status-byte)
            (midi-int-to-variable-length-quantity (length data))
            data)))

(cl-defun midi-system-exclusive-event-to-string (event)
  "Return a compact description of system exclusive EVENT."
  (format "System exclusive %#x: %d bytes"
          (mse-status-byte event)
          (length (mse-data event))))

(provide 'midi-system-exclusive-event)

;;; midi-system-exclusive-event.el ends here
