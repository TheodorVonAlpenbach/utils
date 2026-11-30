;;; midi-system-exclusive-event.el --- Sysex -*- lexical-binding: t; -*-

;;; Commentary:

;; A system-exclusive track event is F0 or F7, a variable-length
;; count, and that many data bytes.  The count does not include the
;; status byte.  An F0 message is transmitted with a fresh F0 before
;; the stored bytes.  An F7 message is transmitted as stored.

;;; Code:

(require 'cl-lib)

(cl-defstruct (midi-system-exclusive-event
               (:type list) :named (:conc-name mse-))
  "A system-exclusive event with STATUS and DATA.
STATUS is #xf0 or #xf7.  DATA is the byte list that follows the
variable-length count."
  (status)
  (data))

(defun midi-system-exclusive-event--status (status)
  "Signal a user error unless STATUS is #xf0 or #xf7."
  (unless (memq status '(#xf0 #xf7))
    (user-error "MIDI system-exclusive status out of range: %S" status))
  status)

(defun midi-system-exclusive-event--data (bytes)
  "Signal a user error unless BYTES is a list of MIDI bytes."
  (unless (proper-list-p bytes)
    (user-error "MIDI system-exclusive data must be a list: %S" bytes))
  (dolist (byte bytes)
    (unless (and (integerp byte) (<= 0 byte 255))
      (user-error "MIDI byte out of range: %S" byte)))
  bytes)

(defun midi-system-exclusive-event--check (event)
  "Signal a user error unless EVENT is a system-exclusive event."
  (unless (midi-system-exclusive-event-p event)
    (user-error "Not a MIDI system-exclusive event: %S" event))
  (midi-system-exclusive-event--status (mse-status event))
  (midi-system-exclusive-event--data (mse-data event))
  event)

(defun midi-system-exclusive-event--vlq (integer)
  "Return INTEGER as a MIDI variable-length quantity."
  (unless (and (integerp integer) (<= 0 integer #x0fffffff))
    (user-error "MIDI system-exclusive length out of range: %S" integer))
  (let ((groups (if (zerop integer)
                    '(0)
                  (cl-loop for value = integer then (ash value -7)
                           while (> value 0)
                           collect (logand value #x7f)))))
    (nreverse
     (cl-loop for group in groups
              for continuation = nil then t
              collect (if continuation (logior group #x80) group)))))

(defun read-midi-system-exclusive-event (status bytes)
  "Return a system-exclusive event for STATUS and BYTES."
  (make-midi-system-exclusive-event
   :status (midi-system-exclusive-event--status status)
   :data (midi-system-exclusive-event--data bytes)))

(defun midi-system-exclusive-event-to-bytes (event)
  "Return the status, length, and data bytes of EVENT."
  (midi-system-exclusive-event--check event)
  (let ((data (mse-data event)))
    (cons (mse-status event)
          (append (midi-system-exclusive-event--vlq (length data))
                  data))))

(defun midi-system-exclusive-event-to-string (event)
  "Return a short description of system-exclusive EVENT."
  (midi-system-exclusive-event--check event)
  (let ((name (if (= (mse-status event) #xf0)
                  "system-exclusive"
                "sysex-escape"))
        (hex (cl-loop for byte in (mse-data event)
                      concat (format " %02X" byte))))
    (if (zerop (length hex))
        name
      (concat name hex))))

(provide 'midi-system-exclusive-event)

;;; midi-system-exclusive-event.el ends here
