;;; midi-event.el --- Standard MIDI events -*- lexical-binding: t; -*-

;;; Commentary:

;; Read, write, print, and query channel and meta events.

;;; Code:

(require 'cl-lib)
(require 'midi-channel-event)
(require 'midi-meta-event)
(require 'midi-system-exclusive-event)
(require 'midi-utils)

(cl-defstruct (midi-event (:type list) :named (:conc-name me-))
  "Represent a general midi event."
  (delta-time)
  (subevent))

(cl-defstruct midi-event-reader
  "Hold state needed while reading one MIDI track."
  (running-status))

;;; queries
(cl-defun me-subtype (me) (struct-type (me-subevent me)))

;;; read/write
(defun midi-event--read-subevent (status-byte first-data-byte)
  (cond ((< status-byte #xf0)
         (read-midi-channel-event status-byte first-data-byte))
        ((= status-byte #xff)
         (let* ((type-id (read-byte))
                (event-length
                 (car (midi-read-variable-length-integer)))
                (event-bytes (read-bytes event-length)))
           (read-midi-meta-event type-id event-bytes)))
        (t
         (read-midi-system-exclusive-event status-byte))))

(cl-defun read-midi-event (&optional reader)
  "Read one MIDI event, using running status stored in READER.
When READER is nil, the event must contain an explicit status byte."
  (let* ((delta-time (car (midi-read-variable-length-integer)))
         (status-or-data (read-byte))
         (running-status-p (< status-or-data #x80))
         (status-byte
          (if running-status-p
            (and reader (midi-event-reader-running-status reader))
            status-or-data)))
    (unless status-byte
      (error "MIDI running status used without a preceding channel status"))
    (when reader
      (setf (midi-event-reader-running-status reader)
            (and (< status-byte #xf0) status-byte)))
    (make-midi-event
     :delta-time delta-time
     :subevent
     (midi-event--read-subevent
      status-byte
      (and running-status-p status-or-data)))))
;;(read-midi-file "c:/Documents and Settings/matsb/My Documents/projects/UiO/midi-files/bach-chorals/000206b_.mid")

(cl-defun struct-to-bytes-function (struct)
  (intern-soft (format "%s-to-bytes" (if (symbolp struct) (symbol-name struct) struct))))

(cl-defun midi-event-to-bytes (e)
  (append (int-to-variable-length-quantity (me-delta-time e))
	  (funcall (struct-to-bytes-function (struct-name (me-subevent e)))
		   (me-subevent e))))

;;; print
(cl-defun struct-to-string-function (struct)
  (intern-soft (format "%s-to-string" (if (symbolp struct) (symbol-name struct) struct))))

(cl-defun midi-event-to-string (me)
  (format "%6d %s\n" 
    (me-delta-time me)
    (funcall (struct-to-string-function (struct-name (me-subevent me)))
	     (me-subevent me))))

;;; object queries
(cl-defun me-subsubtype (e)
  "Return the type of event E's nested subevent."
  (cl-case (me-subtype e)
    ((midi-channel-event) (mce-subtype (me-subevent e)))
    ((midi-meta-event) (mme-subtype (me-subevent e)))
    (otherwise (error "Unsupported MIDI event: %S" e))))

(cl-defun me-subsubevent (e)
  "Return event E's nested subevent."
  (cl-case (me-subtype e)
    ((midi-channel-event) (mce-subevent (me-subevent e)))
    ((midi-meta-event) (mme-subevent (me-subevent e)))
    (otherwise (error "Unsupported MIDI event: %S" e))))


;;; object related queries
(cl-defun midi-channel-events (events &optional channel)
  "Extracts from EVENTS all midi channel events for CHANNEL (0-15).
If CHANNEL is not specified, it returns the midi channel events
from all channels. Note. This methods discards
program (instrument) changes."
  (cl-loop for event in events
           when (and (eq (me-subtype event) 'midi-channel-event)
                     (or (not (numberp channel))
                         (= (mce-channel (me-subevent event))
                            channel)))
           collect event))

(cl-defun midi-meta-events (events)
  "Extracts from EVENTS all midi meta events."
  (cl-loop for event in events
           when (eq (me-subtype event) 'midi-meta-event)
           collect event))

(provide 'midi-event)

;;; midi-event.el ends here
