;;; midi-channel-event.el --- MIDI channel events -*- lexical-binding: t; -*-

;;; Commentary:

;; Structures and byte conversion for standard MIDI channel events.

;;; Code:

(require 'cl-lib)
(require 'mb-utils-div)
(require 'mb-utils-io)
(require 'mb-utils-math)
(require 'midi-pitch)
(require 'midi-constants)
(require 'midi-utils)

(declare-function struct-to-bytes-function "midi-event")
(declare-function struct-to-string-function "midi-event")

;;; channel events
;; length: 3 bytes (always)
;; format: (midi-channel-event-type midi-channel parameter-1 parameter-2)

(cl-defstruct (midi-channel-event (:type list) :named (:conc-name mce-))
  (channel)
  (subevent))

;;; queries
(cl-defun mce-subtype (mce) (struct-type (mce-subevent mce)))

(cl-defun filter-mce-subevents (mce-list subevent-types)
  (copy-if (bind #'member subevent-types) mce-list :key #'mce-subtype))

(cl-defstruct (note-off (:type list) :named)
  (pitch)
  (velocity))

(cl-defstruct (note-on (:type list) :named)
  (pitch)
  (velocity))

(cl-defstruct (note-aftertouch (:type list) :named)
  (pitch)
  (pressure))

(cl-defstruct (controller (:type list) :named)
  (type)
  (value))

(cl-defstruct (program-change (:type list) :named)
  (instrument))

(cl-defstruct (channel-aftertouch (:type list) :named)
  (pressure))

(cl-defstruct (pitch-bend (:type list) :named)
  (value))


;;; Reader functions: all create-<subevent> must take to byte parameters
(cl-defun create-note-off (pitch-byte velocity)
  (make-note-off :pitch (midi-pitch-string pitch-byte) :velocity velocity))

(cl-defun create-note-on (pitch-byte velocity)
  (make-note-on :pitch (midi-pitch-string pitch-byte) :velocity velocity))

(cl-defun create-note-aftertouch (pitch-byte pressure)
  (make-note-aftertouch :pitch (midi-pitch-string pitch-byte)
                        :pressure pressure))

(cl-defun create-controller (type-id value)
  (make-controller :type (midi-controller-type type-id) :value value))

(cl-defun create-program-change (instrument-id)
  (make-program-change :instrument (midi-instrument-name instrument-id)))

(cl-defun create-channel-aftertouch (pressure)
  (make-channel-aftertouch :pressure pressure))

(cl-defun create-pitch-bend (least-significant most-significant)
  (make-pitch-bend :value (+ least-significant
                             (ash most-significant 7))))

(cl-defun create-mce-subevent-function (subevent)
  (intern-soft (format "create-%s" (symbol-name subevent))))

(cl-defun read-midi-channel-event (status-byte &optional first-data-byte)
  (unless (and (integerp status-byte) (<= #x80 status-byte #xef))
    (error "Invalid MIDI channel status byte: %S" status-byte))
  (cl-destructuring-bind (type-id channel) (split-byte status-byte)
    (let* ((type (mce-type type-id))
           (creator (create-mce-subevent-function type))
           (argument-count
            (if (memq type '(program-change channel-aftertouch))
              1
              2))
           (arguments
            (if first-data-byte
              (cons first-data-byte (read-bytes (1- argument-count)))
              (read-bytes argument-count))))
      (midi-validate-data-bytes arguments)
      (make-midi-channel-event
       :channel channel
       :subevent (apply creator arguments)))))

;;; Converters to byte lists
(cl-defun note-off-to-bytes (e)
  (list (midi-pitch-byte (note-off-pitch e))
	(note-off-velocity e)))

(cl-defun note-on-to-bytes (e)
  (list (midi-pitch-byte (note-on-pitch e))
	(note-on-velocity e)))

(cl-defun note-aftertouch-to-bytes (e)
  (list (midi-pitch-byte (note-aftertouch-pitch e))
        (note-aftertouch-pressure e)))

(cl-defun controller-to-bytes (e)
  (list (midi-controller-type-id (controller-type e))
	(controller-value e)))

(cl-defun program-change-to-bytes (e)
  (list (midi-instrument-id (program-change-instrument e))))

(cl-defun channel-aftertouch-to-bytes (e)
  (list (channel-aftertouch-pressure e)))

(cl-defun pitch-bend-to-bytes (e)
  (list (logand (pitch-bend-value e) #x7f)
        (ash (pitch-bend-value e) -7)))

(cl-defun midi-channel-event-to-bytes (mce)
  (unless (and (integerp (mce-channel mce))
               (<= 0 (mce-channel mce) 15))
    (error "Invalid MIDI channel: %S" (mce-channel mce)))
  (let ((data-bytes
         (funcall (struct-to-bytes-function (mce-subtype mce))
                  (mce-subevent mce))))
    (midi-validate-data-bytes data-bytes)
    (cons (join-ints (mce-type-id (mce-subtype mce))
                     (mce-channel mce))
          data-bytes)))
;;(midi-channel-event-to-bytes (make-midi-channel-event :channel 2 :subevent (make-note-on :pitch "E7" :velocity 100)))

;;; print
(cl-defun note-off-to-string (off)
  (format "%s %d" (note-off-pitch off) (note-off-velocity off)))

(cl-defun note-on-to-string (on)
  (format "%s %d" (note-on-pitch on) (note-on-velocity on)))

(cl-defun note-aftertouch-to-string (event)
  (format "%s %d"
          (note-aftertouch-pitch event)
          (note-aftertouch-pressure event)))

(cl-defun controller-to-string (c)
  (format "%S %d" (controller-type c) (controller-value c)))

(cl-defun program-change-to-string (pc)
  (format "%d" (program-change-instrument pc)))

(cl-defun channel-aftertouch-to-string (event)
  (format "%d" (channel-aftertouch-pressure event)))

(cl-defun pitch-bend-to-string (event)
  (format "%d" (pitch-bend-value event)))

(cl-defun midi-channel-event-to-string (mce)
  (format "%S %s" 
    (struct-type (mce-subevent mce))
    (funcall (struct-to-string-function (struct-name (mce-subevent mce)))
	     (mce-subevent mce))))

(provide 'midi-channel-event)

;;; midi-channel-event.el ends here
