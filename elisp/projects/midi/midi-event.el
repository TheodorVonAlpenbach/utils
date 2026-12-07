;;; midi-event.el --- MIDI track events -*- lexical-binding: t; -*-

;;; Commentary:

;; A track event is a variable-length delta time followed by one
;; channel, meta, or system-exclusive message.  A data byte below 128
;; reuses the previous channel status.  A meta or system-exclusive
;; event cancels that running status.  Writing always emits an
;; explicit status byte.

;;; Code:

(require 'cl-lib)
(require 'mb-utils-io)
(require 'midi-channel-event)
(require 'midi-meta-event)
(require 'midi-system-exclusive-event)
(require 'midi-utils)

(defvar-local midi-event--running-status nil
  "Channel status in effect for this hexl buffer, or nil.")

(defun midi-event-reset-running-status ()
  "Forget the running status in the current buffer."
  (setq midi-event--running-status nil))

(cl-defstruct (midi-event (:type list) :named (:conc-name me-))
  "A track event with DELTA-TIME and SUBEVENT."
  (delta-time)
  (subevent))

(defun me-subtype (event)
  "Return the type symbol of EVENT's subevent."
  (unless (midi-event-p event)
    (user-error "Not a MIDI event: %S" event))
  (let ((subevent (me-subevent event)))
    (unless (consp subevent)
      (user-error "MIDI event has no subevent: %S" event))
    (car subevent)))

(defun midi-event--converter (type purpose)
  "Return the TYPE converter named for PURPOSE, `bytes' or `string'."
  (let ((converter (intern-soft (format "%s-to-%s" type purpose))))
    (unless (and converter (fboundp converter))
      (user-error "No MIDI event %s converter for %s" purpose type))
    converter))

(defun midi-event--peek-byte ()
  "Return the next hexl byte without moving point."
  (hexl-char-after-point))

(defun midi-event--check-delta (delta)
  "Signal a user error unless DELTA is a MIDI variable-length value."
  (unless (and (integerp delta) (<= 0 delta #x0fffffff))
    (user-error "MIDI delta time out of range: %S" delta))
  delta)

(defun read-midi-event ()
  "Read one track event from the current hexl stream.
A data byte reuses the running channel status.  A meta or
system-exclusive event cancels that status."
  (let* ((delta (midi-event--check-delta
                 (car (midi-read-variable-length-integer))))
         (peek (midi-event--peek-byte))
         (status (if (>= peek #x80)
                     (progn (read-byte) peek)
                   (or midi-event--running-status
                       (user-error "MIDI running status is not set")))))
    (cond ((<= #x80 status #xef)
           (setq midi-event--running-status status)
           (make-midi-event
            :delta-time delta
            :subevent (read-midi-channel-event status)))
          ((= status #xff)
           (setq midi-event--running-status nil)
           (let* ((type-id (read-byte))
                  (length (car (midi-read-variable-length-integer)))
                  (bytes (read-bytes length)))
             (make-midi-event
              :delta-time delta
              :subevent (read-midi-meta-event type-id bytes))))
          ((memq status '(#xf0 #xf7))
           (setq midi-event--running-status nil)
           (let* ((length (car (midi-read-variable-length-integer)))
                  (bytes (read-bytes length)))
             (make-midi-event
              :delta-time delta
              :subevent (read-midi-system-exclusive-event status bytes))))
          (t (user-error "Unsupported MIDI status: %S" status)))))

(defun midi-event-to-bytes (event)
  "Return the delta time and message bytes of EVENT."
  (unless (midi-event-p event)
    (user-error "Not a MIDI event: %S" event))
  (let ((delta (midi-event--check-delta (me-delta-time event))))
    (append (midi-int-to-variable-length-quantity delta)
            (funcall (midi-event--converter (me-subtype event) "bytes")
                     (me-subevent event)))))

(defun midi-event-to-string (event)
  "Return a one-line description of EVENT, including its delta time."
  (unless (midi-event-p event)
    (user-error "Not a MIDI event: %S" event))
  (format "%6d %s\n"
          (me-delta-time event)
          (funcall (midi-event--converter (me-subtype event) "string")
                   (me-subevent event))))

(defun midi-event--sysex (event)
  "Return EVENT's system-exclusive payload, or signal a user error."
  (let ((sysex (me-subevent event)))
    (unless (midi-system-exclusive-event-p sysex)
      (user-error "Not a MIDI system-exclusive event: %S" sysex))
    sysex))

(defun me-subsubtype (event)
  "Return the payload type inside EVENT's channel, meta, or sysex."
  (cl-case (me-subtype event)
    (midi-channel-event (mce-subtype (me-subevent event)))
    (midi-meta-event (mme-subtype (me-subevent event)))
    (midi-system-exclusive-event
     (let ((status (mse-status (midi-event--sysex event))))
       (cl-case status
         (#xf0 'system-exclusive)
         (#xf7 'sysex-escape)
         (t (user-error "MIDI system-exclusive status out of range: %S"
                        status)))))
    (t (user-error "Unknown MIDI event type: %S" (me-subtype event)))))

(defun me-subsubevent (event)
  "Return the payload inside EVENT's channel, meta, or sysex."
  (cl-case (me-subtype event)
    (midi-channel-event (mce-subevent (me-subevent event)))
    (midi-meta-event (mme-subevent (me-subevent event)))
    (midi-system-exclusive-event (mse-data (midi-event--sysex event)))
    (t (user-error "Unknown MIDI event type: %S" (me-subtype event)))))

(defun midi-channel-events (events &optional channel)
  "Return the channel events in EVENTS.
When CHANNEL is a number, keep only events on that channel.
Program changes are included."
  (cl-loop for event in events
           when (and (eq (me-subtype event) 'midi-channel-event)
                     (or (not (numberp channel))
                         (= (mce-channel (me-subevent event)) channel)))
           collect event))

(defun midi-meta-events (events)
  "Return the meta events in EVENTS."
  (cl-loop for event in events
           when (eq (me-subtype event) 'midi-meta-event)
           collect event))

(provide 'midi-event)

;;; midi-event.el ends here
