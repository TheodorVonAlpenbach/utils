;;; midi-channel-event.el --- MIDI channel voice events -*- lexical-binding: t; -*-

;;; Commentary:

;; Channel voice messages use a status byte whose high nibble is the
;; event type and whose low nibble is the channel, 0 through 15.
;; Note, controller, key-pressure, and pitch-bend messages have two
;; data bytes.  Program change and channel pressure have one.
;; Program numbers on the wire are 0 through 127.  The instrument
;; table is 1 through 128, so acoustic grand piano is program 0 and
;; gunshot is program 127.  Pitch bend is a 14-bit value, little byte
;; first, with 8192 at center.

;;; Code:

(require 'cl-lib)
(require 'mb-utils-io)
(require 'midi-constants)
(require 'midi-pitch)

(cl-defstruct (midi-channel-event (:type list) :named (:conc-name mce-))
  "A channel voice event on CHANNEL with SUBEVENT."
  (channel)
  (subevent))

(cl-defstruct (note-off (:type list) :named)
  "A note-off with PITCH name and VELOCITY."
  (pitch)
  (velocity))

(cl-defstruct (note-on (:type list) :named)
  "A note-on with PITCH name and VELOCITY.
Velocity 0 is kept as a note-on."
  (pitch)
  (velocity))

(cl-defstruct (note-aftertouch (:type list) :named)
  "Key pressure for PITCH at PRESSURE."
  (pitch)
  (pressure))

(cl-defstruct (controller (:type list) :named)
  "A control change of TYPE to VALUE."
  (type)
  (value))

(cl-defstruct (program-change (:type list) :named)
  "A program change to INSTRUMENT."
  (instrument))

(cl-defstruct (channel-aftertouch (:type list) :named)
  )(
  "Channel pressure at PRESSURE."
  (pressure))

(cl-defstruct (pitch-bend (:type list) :named)
  "A 14-bit pitch bend VALUE from 0 through 16383."
  (value))

(defun midi-channel-event--byte (byte what)
  "Signal a user error unless BYTE is an integer from 0 through 127."
  (unless (and (integerp byte) (<= 0 byte 127))
    (user-error "MIDI %s out of range: %S" what byte))
  byte)

(defun midi-channel-event--data-length (type)
  "Return the data-byte count for channel-event TYPE."
  (if (memq type '(program-change channel-aftertouch)) 1 2))

(defun midi-channel-event--split-status (status-byte)
  "Return (TYPE-ID CHANNEL) for a channel-voice STATUS-BYTE."
  (unless (and (integerp status-byte) (<= 0 status-byte 255))
    (user-error "MIDI status byte out of range: %S" status-byte))
  (let ((type-id (ash status-byte -4))
        (channel (logand status-byte #xf)))
    (unless (<= #x8 type-id #xe)
      (user-error "Not a MIDI channel status: %S" status-byte))
    (list type-id channel)))

(defun midi-channel-event--status (type-id channel)
  "Return the status byte for TYPE-ID and CHANNEL."
  (unless (and (integerp channel) (<= 0 channel 15))
    (user-error "MIDI channel out of range: %S" channel))
  (unless (and (integerp type-id) (<= #x8 type-id #xe))
    (user-error "MIDI channel-event type out of range: %S" type-id))
  (+ (* type-id 16) channel))

(defun midi-channel-event--converter (type purpose)
  "Return the TYPE converter named for PURPOSE, `bytes' or `string'."
  (let ((converter (intern-soft (format "%s-to-%s" type purpose))))
    (unless (and converter (fboundp converter))
      (user-error "No MIDI channel-event %s converter for %s" purpose type))
    converter))

(defun mce-subtype (event)
  "Return the subevent type symbol of channel EVENT."
  (unless (midi-channel-event-p event)
    (user-error "Not a MIDI channel event: %S" event))
  (let ((subevent (mce-subevent event)))
    (unless (consp subevent)
      (user-error "MIDI channel event has no subevent: %S" event))
    (car subevent)))

(defun filter-mce-subevents (events subevent-types)
  "Return the channel EVENTS whose subtype is in SUBEVENT-TYPES."
  (cl-loop for event in events
           when (memq (mce-subtype event) subevent-types)
           collect event))

(defun create-note-off (pitch-byte velocity)
  "Return a note-off for PITCH-BYTE and VELOCITY."
  (make-note-off :pitch (midi-pitch-string pitch-byte)
                 :velocity (midi-channel-event--byte velocity "velocity")))

(defun create-note-on (pitch-byte velocity)
  "Return a note-on for PITCH-BYTE and VELOCITY."
  (make-note-on :pitch (midi-pitch-string pitch-byte)
                :velocity (midi-channel-event--byte velocity "velocity")))

(defun create-note-aftertouch (pitch-byte pressure)
  "Return key pressure for PITCH-BYTE at PRESSURE."
  (make-note-aftertouch
   :pitch (midi-pitch-string pitch-byte)
   :pressure (midi-channel-event--byte pressure "pressure")))

(defun create-controller (type-id value)
  "Return a controller event for TYPE-ID and VALUE."
  (let ((type (midi-controller-type type-id)))
    (unless type
      (user-error "Unknown MIDI controller: %S" type-id))
    (make-controller
     :type type
     :value (midi-channel-event--byte value "controller value"))))

(defun create-program-change (program)
  "Return a program change for the 0-based MIDI PROGRAM byte."
  (unless (and (integerp program) (<= 0 program 127))
    (user-error "MIDI program out of range: %S" program))
  (make-program-change :instrument (midi-instrument-name (1+ program))))

(defun create-channel-aftertouch (pressure)
  "Return channel pressure at PRESSURE."
  (make-channel-aftertouch
   :pressure (midi-channel-event--byte pressure "pressure")))

(defun create-pitch-bend (lsb msb)
  "Return a pitch bend from 7-bit LSB and MSB."
  (make-pitch-bend
   :value (+ (midi-channel-event--byte lsb "pitch bend")
             (* 128 (midi-channel-event--byte msb "pitch bend")))))

(defun create-mce-subevent-function (subevent)
  "Return the reader function for channel-event type SUBEVENT."
  (let ((creator (intern-soft (format "create-%s" subevent))))
    (unless (and creator (fboundp creator))
      (user-error "No MIDI channel-event reader for %s" subevent))
    creator))

(defun read-midi-channel-event (status-byte)
  "Read the channel event at STATUS-BYTE from the current hexl stream."
  (cl-destructuring-bind (type-id channel)
      (midi-channel-event--split-status status-byte)
    (let* ((type (or (mce-type type-id)
                     (user-error "Unknown MIDI channel-event id: %S" type-id)))
           (data (cl-loop repeat (midi-channel-event--data-length type)
                          collect (midi-channel-event--byte (read-byte)
                                                            "data byte"))))
      (make-midi-channel-event
       :channel channel
       :subevent (apply (create-mce-subevent-function type) data)))))

(defun note-off-to-bytes (event)
  "Return the pitch and velocity bytes of note-off EVENT."
  (unless (note-off-p event)
    (user-error "Not a MIDI note-off: %S" event))
  (list (midi-pitch-byte (note-off-pitch event))
        (midi-channel-event--byte (note-off-velocity event) "velocity")))

(defun note-on-to-bytes (event)
  "Return the pitch and velocity bytes of note-on EVENT."
  (unless (note-on-p event)
    (user-error "Not a MIDI note-on: %S" event))
  (list (midi-pitch-byte (note-on-pitch event))
        (midi-channel-event--byte (note-on-velocity event) "velocity")))

(defun note-aftertouch-to-bytes (event)
  "Return the pitch and pressure bytes of key-pressure EVENT."
  (unless (note-aftertouch-p event)
    (user-error "Not a MIDI note-aftertouch: %S" event))
  (list (midi-pitch-byte (note-aftertouch-pitch event))
        (midi-channel-event--byte (note-aftertouch-pressure event) "pressure")))

(defun controller-to-bytes (event)
  "Return the controller number and value of EVENT."
  (unless (controller-p event)
    (user-error "Not a MIDI controller event: %S" event))
  (let ((type-id (midi-controller-type-id (controller-type event))))
    (unless type-id
      (user-error "Unknown MIDI controller: %S" (controller-type event)))
    (list type-id
          (midi-channel-event--byte (controller-value event)
                                    "controller value"))))

(defun program-change-to-bytes (event)
  "Return the 0-based program byte of EVENT."
  (unless (program-change-p event)
    (user-error "Not a MIDI program change: %S" event))
  (let ((id (midi-instrument-id (program-change-instrument event))))
    (unless (and id (<= 1 id 128))
      (user-error "Unknown MIDI instrument: %S"
                  (program-change-instrument event)))
    (list (1- id))))

(defun channel-aftertouch-to-bytes (event)
  "Return the pressure byte of channel-pressure EVENT."
  (unless (channel-aftertouch-p event)
    (user-error "Not a MIDI channel-aftertouch: %S" event))
  (list (midi-channel-event--byte (channel-aftertouch-pressure event)
                                  "pressure")))

(defun pitch-bend-to-bytes (event)
  "Return the little-byte-first 14-bit bend of EVENT."
  (unless (pitch-bend-p event)
    (user-error "Not a MIDI pitch bend: %S" event))
  (let ((value (pitch-bend-value event)))
    (unless (and (integerp value) (<= 0 value 16383))
      (user-error "MIDI pitch bend out of range: %S" value))
    (list (logand value #x7f) (ash value -7))))

(defun midi-channel-event-to-bytes (event)
  "Return the status byte and data bytes of channel EVENT."
  (let* ((subtype (mce-subtype event))
         (type-id (or (mce-type-id subtype)
                      (user-error "Unknown MIDI channel-event type: %S"
                                  subtype))))
    (cons (midi-channel-event--status type-id (mce-channel event))
          (funcall (midi-channel-event--converter subtype "bytes")
                   (mce-subevent event)))))

(defun note-off-to-string (event)
  "Return a short description of note-off EVENT."
  (unless (note-off-p event)
    (user-error "Not a MIDI note-off: %S" event))
  (format "%s %d" (note-off-pitch event) (note-off-velocity event)))

(defun note-on-to-string (event)
  "Return a short description of note-on EVENT."
  (unless (note-on-p event)
    (user-error "Not a MIDI note-on: %S" event))
  (format "%s %d" (note-on-pitch event) (note-on-velocity event)))

(defun note-aftertouch-to-string (event)
  "Return a short description of key-pressure EVENT."
  (unless (note-aftertouch-p event)
    (user-error "Not a MIDI note-aftertouch: %S" event))
  (format "%s %d"
          (note-aftertouch-pitch event)
          (note-aftertouch-pressure event)))

(defun controller-to-string (event)
  "Return a short description of controller EVENT."
  (unless (controller-p event)
    (user-error "Not a MIDI controller event: %S" event))
  (format "%S %d" (controller-type event) (controller-value event)))

(defun program-change-to-string (event)
  "Return a short description of program-change EVENT."
  (unless (program-change-p event)
    (user-error "Not a MIDI program change: %S" event))
  (format "%S" (program-change-instrument event)))

(defun channel-aftertouch-to-string (event)
  "Return a short description of channel-pressure EVENT."
  (unless (channel-aftertouch-p event)
    (user-error "Not a MIDI channel-aftertouch: %S" event))
  (format "%d" (channel-aftertouch-pressure event)))

(defun pitch-bend-to-string (event)
  "Return a short description of pitch-bend EVENT."
  (unless (pitch-bend-p event)
    (user-error "Not a MIDI pitch bend: %S" event))
  (format "%d" (pitch-bend-value event)))

(defun midi-channel-event-to-string (event)
  "Return a short description of channel EVENT."
  (let ((subtype (mce-subtype event)))
    (format "%S %s"
            subtype
            (funcall (midi-channel-event--converter subtype "string")
                     (mce-subevent event)))))

(provide 'midi-channel-event)

;;; midi-channel-event.el ends here
