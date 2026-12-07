;;; midi-meta-event.el --- MIDI meta events -*- lexical-binding: t; -*-

;;; Commentary:

;; A meta event on the wire is FF, a type byte, a variable-length
;; length, and the data.  Text is kept as a byte string.  The tempo
;; slot `ms-per-quarter-note' holds microseconds per quarter note.
;; The time-signature denominator is the MIDI exponent byte, so 2
;; means a quarter note.  The SMPTE hour byte is 0rrhhhhh: the rr
;; bits are decoded into the frame rate and drop-frame flag, and the
;; low five bits are the hours.

;;; Code:

(require 'cl-lib)
(require 'midi-constants)
(require 'midi-pitch)

(cl-defstruct (midi-meta-event (:type list) :named (:conc-name mme-))
  "A meta event whose payload is SUBEVENT."
  (subevent))

(cl-defstruct (sequence-number (:type list) :named)
  "A sequence number with MSB and LSB."
  (msb)
  (lsb))

(cl-defstruct (text-event (:type list) :named)
  "Free text."
  (text))

(cl-defstruct (copyright-notice (:type list) :named)
  "A copyright notice."
  (text))

(cl-defstruct (sequence-or-track-name (:type list) :named)
  "A sequence or track name."
  (text))

(cl-defstruct (instrument-name (:type list) :named)
  "An instrument name."
  (text))

(cl-defstruct (lyrics (:type list) :named)
  "Lyric text."
  (text))

(cl-defstruct (midi-marker (:type list) :named)
  "A marker.
The name is prefixed so it does not clash with Emacs markers."
  (text))

(cl-defstruct (cue-point (:type list) :named)
  "A cue point."
  (text))

(cl-defstruct (other-text-event (:type list) :named)
  "Text that does not fit another text meta event."
  (text))

(cl-defstruct (midi-channel-prefix (:type list) :named)
  "The channel prefix CHANNEL, from 0 through 15."
  (channel))

(cl-defstruct (end-of-track (:type list) :named)
  "The required end of a track.")

(cl-defstruct (set-tempo (:type list) :named)
  "Tempo as microseconds per quarter note.
The slot name says milliseconds; the value is microseconds."
  (ms-per-quarter-note))

(cl-defstruct (smpte-offset (:type list) :named)
  "An SMPTE offset.
FRAME-RATE is 24, 25, or 30.  DROP-FRAME-P is non-nil only for
30 fps drop-frame.  Both are encoded in the hour byte on the wire."
  (hours)
  (minutes)
  (seconds)
  (frames)
  (sub-frames)
  (frame-rate 24)
  (drop-frame-p nil))

(defconst midi-meta-event--smpte-rates
  '((0 24 nil) (1 25 nil) (2 30 t) (3 30 nil))
  "SMPTE hour-byte rate codes as (CODE FRAME-RATE DROP-FRAME-P).")

(cl-defstruct (midi-time-signature (:type list) :named)
  "A time signature.
DENOMINATOR is the MIDI exponent: the time unit is 2^DENOMINATOR."
  (numerator)
  (denominator)
  (metronome-pulse)
  (32nd-notes-per-quarter-note))

(cl-defstruct (key-signature (:type list) :named)
  "A key signature.
ACCIDENTALS is -7 through 7.  MODE is `major' or `minor'."
  (accidentals)
  (mode))

(cl-defstruct (sequencer-specific (:type list) :named)
  "An opaque sequencer blob, as a list of bytes."
  (blob))

(defun midi-meta-event--byte (byte what)
  "Signal a user error unless BYTE is an integer from 0 through 255."
  (unless (and (integerp byte) (<= 0 byte 255))
    (user-error "MIDI %s out of range: %S" what byte))
  byte)

(defun midi-meta-event--bytes (value what)
  "Return VALUE as a list of bytes."
  (let ((tail value)
        bytes)
    (while (consp tail)
      (push (midi-meta-event--byte (car tail) what) bytes)
      (setq tail (cdr tail)))
    (unless (null tail)
      (user-error "MIDI %s must be a list of bytes: %S" what value))
    (nreverse bytes)))

(defun midi-meta-event--fixed (value length what)
  "Return VALUE when it is a list of exactly LENGTH bytes."
  (let ((bytes (midi-meta-event--bytes value what)))
    (unless (= (length bytes) length)
      (user-error "MIDI %s must be %d bytes: %S" what length value))
    bytes))

(defun midi-meta-event--integer (bytes)
  "Return the big-endian integer in BYTES."
  (cl-loop for byte in bytes
           for value = byte then (+ (* value 256) byte)
           finally return value))

(defun midi-meta-event--integer-bytes (integer length what)
  "Return INTEGER as LENGTH big-endian bytes."
  (unless (and (integerp integer)
               (<= 0 integer (1- (expt 256 length))))
    (user-error "MIDI %s out of range: %S" what integer))
  (cl-loop for shift from (* 8 (1- length)) downto 0 by 8
           collect (logand (ash integer (- shift)) #xff)))

(defun midi-meta-event--vlq (integer)
  "Return INTEGER as a MIDI variable-length quantity."
  (unless (and (integerp integer) (<= 0 integer #x0fffffff))
    (user-error "MIDI length out of range: %S" integer))
  (let ((groups (if (zerop integer)
                    '(0)
                  (cl-loop for value = integer then (ash value -7)
                           while (> value 0)
                           collect (logand value #x7f)))))
    (nreverse
     (cl-loop for group in groups
              for continuation = nil then t
              collect (if continuation (logior group #x80) group)))))

(defun midi-meta-event--text (bytes)
  "Return BYTES as a unibyte string."
  (let* ((bytes (midi-meta-event--bytes bytes "text"))
         (text (make-string (length bytes) 0 nil)))
    (cl-loop for byte in bytes
             for index from 0
             do (aset text index byte))
    text))

(defun midi-meta-event--text-bytes (text)
  "Return TEXT as a variable-length length and its bytes."
  (unless (stringp text)
    (user-error "MIDI text must be a string: %S" text))
  (let ((bytes (cl-loop for char across text
                        collect (if (<= 0 char 255)
                                    char
                                  (user-error "MIDI text is not a byte string: %S"
                                              text)))))
    (append (midi-meta-event--vlq (length bytes)) bytes)))

(defun midi-meta-event--check-text (event predicate)
  "Signal a user error unless EVENT satisfies PREDICATE."
  (unless (funcall predicate event)
    (user-error "Not a MIDI text event: %S" event))
  event)

(defun midi-meta-event--converter (type purpose)
  "Return the TYPE converter named for PURPOSE, `bytes' or `string'."
  (let ((converter (intern-soft (format "%s-to-%s" type purpose))))
    (unless (and converter (fboundp converter))
      (user-error "No MIDI meta-event %s converter for %s" purpose type))
    converter))

(defun midi-meta-event--filter-subtype (event)
  "Return the meta subtype of EVENT, or nil when it is another event.
EVENT may be a meta event or a midi-event list whose subevent is one."
  (cond ((midi-meta-event-p event)
         (mme-subtype event))
        ((and (consp event) (eq (car event) 'midi-event))
         (let ((subevent (nth 2 event)))
           (when (midi-meta-event-p subevent)
             (mme-subtype subevent))))
        (t (user-error "Not a MIDI event: %S" event))))

(defun mme-subtype (event)
  "Return the payload type of meta EVENT."
  (unless (midi-meta-event-p event)
    (user-error "Not a MIDI meta event: %S" event))
  (let ((subevent (mme-subevent event)))
    (unless (consp subevent)
      (user-error "MIDI meta event has no payload: %S" event))
    (car subevent)))

(defun mme-subevents (events subevent-types)
  "Return EVENTS whose meta subtype is in SUBEVENT-TYPES.
Each element may be a meta event or a midi-event that wraps one.
Other midi-events are skipped."
  (cl-loop for event in events
           when (memq (midi-meta-event--filter-subtype event) subevent-types)
           collect event))

(defun set-tempo-to-bpm (tempo)
  "Return beats per minute for TEMPO.
TEMPO nil returns nil.  The tempo slot stores microseconds."
  (when tempo
    (unless (set-tempo-p tempo)
      (user-error "Not a MIDI set-tempo: %S" tempo))
    (let ((microseconds (set-tempo-ms-per-quarter-note tempo)))
      (unless (and (integerp microseconds) (> microseconds 0))
        (user-error "MIDI tempo out of range: %S" microseconds))
      (/ 60000000.0 microseconds))))

(defun setf-tempo-bpm (tempo bpm)
  "Set TEMPO from BPM and return the stored microseconds.
An integer BPM uses truncating division, matching the previous formula."
  (unless (set-tempo-p tempo)
    (user-error "Not a MIDI set-tempo: %S" tempo))
  (unless (and (numberp bpm) (> bpm 0))
    (user-error "MIDI tempo in beats per minute out of range: %S" bpm))
  (let ((microseconds (round (/ (* 60 1000000) bpm))))
    (unless (< 0 microseconds #x1000000)
      (user-error "MIDI tempo out of range: %S" bpm))
    (setf (set-tempo-ms-per-quarter-note tempo) microseconds)))

(defun create-sequence-number (bytes)
  "Return a sequence number from two BYTES."
  (cl-destructuring-bind (msb lsb)
      (midi-meta-event--fixed bytes 2 "sequence number")
    (make-sequence-number :msb msb :lsb lsb)))

(defun create-text-event (bytes)
  "Return a text event from BYTES."
  (make-text-event :text (midi-meta-event--text bytes)))

(defun create-copyright-notice (bytes)
  "Return a copyright notice from BYTES."
  (make-copyright-notice :text (midi-meta-event--text bytes)))

(defun create-sequence-or-track-name (bytes)
  "Return a sequence or track name from BYTES."
  (make-sequence-or-track-name :text (midi-meta-event--text bytes)))

(defun create-instrument-name (bytes)
  "Return an instrument name from BYTES."
  (make-instrument-name :text (midi-meta-event--text bytes)))

(defun create-lyrics (bytes)
  "Return lyrics from BYTES."
  (make-lyrics :text (midi-meta-event--text bytes)))

(defun create-midi-marker (bytes)
  "Return a marker from BYTES."
  (make-midi-marker :text (midi-meta-event--text bytes)))

(defun create-cue-point (bytes)
  "Return a cue point from BYTES."
  (make-cue-point :text (midi-meta-event--text bytes)))

(defun create-other-text-event (bytes)
  "Return an other-text event from BYTES."
  (make-other-text-event :text (midi-meta-event--text bytes)))

(defun create-midi-channel-prefix (bytes)
  "Return a channel prefix from one channel BYTE."
  (let ((channel (car (midi-meta-event--fixed bytes 1 "channel prefix"))))
    (unless (<= channel 15)
      (user-error "MIDI channel prefix out of range: %S" channel))
    (make-midi-channel-prefix :channel channel)))

(defun create-end-of-track (bytes)
  "Return an end-of-track event.  BYTES must be nil."
  (when bytes
    (user-error "MIDI end-of-track must be empty: %S" bytes))
  (make-end-of-track))

(defun create-set-tempo (bytes)
  "Return a tempo from three big-endian BYTES."
  (make-set-tempo
   :ms-per-quarter-note
   (midi-meta-event--integer
    (midi-meta-event--fixed bytes 3 "set-tempo"))))

(defun create-smpte-offset (bytes)
  "Return an SMPTE offset from five BYTES.
The hour byte is 0rrhhhhh, where rr is the frame-rate code."
  (cl-destructuring-bind (hour-byte minutes seconds frames sub-frames)
      (midi-meta-event--fixed bytes 5 "SMPTE offset")
    (unless (< hour-byte #x80)
      (user-error "MIDI SMPTE hour byte out of range: %S" hour-byte))
    (cl-destructuring-bind (frame-rate drop-frame-p)
        (cdr (assq (ash hour-byte -5) midi-meta-event--smpte-rates))
      (make-smpte-offset :hours (logand hour-byte #x1f)
                         :minutes minutes
                         :seconds seconds
                         :frames frames
                         :sub-frames sub-frames
                         :frame-rate frame-rate
                         :drop-frame-p drop-frame-p))))

(defun create-midi-time-signature (bytes)
  "Return a time signature from four BYTES."
  (cl-destructuring-bind
      (numerator denominator metronome thirty-seconds)
      (midi-meta-event--fixed bytes 4 "time signature")
    (make-midi-time-signature
     :numerator numerator
     :denominator denominator
     :metronome-pulse metronome
     :32nd-notes-per-quarter-note thirty-seconds)))

(defun create-key-signature (bytes)
  "Return a key signature from two BYTES."
  (cl-destructuring-bind (accidentals mode)
      (midi-meta-event--fixed bytes 2 "key signature")
    (let ((key (if (< accidentals 128) accidentals (- accidentals 256))))
      (unless (<= -7 key 7)
        (user-error "MIDI key signature out of range: %S" accidentals))
      (make-key-signature :accidentals key :mode (midi-mode mode)))))

(defun create-sequencer-specific (bytes)
  "Return a sequencer-specific event from BYTES."
  (make-sequencer-specific :blob (midi-meta-event--bytes bytes "sequencer data")))

(defun create-mme-subevent-function (subevent)
  "Return the reader function for meta-event type SUBEVENT."
  (let ((creator (intern-soft (format "create-%s" subevent))))
    (unless (and creator (fboundp creator))
      (user-error "No MIDI meta-event reader for %s" subevent))
    creator))

(defun read-midi-meta-event (type-id bytes)
  "Return the meta event for TYPE-ID and data BYTES."
  (let ((type (or (mme-type type-id)
                  (user-error "Unknown MIDI meta-event id: %S" type-id))))
    (make-midi-meta-event
     :subevent (funcall (create-mme-subevent-function type) bytes))))

(defun sequence-number-to-bytes (event)
  "Return the length and bytes of sequence-number EVENT."
  (unless (sequence-number-p event)
    (user-error "Not a MIDI sequence number: %S" event))
  (append (midi-meta-event--vlq 2)
          (midi-meta-event--fixed
           (list (sequence-number-msb event) (sequence-number-lsb event))
           2 "sequence number")))

(defun text-event-to-bytes (event)
  "Return the length and bytes of text EVENT."
  (midi-meta-event--text-bytes
   (text-event-text (midi-meta-event--check-text event #'text-event-p))))

(defun copyright-notice-to-bytes (event)
  "Return the length and bytes of copyright EVENT."
  (midi-meta-event--text-bytes
   (copyright-notice-text
    (midi-meta-event--check-text event #'copyright-notice-p))))

(defun sequence-or-track-name-to-bytes (event)
  "Return the length and bytes of track-name EVENT."
  (midi-meta-event--text-bytes
   (sequence-or-track-name-text
    (midi-meta-event--check-text event #'sequence-or-track-name-p))))

(defun instrument-name-to-bytes (event)
  "Return the length and bytes of instrument-name EVENT."
  (midi-meta-event--text-bytes
   (instrument-name-text
    (midi-meta-event--check-text event #'instrument-name-p))))

(defun lyrics-to-bytes (event)
  "Return the length and bytes of lyric EVENT."
  (midi-meta-event--text-bytes
   (lyrics-text (midi-meta-event--check-text event #'lyrics-p))))

(defun midi-marker-to-bytes (event)
  "Return the length and bytes of marker EVENT."
  (midi-meta-event--text-bytes
   (midi-marker-text (midi-meta-event--check-text event #'midi-marker-p))))

(defun cue-point-to-bytes (event)
  "Return the length and bytes of cue-point EVENT."
  (midi-meta-event--text-bytes
   (cue-point-text (midi-meta-event--check-text event #'cue-point-p))))

(defun other-text-event-to-bytes (event)
  "Return the length and bytes of other-text EVENT."
  (midi-meta-event--text-bytes
   (other-text-event-text
    (midi-meta-event--check-text event #'other-text-event-p))))

(defun midi-channel-prefix-to-bytes (event)
  "Return the length and channel byte of EVENT."
  (unless (midi-channel-prefix-p event)
    (user-error "Not a MIDI channel prefix: %S" event))
  (let ((channel (midi-channel-prefix-channel event)))
    (unless (and (integerp channel) (<= 0 channel 15))
      (user-error "MIDI channel prefix out of range: %S" channel))
    (append (midi-meta-event--vlq 1) (list channel))))

(defun end-of-track-to-bytes (event)
  "Return the empty payload of end-of-track EVENT."
  (unless (end-of-track-p event)
    (user-error "Not a MIDI end-of-track: %S" event))
  (midi-meta-event--vlq 0))

(defun set-tempo-to-bytes (event)
  "Return the length and three tempo bytes of EVENT."
  (unless (set-tempo-p event)
    (user-error "Not a MIDI set-tempo: %S" event))
  (append (midi-meta-event--vlq 3)
          (midi-meta-event--integer-bytes
           (set-tempo-ms-per-quarter-note event) 3 "set-tempo")))

(defun smpte-offset-to-bytes (event)
  "Return the length and five SMPTE bytes of EVENT."
  (unless (smpte-offset-p event)
    (user-error "Not a MIDI SMPTE offset: %S" event))
  (let* ((hours (smpte-offset-hours event))
         (frame-rate (smpte-offset-frame-rate event))
         (drop-frame-p (and (smpte-offset-drop-frame-p event) t))
         (code (cl-loop for (code rate drop) in midi-meta-event--smpte-rates
                        when (and (eql rate frame-rate) (eq drop drop-frame-p))
                        return code)))
    (unless (and (integerp hours) (<= 0 hours #x1f))
      (user-error "MIDI SMPTE hours out of range: %S" hours))
    (unless code
      (user-error "Invalid MIDI SMPTE frame rate: %S%s"
                  frame-rate (if drop-frame-p " drop-frame" "")))
    (append (midi-meta-event--vlq 5)
            (midi-meta-event--fixed
             (list (logior (ash code 5) hours)
                   (smpte-offset-minutes event)
                   (smpte-offset-seconds event)
                   (smpte-offset-frames event)
                   (smpte-offset-sub-frames event))
             5 "SMPTE offset"))))

(defun midi-time-signature-to-bytes (event)
  "Return the length and four time-signature bytes of EVENT."
  (unless (midi-time-signature-p event)
    (user-error "Not a MIDI time signature: %S" event))
  (append (midi-meta-event--vlq 4)
          (midi-meta-event--fixed
           (list (midi-time-signature-numerator event)
                 (midi-time-signature-denominator event)
                 (midi-time-signature-metronome-pulse event)
                 (midi-time-signature-32nd-notes-per-quarter-note event))
           4 "time signature")))

(defun key-signature-to-bytes (event)
  "Return the length and two key-signature bytes of EVENT."
  (unless (key-signature-p event)
    (user-error "Not a MIDI key signature: %S" event))
  (let ((accidentals (key-signature-accidentals event)))
    (unless (and (integerp accidentals) (<= -7 accidentals 7))
      (user-error "MIDI key signature out of range: %S" accidentals))
    (append (midi-meta-event--vlq 2)
            (list (if (< accidentals 0) (+ 256 accidentals) accidentals)
                  (midi-mode-byte (key-signature-mode event))))))

(defun sequencer-specific-to-bytes (event)
  "Return the length and bytes of sequencer-specific EVENT."
  (unless (sequencer-specific-p event)
    (user-error "Not a MIDI sequencer-specific event: %S" event))
  (let ((blob (midi-meta-event--bytes (sequencer-specific-blob event)
                                      "sequencer data")))
    (append (midi-meta-event--vlq (length blob)) blob)))

(defun midi-meta-event-to-bytes (event)
  "Return the wire bytes of meta EVENT, including FF and the type."
  (let* ((subtype (mme-subtype event))
         (type-id (or (mme-type-id subtype)
                      (user-error "Unknown MIDI meta-event type: %S"
                                  subtype))))
    (cons #xff
          (cons type-id
                (funcall (midi-meta-event--converter subtype "bytes")
                         (mme-subevent event))))))

(defun sequence-number-to-string (event)
  "Return a short description of sequence-number EVENT."
  (unless (sequence-number-p event)
    (user-error "Not a MIDI sequence number: %S" event))
  (format "MSB=%d LSB=%d"
          (sequence-number-msb event)
          (sequence-number-lsb event)))

(defun text-event-to-string (event)
  "Return the text of EVENT."
  (text-event-text (midi-meta-event--check-text event #'text-event-p)))

(defun copyright-notice-to-string (event)
  "Return the text of copyright EVENT."
  (copyright-notice-text
   (midi-meta-event--check-text event #'copyright-notice-p)))

(defun sequence-or-track-name-to-string (event)
  "Return the text of track-name EVENT."
  (sequence-or-track-name-text
   (midi-meta-event--check-text event #'sequence-or-track-name-p)))

(defun instrument-name-to-string (event)
  "Return the text of instrument-name EVENT."
  (instrument-name-text
   (midi-meta-event--check-text event #'instrument-name-p)))

(defun lyrics-to-string (event)
  "Return the text of lyric EVENT."
  (lyrics-text (midi-meta-event--check-text event #'lyrics-p)))

(defun midi-marker-to-string (event)
  "Return the text of marker EVENT."
  (midi-marker-text (midi-meta-event--check-text event #'midi-marker-p)))

(defun cue-point-to-string (event)
  "Return the text of cue-point EVENT."
  (cue-point-text (midi-meta-event--check-text event #'cue-point-p)))

(defun other-text-event-to-string (event)
  "Return the text of other-text EVENT."
  (other-text-event-text
   (midi-meta-event--check-text event #'other-text-event-p)))

(defun midi-channel-prefix-to-string (event)
  "Return a short description of channel-prefix EVENT."
  (unless (midi-channel-prefix-p event)
    (user-error "Not a MIDI channel prefix: %S" event))
  (format "%d" (midi-channel-prefix-channel event)))

(defun end-of-track-to-string (event)
  "Return an empty description of end-of-track EVENT."
  (unless (end-of-track-p event)
    (user-error "Not a MIDI end-of-track: %S" event))
  "")

(defun set-tempo-to-string (event)
  "Return the stored microseconds of tempo EVENT."
  (unless (set-tempo-p event)
    (user-error "Not a MIDI set-tempo: %S" event))
  (format "%d" (set-tempo-ms-per-quarter-note event)))

(defun smpte-offset-to-string (event)
  "Return a short description of SMPTE EVENT."
  (unless (smpte-offset-p event)
    (user-error "Not a MIDI SMPTE offset: %S" event))
  (format "%02d:%02d:%02d frames=%d subframes=%d"
          (smpte-offset-hours event)
          (smpte-offset-minutes event)
          (smpte-offset-seconds event)
          (smpte-offset-frames event)
          (smpte-offset-sub-frames event)))

(defun midi-time-signature-to-string (event)
  "Return a short description of time-signature EVENT.
The denominator is the raw MIDI exponent byte."
  (unless (midi-time-signature-p event)
    (user-error "Not a MIDI time signature: %S" event))
  (format "%d/%d MM=:%d 32nds/quarters=%d"
          (midi-time-signature-numerator event)
          (midi-time-signature-denominator event)
          (midi-time-signature-metronome-pulse event)
          (midi-time-signature-32nd-notes-per-quarter-note event)))

(defun key-signature-to-string (event)
  "Return a short description of key-signature EVENT."
  (unless (key-signature-p event)
    (user-error "Not a MIDI key signature: %S" event))
  (format "%s %S"
          (midi-key-to-chrome (key-signature-accidentals event)
                              (key-signature-mode event))
          (key-signature-mode event)))

(defun sequencer-specific-to-string (event)
  "Return a short description of sequencer-specific EVENT."
  (unless (sequencer-specific-p event)
    (user-error "Not a MIDI sequencer-specific event: %S" event))
  (format "%S" (sequencer-specific-blob event)))

(defun midi-meta-event-to-string (event)
  "Return a short description of meta EVENT."
  (let ((subtype (mme-subtype event)))
    (format "%S %s"
            subtype
            (funcall (midi-meta-event--converter subtype "string")
                     (mme-subevent event)))))

(provide 'midi-meta-event)

;;; midi-meta-event.el ends here
