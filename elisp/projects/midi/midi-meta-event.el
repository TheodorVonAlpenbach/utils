;;; midi-meta-event.el --- MIDI meta events -*- lexical-binding: t; -*-

;;; Commentary:

;; Structures and conversions for standard MIDI file meta events.

;;; Code:

(require 'cl-lib)
(require 'midi-constants)
(require 'midi-pitch)
(require 'midi-utils)

(declare-function me-subsubtype "midi-event")
(declare-function struct-to-bytes-function "midi-event")
(declare-function struct-to-string-function "midi-event")

(cl-defstruct (midi-meta-event (:type list) :named (:conc-name mme-))
  (subevent))

(cl-defun mme-subtype (mme) (struct-type (mme-subevent mme)))

(cl-defun mme-subevents (mme-list subevent-types)
  (copy-if (bind #'member subevent-types) mme-list :key #'me-subsubtype))


;;; subevent types
(cl-defstruct (sequence-number (:type list) :named)
  (msb)
  (lsb))

(cl-defstruct (text-event (:type list) :named)
  (text))

(cl-defstruct (copyright-notice (:type list) :named)
  (text))

(cl-defstruct (sequence-or-track-name (:type list) :named)
  (text))

(cl-defstruct (instrument-name (:type list) :named)
  (text))

(cl-defstruct (lyrics (:type list) :named)
  (text))

(cl-defstruct (midi-marker (:type list) :named) ;;NB! prefixed with midi-, else it would tamper crucial Emacs functions
  (text))

(cl-defstruct (cue-point (:type list) :named)
  (text))

(cl-defstruct (other-text-event (:type list) :named)
  (text))

(cl-defstruct (midi-channel-prefix (:type list) :named)
  (channel))

(cl-defstruct (end-of-track (:type list) :named)
  )

(cl-defstruct (set-tempo (:type list) :named)
  (ms-per-quarter-note))

(cl-defun set-tempo-to-bpm (st)
  (and st (/ 60 
	     (/ (set-tempo-ms-per-quarter-note st)
		1000000.0))))

(cl-defun setf-tempo-bpm (st bpm)
  "Sets the set-tempo value from a BPM value The method converts
input argument BPM (beats per minute), converts it to
ms/quarter-note and assigns this value to ST"
  (setf (set-tempo-ms-per-quarter-note st)
	(round (/ (* 60 1000000) bpm))))

(cl-defstruct (smpte-offset (:type list) :named)
  (hours)
  (minutes)
  (seconds)
  (frames)
  (sub-frames)
  (frame-rate 24)
  (drop-frame-p nil))

(cl-defstruct (midi-time-signature (:type list) :named)
  (numerator)
  (denominator)
  (metronome-pulse)
  (32nd-notes-per-quarter-note))

(cl-defstruct (key-signature (:type list) :named)
  (accidentals)
  (mode))

(cl-defstruct (sequencer-specific (:type list) :named)
  (blob))


;;; Reader functions
(cl-defun create-sequence-number (bytes)
  (make-sequence-number :msb (car bytes) :lsb (cadr bytes)))

(cl-defun create-text-event (bytes)
  (make-text-event :text (midi-bytes-to-string bytes)))

(cl-defun create-copyright-notice (bytes)
  (make-copyright-notice :text (midi-bytes-to-string bytes)))

(cl-defun create-sequence-or-track-name (bytes)
  (make-sequence-or-track-name :text (midi-bytes-to-string bytes)))

(cl-defun create-instrument-name (bytes)
  (make-instrument-name :text (midi-bytes-to-string bytes)))

(cl-defun create-lyrics (bytes)
  (make-lyrics :text (midi-bytes-to-string bytes)))

(cl-defun create-midi-marker (bytes)
  (make-midi-marker :text (midi-bytes-to-string bytes)))

(cl-defun create-cue-point (bytes)
  (make-cue-point :text (midi-bytes-to-string bytes)))

(cl-defun create-other-text-event (bytes)
  (make-other-text-event :text (midi-bytes-to-string bytes)))

(cl-defun create-midi-channel-prefix (bytes)
  (make-midi-channel-prefix :channel (car bytes)))

(cl-defun create-end-of-track (_bytes)
  (make-end-of-track))

(cl-defun create-set-tempo (bytes)
  (make-set-tempo :ms-per-quarter-note (bytes-to-int bytes)))

(cl-defun midi-meta-event--decode-smpte-frame-rate (hour-byte)
  (cl-case (logand (ash hour-byte -5) #x3)
    (0 '(24 nil))
    (1 '(25 nil))
    (2 '(30 t))
    (3 '(30 nil))))

(cl-defun midi-meta-event--encode-smpte-frame-rate (frame-rate drop-frame-p)
  (cond ((and (= frame-rate 24) (not drop-frame-p)) 0)
        ((and (= frame-rate 25) (not drop-frame-p)) 1)
        ((and (= frame-rate 30) drop-frame-p) 2)
        ((and (= frame-rate 30) (not drop-frame-p)) 3)
        (t (error "Invalid SMPTE frame rate: %S%s"
                  frame-rate
                  (if drop-frame-p " drop-frame" "")))))

(cl-defun create-smpte-offset (bytes)
  (let ((hour-byte (car bytes)))
    (cl-destructuring-bind (frame-rate drop-frame-p)
        (midi-meta-event--decode-smpte-frame-rate hour-byte)
      (make-smpte-offset
       :hours (logand hour-byte #x1f)
       :minutes (nth 1 bytes)
       :seconds (nth 2 bytes)
       :frames (nth 3 bytes)
       :sub-frames (nth 4 bytes)
       :frame-rate frame-rate
       :drop-frame-p drop-frame-p))))

(cl-defun create-midi-time-signature (bytes)
  (make-midi-time-signature
   :numerator (nth 0 bytes)
   :denominator (nth 1 bytes)
   :metronome-pulse (nth 2 bytes)
   :32nd-notes-per-quarter-note (nth 3 bytes)))
;;(create-midi-time-signature nil)

(cl-defun create-key-signature (bytes)
  (make-key-signature
     :accidentals (signed-byte-to-int (car bytes))
     :mode (midi-mode (cadr bytes))))

(cl-defun create-sequencer-specific (bytes)
  (make-sequencer-specific :blob bytes))

(cl-defun create-mme-subevent-function (subevent)
  (intern-soft (format "create-%s" (symbol-name subevent))))

(cl-defun read-midi-meta-event (type-id bytes)
  (let ((type (mme-type type-id))
        (expected-length (mme-payload-length type-id))
        (actual-length (length bytes)))
    (when (and (numberp expected-length)
               (/= actual-length expected-length))
      (error "Invalid %S payload length: expected %d, got %d"
             type expected-length actual-length))
    (make-midi-meta-event
     :subevent
     (funcall (create-mme-subevent-function type)
              bytes))))
;;(read-midi-meta-event 1 2)


;;; Converters to byte lists
(cl-defun sequence-number-to-bytes (e) 
  (list 2 (sequence-number-msb e) (sequence-number-lsb e)))

(cl-defun text-event-to-bytes (e)
  (list (length (text-event-text e))
	(string-to-list (text-event-text e))))

(cl-defun copyright-notice-to-bytes (e)
  (list (length (copyright-notice-text e))
	(string-to-list (copyright-notice-text e))))

(cl-defun sequence-or-track-name-to-bytes (e)
  (list (length (sequence-or-track-name-text e))
	(string-to-list (sequence-or-track-name-text e))))

(cl-defun instrument-name-to-bytes (e)
  (list (length (instrument-name-text e))
	(string-to-list (instrument-name-text e))))

(cl-defun lyrics-to-bytes (e)
  (list (length (lyrics-text e))
	(string-to-list (lyrics-text e))))

(cl-defun midi-marker-to-bytes (e)
  (list (length (midi-marker-text e))
	(string-to-list (midi-marker-text e))))

(cl-defun cue-point-to-bytes (e)
  (list (length (cue-point-text e))
	(string-to-list (cue-point-text e))))

(cl-defun other-text-event-to-bytes (e)
  (list (length (other-text-event-text e))
	(string-to-list (other-text-event-text e))))

(cl-defun midi-channel-prefix-to-bytes (e)
  (list 1 (midi-channel-prefix-channel e)))

(cl-defun end-of-track-to-bytes (_e)
  (list 0))

(cl-defun set-tempo-to-bytes (e)
  (list 3 (int-to-bytes (set-tempo-ms-per-quarter-note e) 3)))

(cl-defun smpte-offset-to-bytes (e)
  (list 5
        (logior
         (smpte-offset-hours e)
         (ash
          (midi-meta-event--encode-smpte-frame-rate
           (smpte-offset-frame-rate e)
           (smpte-offset-drop-frame-p e))
          5))
	(smpte-offset-minutes e)
	(smpte-offset-seconds e)
	(smpte-offset-frames e)
	(smpte-offset-sub-frames e)))

(cl-defun midi-time-signature-to-bytes (e)
  (list 4 
	(midi-time-signature-numerator e)
	(midi-time-signature-denominator e)
	(midi-time-signature-metronome-pulse e)
	(midi-time-signature-32nd-notes-per-quarter-note e)))

(cl-defun key-signature-to-bytes (e)
  (list 2 
	(int-to-signed-byte (key-signature-accidentals e))
	(midi-mode-byte (key-signature-mode e))))

(cl-defun sequencer-specific-to-bytes (e)
  (list (length (sequencer-specific-blob e))
	(sequencer-specific-blob e)))

(cl-defun midi-meta-event-to-bytes (mme)
    (append (list #xff (mme-type-id (mme-subtype mme)))
	    (funcall (struct-to-bytes-function (mme-subtype mme)) (mme-subevent mme))))

;;; print
(cl-defun sequence-number-to-string (sn)
  (format "MSB=%d LSB=%d" (sequence-number-msb sn) (sequence-number-lsb sn)))

(cl-defun text-event-to-string (e)
  (text-event-text e))

(cl-defun copyright-notice-to-string (e)
  (copyright-notice-text e))

(cl-defun sequence-or-track-name-to-string (e)
  (sequence-or-track-name-text e))

(cl-defun instrument-name-to-string (e)
  (instrument-name-text e))

(cl-defun lyrics-to-string (e)
  (lyrics-text e))

(cl-defun midi-marker-to-string (e)
  (midi-marker-text e))

(cl-defun cue-point-to-string (e)
  (cue-point-text e))

(cl-defun other-text-event-to-string (e)
  (other-text-event-text e))

(cl-defun midi-channel-prefix-to-string (mc)
  (format "%d" (midi-channel-prefix-channel mc)))

(cl-defun end-of-track-to-string (_eot) "")

(cl-defun set-tempo-to-string (st)
  (format "%d" (set-tempo-ms-per-quarter-note st)))

(cl-defun smpte-offset-to-string (offset)
  (format "%02d:%02d:%02d frames=%d subframes=%d fps=%d%s"
    (smpte-offset-hours offset)
    (smpte-offset-minutes offset)
    (smpte-offset-seconds offset)
    (smpte-offset-frames offset)
    (smpte-offset-sub-frames offset)
    (smpte-offset-frame-rate offset)
    (if (smpte-offset-drop-frame-p offset) " drop-frame" "")))

(cl-defun midi-time-signature-to-string (ts)
  (format "%d/%d MM=:%d 32nds/quarters=%d"
    (midi-time-signature-numerator ts)
    (midi-time-signature-denominator ts)
    (midi-time-signature-metronome-pulse ts)
    (midi-time-signature-32nd-notes-per-quarter-note ts)))

(cl-defun key-signature-to-string (ks)
  (format "%s %S"
    (midi-key-to-chrome (key-signature-accidentals ks) (key-signature-mode ks))
    (key-signature-mode ks)))
;;(key-signature-to-string (make-key-signature :accidentals -4 :mode 'minor))

(cl-defun sequencer-specific-to-string (ss)
  (format "%S" (sequencer-specific-blob ss)))

(cl-defun midi-meta-event-to-string (mme)
  (format "%S %s" 
    (struct-type (mme-subevent mme))
    (funcall (struct-to-string-function (struct-name (mme-subevent mme)))
	     (mme-subevent mme))))

(provide 'midi-meta-event)

;;; midi-meta-event.el ends here
