;;; midi-track.el --- MIDI tracks -*- lexical-binding: t; -*-

;;; Commentary:

;; A Standard MIDI track chunk is the tag "MTrk", a 4-byte big-endian
;; length, and that many bytes of track events.  Reading clears the
;; running status so a previous track cannot supply it.  An event that
;; continues past the declared length is rejected.

;;; Code:

(require 'cl-lib)
(require 'mb-utils-io)
(require 'midi-event)
(require 'midi-utils)

(defconst midi-track--tag "MTrk"
  "Chunk tag of a Standard MIDI File track.")

(cl-defstruct (midi-track (:type list) :named (:conc-name mt-))
  "A track chunk with HEADER-TAG and EVENTS."
  (header-tag)
  (events))

(defun midi-track--check (track)
  "Signal a user error unless TRACK is an MTrk chunk."
  (unless (midi-track-p track)
    (user-error "Not a MIDI track: %S" track))
  (unless (equal (mt-header-tag track) midi-track--tag)
    (user-error "MIDI track tag must be %s: %S"
                midi-track--tag (mt-header-tag track)))
  (unless (proper-list-p (mt-events track))
    (user-error "MIDI track events must be a list: %S" (mt-events track)))
  track)

(defun midi-track--u32 (bytes)
  "Return the big-endian integer in the four BYTES."
  (cl-loop for byte in bytes
           for value = byte then (+ (* value 256) byte)
           finally return value))

(defun midi-track--u32-bytes (integer)
  "Return INTEGER as four big-endian bytes."
  (unless (and (integerp integer) (<= 0 integer (1- (expt 256 4))))
    (user-error "MIDI track length out of range: %S" integer))
  (cl-loop for shift from 24 downto 0 by 8
           collect (logand (ash integer (- shift)) #xff)))

(defun read-midi-track ()
  "Read one MTrk chunk from the current hexl stream.
The running status is cleared first.  Reading stops at the declared
length, and an event that passes that length is a user error."
  (midi-event-reset-running-status)
  (let ((tag (apply #'unibyte-string (read-bytes 4))))
    (unless (equal tag midi-track--tag)
      (user-error "MIDI track tag must be %s: %S" midi-track--tag tag))
    (let* ((size (midi-track--u32 (read-bytes 4)))
           (end (+ (read-position) size))
           (events
            (cl-loop while (< (read-position) end)
                     for event = (read-midi-event)
                     do (when (> (read-position) end)
                          (user-error
                           "MIDI track event runs past the declared length"))
                     collect event)))
      (make-midi-track :header-tag tag :events events))))

(defun midi-track-to-bytes (track)
  "Return the chunk header and event bytes of TRACK."
  (midi-track--check track)
  (let ((bytes (cl-loop for event in (mt-events track)
                        append (midi-event-to-bytes event))))
    (append (string-to-list midi-track--tag)
            (midi-track--u32-bytes (length bytes))
            bytes)))

(defun midi-track-to-string (track track-number)
  "Return TRACK as text, numbered by TRACK-NUMBER."
  (midi-track--check track)
  (unless (integerp track-number)
    (user-error "MIDI track number must be an integer: %S" track-number))
  (apply #'concat
         (format "Track %d\n" track-number)
         (cl-loop for event in (mt-events track)
                  collect (midi-event-to-string event))))

(defun midi-track-with-absolute-times (track &optional factor)
  "Replace each delta time in TRACK with its absolute time.
Absolute time is FACTOR times the sum of the delta times from the
start of the track through that event.  FACTOR defaults to 1.
TRACK is modified and returned."
  (midi-track--check track)
  (let ((scale (if factor factor 1))
        (absolute 0))
    (unless (numberp scale)
      (user-error "MIDI time factor must be a number: %S" factor))
    (cl-loop for event in (mt-events track)
             do (unless (midi-event-p event)
                  (user-error "Not a MIDI event: %S" event))
             do (let ((delta (me-delta-time event)))
                  (unless (numberp delta)
                    (user-error "MIDI delta time out of range: %S" delta))
                  (setq absolute (+ absolute delta))
                  (setf (me-delta-time event) (* scale absolute)))))
  track)

(defun mt-find-first-event (track subsubtype)
  "Return the first event in TRACK whose payload type is SUBSUBTYPE."
  (midi-track--check track)
  (cl-find subsubtype (mt-events track) :key #'me-subsubtype))


(provide 'midi-track)

;;; midi-track.el ends here
