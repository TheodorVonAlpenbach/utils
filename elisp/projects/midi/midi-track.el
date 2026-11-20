;;; midi-track.el --- Standard MIDI file tracks -*- lexical-binding: t; -*-

;;; Commentary:

;; Reading, writing, and querying standard MIDI file tracks.

;;; Code:

(require 'cl-lib)
(require 'midi-event)
(require 'midi-utils)

(cl-defstruct (midi-track (:type list) :named (:conc-name mt-))
  (header-tag)
  (events))

;;; read/write
(defun midi-track--read-events (track-bytes)
  "Read events from the bounded payload TRACK-BYTES.
Append a sentinel so consuming the final payload byte advances the
hexl cursor to the exact payload boundary."
  (let ((track-size (length track-bytes))
        (reader (make-midi-event-reader)))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert (midi-bytes-to-string (append track-bytes '(0))))
      (hexl-mode)
      (hexl-beginning-of-buffer 1)
      (cl-loop while (< (read-position) track-size)
               for event = (read-midi-event reader)
               do (when (> (read-position) track-size)
                    (error "MIDI event exceeds declared track size: %d"
                           track-size))
               collect event))))

(cl-defun read-midi-track ()
  "Read a MIDI track into the corresponding model structure.
The MIDI header always starts with the string \"MTrk\"."
  (cl-destructuring-bind (track-header-tag track-size)
      (midi-read-chunk-header "MTrk")
    (make-midi-track
     :header-tag track-header-tag
     :events (midi-track--read-events (read-bytes track-size)))))

(cl-defun midi-track-to-bytes (track)
  (let ((track-bytes (flatten (apply #'append (mapcar #'midi-event-to-bytes (mt-events track))))))
    (append (string-to-list (mt-header-tag track))
	    (int-to-bytes (length track-bytes) 4)
	    track-bytes)))

;;; print
(cl-defun midi-track-to-string (mt track-number)
  (apply #'concat
	 (format "Track %d\n" track-number)
	 (cl-loop for me in (mt-events mt)
	       collect (midi-event-to-string me))))

;;; queries
(cl-defun midi-track-with-absolute-times (mt &optional (factor 1))
  "Returns track MT with delta-times substituted with absolute times"
  (cl-loop for e in (mt-events mt)
	for delta-time = (me-delta-time e)
	for absolute-time = 0 then (+ absolute-time delta-time)
	do (setf (me-delta-time e) 
		 (* factor absolute-time)))
  mt)

(cl-defun mt-find-first-event (mt subsubtype)
  (cl-find subsubtype (mt-events mt) :key #'me-subsubtype))

(provide 'midi-track)

;;; midi-track.el ends here
