;;; test-midi-event.el --- Tests for MIDI track events -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'ert)
(require 'midi-event)

(defun midi-event-test-read (bytes count)
  "Read COUNT events from BYTES in a hexl buffer."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert (apply #'unibyte-string bytes))
    (hexl-mode)
    (hexl-beginning-of-buffer 1)
    (cl-loop repeat count collect (read-midi-event))))

(defun midi-event-test-sample-bytes ()
  "Return the opening meta events of the sample file's first track."
  (let ((name "control track")
        (creator "creator: ")
        (tool (concat "GNU LilyPond 2.14.1" (make-string 11 ?\s))))
    (append (list 0 #xff #x03 (length name)) (string-to-list name)
            (list 0 #xff #x01 (length creator)) (string-to-list creator)
            (list 0 #xff #x01 (length tool)) (string-to-list tool)
            '(0 #xff #x58 4 4 2 18 8)
            '(0 #xff #x51 3 #x0f #x42 #x40)
            '(0 #xff #x2f 0))))

(ert-deftest midi-event-sample-meta-round-trip ()
  "The sample track header reads back to the same bytes."
  (let* ((bytes (midi-event-test-sample-bytes))
         (events (midi-event-test-read bytes 6))
         (tempo (nth 4 events)))
    (should (equal (apply #'append (mapcar #'midi-event-to-bytes events))
                   bytes))
    (should (equal (sequence-or-track-name-text
                    (me-subsubevent (car events)))
                   "control track"))
    (should (eq (me-subsubtype tempo) 'set-tempo))
    (should (= (set-tempo-to-bpm (me-subsubevent tempo)) 60))
    (should (equal (midi-event-to-string tempo) "     0 set-tempo 1000000\n"))
    (should (equal (midi-meta-events events) events))
    (should-not (midi-channel-events events))
    (should (equal (midi-event-to-bytes
                    (make-midi-event
                     :delta-time 128
                     :subevent (make-midi-meta-event
                                :subevent (make-end-of-track))))
                   '(#x81 0 #xff #x2f 0)))))

(ert-deftest midi-event-running-status ()
  "A bare data byte reuses the channel status until a meta event."
  (let ((events (midi-event-test-read '(0 #x90 60 90 10 60 0) 2)))
    (should (equal (me-subsubevent (nth 1 events))
                   (make-note-on :pitch "C4" :velocity 0)))
    (should (eql (me-delta-time (nth 1 events)) 10))
    (should (equal (midi-event-to-bytes (nth 1 events)) '(10 #x90 60 0))))
  (let ((events (midi-event-test-read '(0 #xc0 0 0 7) 2)))
    (should (eq (program-change-instrument (me-subsubevent (nth 1 events)))
                'clavi)))
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert (unibyte-string 0 #x90 60 90 0 #xff #x2f 0 0 60 0))
    (hexl-mode)
    (hexl-beginning-of-buffer 1)
    (read-midi-event)
    (read-midi-event)
    (should-error (read-midi-event) :type 'user-error)))

(ert-deftest midi-event-channel-filter ()
  "Channel filtering keeps program changes and honors the channel number."
  (let ((piano (make-midi-event
                :delta-time 0
                :subevent (make-midi-channel-event
                           :channel 0
                           :subevent (make-program-change
                                      :instrument 'acoustic-grand-piano))))
        (note (make-midi-event
               :delta-time 0
               :subevent (make-midi-channel-event
                          :channel 1
                          :subevent (make-note-on :pitch "A4" :velocity 90)))))
    (should (equal (midi-channel-events (list piano note)) (list piano note)))
    (should (eq (car (midi-channel-events (list piano note) 1)) note))
    (should-not (midi-channel-events (list piano) 1))
    (should (eq (me-subsubtype note) 'note-on))
    (should (equal (note-on-pitch (me-subsubevent note)) "A4"))))

(ert-deftest midi-event-rejects-invalid-input ()
  "Missing running status, sysex, and bad delta times are user errors."
  (should-error (midi-event-test-read '(0 60 0) 1) :type 'user-error)
  (should-error (midi-event-test-read '(0 #xf0 0) 1) :type 'user-error)
  (should-error (midi-event-test-read '(0 #xf8) 1) :type 'user-error)
  (should-error (midi-event-to-bytes nil) :type 'user-error)
  (should-error (midi-event-to-bytes
                 (make-midi-event :delta-time -1 :subevent (make-end-of-track)))
                :type 'user-error)
  (should-error (midi-event-to-bytes
                 (make-midi-event :delta-time #x10000000
                                  :subevent (make-end-of-track)))
                :type 'user-error)
  (should-error (me-subsubtype
                 (make-midi-event
                  :delta-time 0
                  :subevent (list 'midi-system-exclusive-event nil)))
                :type 'user-error))

(provide 'test-midi-event)

;;; test-midi-event.el ends here
