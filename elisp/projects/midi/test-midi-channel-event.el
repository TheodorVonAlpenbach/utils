;;; test-midi-channel-event.el --- Tests for MIDI channel voice events -*- lexical-binding: t; -*-

(require 'ert)
(require 'midi-channel-event)

(defun midi-channel-event-test-read (status data)
  "Read one channel event from STATUS and DATA bytes."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert (apply #'unibyte-string data))
    (hexl-mode)
    (hexl-beginning-of-buffer 1)
    (read-midi-channel-event status)))

(ert-deftest midi-channel-event-notes ()
  "Note-on and note-off keep pitch names, including a sample C4."
  (let ((note-on (make-midi-channel-event
                  :channel 0
                  :subevent (make-note-on :pitch "C4" :velocity 90))))
    (should (equal (midi-channel-event-to-bytes note-on) '(144 60 90)))
    (should (equal (midi-channel-event-test-read #x90 '(60 90)) note-on))
    (should (equal (midi-channel-event-to-string note-on) "note-on C4 90")))
  (let* ((on (make-midi-channel-event
              :channel 2
              :subevent (make-note-on :pitch "E7" :velocity 100)))
         (off (make-midi-channel-event
               :channel 2
               :subevent (make-note-off :pitch "E7" :velocity 0)))
         (released (make-midi-channel-event
                    :channel 0
                    :subevent (make-note-on :pitch "C4" :velocity 0))))
    (should (equal (midi-channel-event-to-bytes on) '(146 100 100)))
    (should (equal (midi-channel-event-to-bytes off) '(130 100 0)))
    (should (eq (mce-subtype released) 'note-on))
    (should (eq (car (filter-mce-subevents (list on off) '(note-on))) on))
    (should (equal (filter-mce-subevents (list on off) '(note-off))
                   (list off)))))

(ert-deftest midi-channel-event-controllers-and-programs ()
  "Controllers use their first id, and programs are 0-based on the wire."
  (let ((pan (make-midi-channel-event
              :channel 0
              :subevent (make-controller :type 'pan :value 64))))
    (should (equal (midi-channel-event-to-bytes pan) '(176 10 64)))
    (should (equal (midi-channel-event-test-read #xb0 '(10 64)) pan))
    (should (equal (midi-channel-event-to-string pan) "controller pan 64")))
  (let ((bank (make-midi-channel-event
               :channel 1
               :subevent (make-controller :type 'bank-select :value 0))))
    (should (equal (midi-channel-event-to-bytes bank) '(177 0 0))))
  (let ((piano (make-midi-channel-event
                :channel 0
                :subevent (make-program-change
                           :instrument 'acoustic-grand-piano)))
        (bass (make-midi-channel-event
               :channel 15
               :subevent (make-program-change :instrument 'fretless-bass)))
        (shot (make-midi-channel-event
               :channel 15
               :subevent (make-program-change :instrument 'gunshot))))
    (should (equal (midi-channel-event-to-bytes piano) '(192 0)))
    (should (equal (midi-channel-event-to-bytes bass) '(207 35)))
    (should (equal (midi-channel-event-to-bytes shot) '(207 127)))
    (should (equal (midi-channel-event-test-read #xc0 '(0)) piano))
    (should (equal (midi-channel-event-to-string piano)
                   "program-change acoustic-grand-piano"))))

(ert-deftest midi-channel-event-pressure-and-bend ()
  "Key pressure, channel pressure, and 14-bit bend use their real lengths."
  (let ((key (make-midi-channel-event
              :channel 2
              :subevent (make-note-aftertouch :pitch "E7" :pressure 40))))
    (should (equal (midi-channel-event-to-bytes key) '(162 100 40)))
    (should (equal (midi-channel-event-test-read #xa2 '(100 40)) key))
    (should (equal (midi-channel-event-to-string key)
                   "note-aftertouch E7 40")))
  (let ((channel (make-midi-channel-event
                  :channel 0
                  :subevent (make-channel-aftertouch :pressure 64))))
    (should (equal (midi-channel-event-to-bytes channel) '(208 64)))
    (should (equal (midi-channel-event-test-read #xd0 '(64)) channel)))
  (let ((center (make-midi-channel-event
                 :channel 0
                 :subevent (make-pitch-bend :value 8192)))
        (top (make-midi-channel-event
              :channel 0
              :subevent (make-pitch-bend :value 16383))))
    (should (equal (midi-channel-event-to-bytes center) '(224 0 64)))
    (should (equal (midi-channel-event-to-bytes top) '(224 127 127)))
    (should (equal (midi-channel-event-test-read #xe0 '(0 64)) center))
    (should (equal (midi-channel-event-to-string center) "pitch-bend 8192"))))

(ert-deftest midi-channel-event-reader-lengths ()
  "Program change consumes one data byte and leaves the next byte."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert (unibyte-string 0 #x90))
    (hexl-mode)
    (hexl-beginning-of-buffer 1)
    (should (equal (read-midi-channel-event #xc0)
                   (make-midi-channel-event
                    :channel 0
                    :subevent (make-program-change
                               :instrument 'acoustic-grand-piano))))
    (should (eql (read-byte) #x90))))

(ert-deftest midi-channel-event-rejects-invalid-input ()
  "Channels, data bytes, programs, and unknown names are user errors."
  (should-error (read-midi-channel-event #xf0) :type 'user-error)
  (should-error (read-midi-channel-event #x7f) :type 'user-error)
  (should-error (create-note-on 60 128) :type 'user-error)
  (should-error (create-note-on 128 1) :type 'user-error)
  (should-error (create-program-change 128) :type 'user-error)
  (should-error (create-program-change -1) :type 'user-error)
  (should-error (create-controller 200 0) :type 'user-error)
  (should-error (create-pitch-bend 128 0) :type 'user-error)
  (should-error (midi-channel-event-to-bytes nil) :type 'user-error)
  (should-error (midi-channel-event-to-bytes
                 (make-midi-channel-event
                  :channel 16
                  :subevent (make-note-on :pitch "C4" :velocity 1)))
                :type 'user-error)
  (should-error (program-change-to-bytes
                 (make-program-change :instrument 'not-an-instrument))
                :type 'user-error)
  (should-error (note-on-to-bytes
                 (make-note-on :pitch "C4" :velocity -1))
                :type 'user-error)
  (should-error (pitch-bend-to-bytes (make-pitch-bend :value 16384))
                :type 'user-error)
  (should-error (filter-mce-subevents '(not-an-event) '(note-on))
                :type 'user-error))

(provide 'test-midi-channel-event)

;;; test-midi-channel-event.el ends here
