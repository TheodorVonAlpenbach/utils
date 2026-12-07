;;; test-midi-meta-event.el --- Tests for MIDI meta events -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'ert)
(require 'midi-meta-event)

(ert-deftest midi-meta-event-text-and-marker ()
  "Text events are flat wire bytes, and a marker uses the table name."
  (let ((name (read-midi-meta-event
               #x03 (string-to-list "control track"))))
    (should (equal (sequence-or-track-name-text (mme-subevent name))
                   "control track"))
    (should (equal (midi-meta-event-to-bytes name)
                   (append '(#xff #x03 13) (string-to-list "control track"))))
    (should (equal (midi-meta-event-to-string name)
                   "sequence-or-track-name control track")))
  (let ((marker (read-midi-meta-event #x06 '(65 66))))
    (should (eq (mme-subtype marker) 'midi-marker))
    (should (equal (midi-marker-text (mme-subevent marker)) "AB"))
    (should (equal (midi-meta-event-to-bytes marker) '(#xff #x06 2 65 66))))
  (should (eq (mme-subtype (read-midi-meta-event #x07 '(67))) 'cue-point))
  (should (eq (mme-subtype (read-midi-meta-event #x09 '(68)))
              'other-text-event))
  (let ((high (create-text-event '(255)))
        (long (make-text-event :text (make-string 128 ?a nil))))
    (should (equal (text-event-to-bytes high) '(1 255)))
    (let ((bytes (text-event-to-bytes long)))
      (should (equal (cl-subseq bytes 0 2) '(#x81 0)))
      (should (= (length bytes) 130)))))

(ert-deftest midi-meta-event-tempo ()
  "The sample tempo is 1000000 microseconds, which is 60 beats per minute."
  (let ((tempo (read-midi-meta-event #x51 '(#x0f #x42 #x40))))
    (should (eql (set-tempo-ms-per-quarter-note (mme-subevent tempo))
                 1000000))
    (should (= (set-tempo-to-bpm (mme-subevent tempo)) 60))
    (should (equal (midi-meta-event-to-bytes tempo)
                   '(#xff #x51 3 #x0f #x42 #x40)))
    (should (equal (midi-meta-event-to-string tempo) "set-tempo 1000000")))
  (let ((tempo (make-set-tempo :ms-per-quarter-note 1)))
    (should (eql (setf-tempo-bpm tempo 120) 500000))
    (should (eql (set-tempo-ms-per-quarter-note tempo) 500000))
    (should (eql (setf-tempo-bpm tempo 90) 666666)))
  (should-not (set-tempo-to-bpm nil)))

(ert-deftest midi-meta-event-signatures ()
  "Time and key signatures keep their MIDI byte meanings."
  (let ((time (read-midi-meta-event #x58 '(4 2 18 8))))
    (should (equal (midi-meta-event-to-bytes time) '(#xff #x58 4 4 2 18 8)))
    (should (equal (midi-meta-event-to-string time)
                   "midi-time-signature 4/2 MM=:18 32nds/quarters=8")))
  (let ((minor (read-midi-meta-event #x59 '(252 1)))
        (major (read-midi-meta-event #x59 '(255 0))))
    (should (equal (key-signature-accidentals (mme-subevent minor)) -4))
    (should (eq (key-signature-mode (mme-subevent minor)) 'minor))
    (should (equal (midi-meta-event-to-string minor) "key-signature F minor"))
    (should (equal (midi-meta-event-to-string major) "key-signature F major"))
    (should (equal (midi-meta-event-to-bytes minor) '(#xff #x59 2 252 1)))))

(ert-deftest midi-meta-event-other-payloads ()
  "Sequence numbers, SMPTE, prefixes, sequencer data, and track ends."
  (let ((first (make-sequence-number :msb 1 :lsb 2))
        (second (make-sequence-number :msb 3 :lsb 4)))
    (should (equal (sequence-number-to-bytes first) '(2 1 2)))
    (should (equal (sequence-number-to-bytes second) '(2 3 4)))
    (should (equal (midi-meta-event-to-bytes
                    (make-midi-meta-event :subevent first))
                   '(#xff #x00 2 1 2))))
  (let ((offset (read-midi-meta-event #x54 '(1 2 3 4 5))))
    (should (equal (midi-meta-event-to-bytes offset)
                   '(#xff #x54 5 1 2 3 4 5)))
    (should (equal (midi-meta-event-to-string offset)
                   "smpte-offset 01:02:03 frames=4 subframes=5")))
  (let ((prefix (read-midi-meta-event #x20 '(15))))
    (should (equal (midi-meta-event-to-bytes prefix) '(#xff #x20 1 15))))
  (let ((blob (read-midi-meta-event #x7f '(9 8))))
    (should (equal (sequencer-specific-blob (mme-subevent blob)) '(9 8)))
    (should (equal (midi-meta-event-to-bytes blob) '(#xff #x7f 2 9 8))))
  (let ((end (read-midi-meta-event #x2f nil)))
    (should (equal (midi-meta-event-to-bytes end) '(#xff #x2f 0)))
    (should (equal (midi-meta-event-to-string end) "end-of-track "))))

(ert-deftest midi-meta-event-smpte-frame-rates ()
  "The hour byte 0rrhhhhh decodes to hours, frame rate, and drop frame."
  (dolist (case '((#x01 24 nil) (#x21 25 nil) (#x41 30 t) (#x61 30 nil)))
    (let* ((bytes (list (car case) 2 3 4 5))
           (offset (create-smpte-offset bytes)))
      (should (eql (smpte-offset-hours offset) 1))
      (should (eql (smpte-offset-frame-rate offset) (nth 1 case)))
      (should (eq (smpte-offset-drop-frame-p offset) (nth 2 case)))
      (should (equal (smpte-offset-to-string offset)
                     "01:02:03 frames=4 subframes=5"))
      (should (equal (smpte-offset-to-bytes offset) (cons 5 bytes)))))
  (should-error (create-smpte-offset '(#x81 2 3 4 5)) :type 'user-error)
  (should-error (smpte-offset-to-bytes
                 (make-smpte-offset :hours 1 :minutes 2 :seconds 3
                                    :frames 4 :sub-frames 5
                                    :frame-rate 25 :drop-frame-p t))
                :type 'user-error)
  (should-error (smpte-offset-to-bytes
                 (make-smpte-offset :hours 32 :minutes 2 :seconds 3
                                    :frames 4 :sub-frames 5))
                :type 'user-error))

(ert-deftest midi-meta-event-filter ()
  "Filtering accepts meta events and the midi-event wrappers file code uses."
  (let* ((tempo (make-midi-meta-event
                 :subevent (make-set-tempo :ms-per-quarter-note 1000000)))
         (end (make-midi-meta-event :subevent (make-end-of-track)))
         (wrapped (list 'midi-event 0 tempo))
         (channel (list 'midi-event 0 '(midi-channel-event 0 (note-on "C4" 1)))))
    (should (eq (car (mme-subevents (list tempo end) '(set-tempo))) tempo))
    (should (eq (car (mme-subevents (list wrapped end) '(set-tempo)))
                wrapped))
    (should-not (mme-subevents (list channel) '(set-tempo)))))

(ert-deftest midi-meta-event-rejects-invalid-input ()
  "Unknown types, bad lengths, and impossible musical values are user errors."
  (should-error (read-midi-meta-event #x08 '(0)) :type 'user-error)
  (should-error (read-midi-meta-event #x00 '(1)) :type 'user-error)
  (should-error (read-midi-meta-event #x2f '(0)) :type 'user-error)
  (should-error (read-midi-meta-event #x51 '(1 2)) :type 'user-error)
  (should-error (read-midi-meta-event #x59 '(8 0)) :type 'user-error)
  (should-error (read-midi-meta-event #x59 '(0 2)) :type 'user-error)
  (should-error (read-midi-meta-event #x20 '(16)) :type 'user-error)
  (should-error (text-event-to-bytes (make-text-event :text (string #x100)))
                :type 'user-error)
  (should-error (setf-tempo-bpm (make-set-tempo :ms-per-quarter-note 1) 0)
                :type 'user-error)
  (should-error (set-tempo-to-bpm (make-set-tempo :ms-per-quarter-note 0))
                :type 'user-error)
  (should-error (midi-meta-event-to-bytes nil) :type 'user-error)
  (should-error (mme-subevents '(not-an-event) '(set-tempo))
                :type 'user-error))

(provide 'test-midi-meta-event)

;;; test-midi-meta-event.el ends here
