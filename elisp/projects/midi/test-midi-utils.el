;;; test-midi-utils.el --- Tests for MIDI utilities -*- lexical-binding: t; -*-

(require 'ert)
(require 'midi-utils)
(require 'midi-meta-event)
(require 'midi-track)
(require 'midi-file)

(ert-deftest midi-utils-variable-length-decoding ()
  "Test decoding MIDI variable-length quantities from a hexl stream."
  (dolist (case '(((0) 0 1)
                  ((127) 127 1)
                  ((#x81 0) 128 2)
                  ((#xff #xff #xff #x7f) #x0fffffff 4)))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert (midi-bytes-to-string (car case)))
      (hexl-mode)
      (hexl-beginning-of-buffer 1)
      (should
       (equal (midi-read-variable-length-integer)
              (cdr case))))))

(ert-deftest midi-utils-variable-length-encoding ()
  "Test encoding MIDI variable-length quantities."
  (should (equal (midi-int-to-variable-length-quantity 0) '(0)))
  (should (equal (midi-int-to-variable-length-quantity 127) '(127)))
  (should (equal (midi-int-to-variable-length-quantity 128) '(#x81 0)))
  (should
   (equal (midi-int-to-variable-length-quantity #x0fffffff)
          '(#xff #xff #xff #x7f))))

(ert-deftest midi-utils-byte-string-conversion ()
  (let ((string (midi-bytes-to-string '(0 127 128 255))))
    (should-not (multibyte-string-p string))
    (should (equal (string-to-list string) '(0 127 128 255)))))

(ert-deftest midi-utils-pitch-round-trip ()
  (dolist (case '((0 "C-1")
                  (60 "C4")
                  (127 "G9")))
    (should (string= (midi-pitch-string (car case))
                     (cadr case)))
    (should (= (midi-pitch-byte (cadr case))
               (car case)))))

(ert-deftest midi-utils-program-numbering ()
  (should (eq (midi-instrument-name 0) 'acoustic-grand-piano))
  (should (= (midi-instrument-id 'acoustic-grand-piano) 0))
  (should (eq (midi-instrument-name 127) 'gunshot))
  (should (= (midi-instrument-id 'gunshot) 127)))

(ert-deftest midi-utils-channel-event-byte-conversion ()
  (should
   (equal
    (midi-channel-event-to-bytes
     (make-midi-channel-event
      :channel 2
      :subevent (make-program-change :instrument 'violin)))
    '(#xc2 40)))
  (should
   (equal
    (midi-channel-event-to-bytes
     (make-midi-channel-event
      :channel 2
      :subevent (make-note-aftertouch :pitch "C4" :pressure 70)))
    '(#xa2 60 70)))
  (should
   (equal
    (midi-channel-event-to-bytes
     (make-midi-channel-event
      :channel 2
      :subevent (make-channel-aftertouch :pressure 70)))
    '(#xd2 70)))
  (should
   (equal
    (midi-channel-event-to-bytes
     (make-midi-channel-event
      :channel 2
      :subevent (make-pitch-bend :value 8192)))
    '(#xe2 0 64))))

(ert-deftest midi-utils-channel-event-data-lengths ()
  (dolist (case '((#xc2 (40 99) program-change 99)
                  (#xe2 (0 64 99) pitch-bend 99)))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert (midi-bytes-to-string (nth 1 case)))
      (hexl-mode)
      (hexl-beginning-of-buffer 1)
      (let ((event (read-midi-channel-event (car case))))
        (should (= (mce-channel event) 2))
        (should (eq (mce-subtype event) (nth 2 case)))
        (should (= (read-byte) (nth 3 case)))))))

(ert-deftest midi-utils-rejects-invalid-channel-event-bytes ()
  (should-error (read-midi-channel-event #x70))
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert (midi-bytes-to-string '(60 #x80)))
    (hexl-mode)
    (hexl-beginning-of-buffer 1)
    (should-error (read-midi-channel-event #x90))))

(ert-deftest midi-utils-rejects-invalid-channel-event-models ()
  (should-error
   (midi-channel-event-to-bytes
    (make-midi-channel-event
     :channel 16
     :subevent (make-note-on :pitch "C4" :velocity 64))))
  (should-error
   (midi-channel-event-to-bytes
    (make-midi-channel-event
     :channel 0
     :subevent (make-note-on :pitch "C4" :velocity 128))))
  (should-error
   (midi-channel-event-to-bytes
    (make-midi-channel-event
     :channel 0
     :subevent (make-pitch-bend :value 16384)))))

(ert-deftest midi-utils-system-exclusive-event-round-trip ()
  (dolist (bytes '((0 #xf0 3 1 2 #xf7)
                   (0 #xf7 2 #x80 #x81)))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert (midi-bytes-to-string bytes))
      (hexl-mode)
      (hexl-beginning-of-buffer 1)
      (let ((event (read-midi-event)))
        (should (midi-system-exclusive-event-p (me-subevent event)))
        (should (equal (midi-event-to-bytes event) bytes))))))

(ert-deftest midi-utils-system-exclusive-event-data-length ()
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert (midi-bytes-to-string '(0 #xf0 2 1 2 99)))
    (hexl-mode)
    (hexl-beginning-of-buffer 1)
    (let ((event (read-midi-event)))
      (should (equal (mse-data (me-subevent event)) '(1 2)))
      (should (= (read-byte) 99)))))

(ert-deftest midi-utils-time-division-round-trip ()
  (dolist (case
           (append
            '(((1 #xe0) ticks-per-beat 480 nil))
            (cl-loop for frame-rate in midi-smpte-frame-rates
                     collect
                     (list (list (- 256 frame-rate) 40)
                           'frames-per-second
                           frame-rate
                           40))))
    (let ((division (bytes-to-time-division (car case))))
      (should (eq (td-type division) (cadr case)))
      (should (= (td-value division) (nth 2 case)))
      (should (equal (td-ticks-per-frame division) (nth 3 case)))
      (should (equal (time-division-to-bytes division)
                     (car case))))))

(ert-deftest midi-utils-rejects-invalid-time-division ()
  (should-error (bytes-to-time-division '(#x80 40)))
  (should-error
   (time-division-to-bytes
    (make-time-division
     :type 'frames-per-second :value 24 :ticks-per-frame 0))))

(ert-deftest midi-utils-text-event-byte-round-trip ()
  (let* ((bytes '(0 127 128 255))
         (event (create-text-event bytes)))
    (should-not (multibyte-string-p (text-event-text event)))
    (should (equal (text-event-to-bytes event)
                   bytes))))

(ert-deftest midi-utils-meta-event-variable-length-encoding ()
  (let* ((text (make-string 128 ?A))
         (event
          (make-midi-event
           :delta-time 0
           :subevent
           (make-midi-meta-event
            :subevent (make-text-event :text text))))
         (bytes (midi-event-to-bytes event))
         (decoded (car (midi-track--read-events bytes))))
    (should (equal (cl-subseq bytes 0 5)
                   '(0 #xff #x1 #x81 0)))
    (should
     (string= (text-event-text (me-subsubevent decoded))
              text))))

(ert-deftest midi-utils-validates-meta-event-payload-length ()
  (should-error (read-midi-meta-event #x51 '(1 2)))
  (should-error (read-midi-meta-event #x10 nil))
  (should
   (text-event-p
    (mme-subevent (read-midi-meta-event #x1 '(1 2 3 4))))))

(ert-deftest midi-utils-sequence-number-to-bytes ()
  (should
   (equal (sequence-number-to-bytes
           (make-sequence-number :msb #x12 :lsb #x34))
          '(#x12 #x34))))

(ert-deftest midi-utils-marker-parsing ()
  (let ((marker (create-midi-marker '(65 66))))
    (should (midi-marker-p marker))
    (should (string= (midi-marker-text marker) "AB"))))

(ert-deftest midi-utils-smpte-offset-round-trip ()
  (dolist (case '((#x01 24 nil)
                  (#x21 25 nil)
                  (#x41 30 t)
                  (#x61 30 nil)))
    (let* ((bytes (list (car case) 2 3 4 5))
           (offset (create-smpte-offset bytes)))
      (should (= (smpte-offset-hours offset) 1))
      (should (= (smpte-offset-frame-rate offset) (nth 1 case)))
      (should (eq (smpte-offset-drop-frame-p offset) (nth 2 case)))
      (should (equal (smpte-offset-to-bytes offset)
                     bytes)))))

(ert-deftest midi-utils-smpte-offset-formatting ()
  (should
   (string=
    (smpte-offset-to-string
     (make-smpte-offset :hours 1 :minutes 2 :seconds 3
                        :frames 4 :sub-frames 5))
    "01:02:03 frames=4 subframes=5 fps=24")))

(ert-deftest midi-utils-meta-event-filtering ()
  (let* ((tempo-event
          (make-midi-event
           :delta-time 0
           :subevent
           (make-midi-meta-event
            :subevent (make-set-tempo :ms-per-quarter-note 500000))))
         (text-event
          (make-midi-event
           :delta-time 0
           :subevent
           (make-midi-meta-event
            :subevent (make-text-event :text "text"))))
         (track (make-midi-track :header-tag "MTrk"
                                 :events (list tempo-event text-event))))
    (should (equal (get-midi-meta-events track)
                   (list tempo-event text-event)))
    (should (equal (get-midi-meta-events track 'set-tempo)
                   (list tempo-event)))))

(ert-deftest midi-utils-sets-existing-tempo ()
  (let* ((tempo (make-set-tempo :ms-per-quarter-note 1000000))
         (midi-file
          (make-midi-file
           :tracks
           (list
            (make-midi-track
             :events
             (list
              (make-midi-event
               :delta-time 0
               :subevent
               (make-midi-meta-event :subevent tempo))))))))
    (mf-set-tempo midi-file 120)
    (should (= (set-tempo-ms-per-quarter-note tempo) 500000))))

(ert-deftest midi-utils-rejects-setting-missing-tempo ()
  (should-error
   (mf-set-tempo
    (make-midi-file
     :tracks (list (make-midi-track :events nil)))
    120)
   :type 'error))

(ert-deftest midi-utils-midi-file-ticks-per-beat ()
  (should
   (= (midi-file-ticks-per-beat
       (make-midi-file
        :time-division
        (make-time-division :type 'ticks-per-beat :value 96)))
      96))
  (should-error
   (midi-file-ticks-per-beat
    (make-midi-file
     :time-division
     (make-time-division
      :type 'frames-per-second :value 24 :ticks-per-frame 40)))))

(ert-deftest midi-utils-empty-track-header-bytes ()
  (should
   (equal (midi-track-to-bytes
           (make-midi-track :header-tag (unibyte-string ?M ?T ?r ?k)
                            :events nil))
          '(?M ?T ?r ?k 0 0 0 0))))

(ert-deftest midi-utils-serialization-preserves-event-payloads ()
  (let* ((blob (list 1 2 3))
         (sequencer-event
          (make-midi-event
           :delta-time 0
           :subevent
           (make-midi-meta-event
            :subevent (make-sequencer-specific :blob blob))))
         (end-event
          (make-midi-event
           :delta-time 0
           :subevent
           (make-midi-meta-event :subevent (make-end-of-track))))
         (first-track
          (make-midi-track :header-tag "MTrk"
                           :events (list sequencer-event end-event)))
         (second-track
          (make-midi-track :header-tag "MTrk" :events nil))
         (midi-file
          (make-midi-file
           :header-tag "MThd"
           :format-type 1
           :time-division
           (make-time-division :type 'ticks-per-beat :value 96)
           :tracks (list first-track second-track))))
    (midi-file-to-bytes midi-file)
    (should (equal blob '(1 2 3)))))

(ert-deftest midi-utils-reads-empty-midi-file ()
  (let ((file (make-temp-file "empty-midi-")))
    (unwind-protect
        (progn
          (with-temp-file file
            (set-buffer-multibyte nil)
            (insert (midi-bytes-to-string
                     '(?M ?T ?h ?d 0 0 0 6
                       0 0 0 0 0 96))))
          (let ((midi-file (read-midi-file file)))
            (should (string= (mf-header-tag midi-file) "MThd"))
            (should (= (mf-format-type midi-file) 0))
            (should-not (mf-tracks midi-file))))
      (delete-file file))))

(ert-deftest midi-utils-rejects-invalid-file-header-size ()
  (let ((file (make-temp-file "invalid-midi-")))
    (unwind-protect
        (progn
          (with-temp-file file
            (set-buffer-multibyte nil)
            (insert (midi-bytes-to-string
                     '(?M ?T ?h ?d 0 0 0 5))))
          (should-error (read-midi-file file)
                        :type 'error))
      (delete-file file))))

(ert-deftest midi-utils-rejects-invalid-file-header-tag ()
  (let ((file (make-temp-file "invalid-midi-")))
    (unwind-protect
        (progn
          (with-temp-file file
            (set-buffer-multibyte nil)
            (insert (midi-bytes-to-string
                     '(?N ?o ?p ?e 0 0 0 6))))
          (should-error (read-midi-file file)
                        :type 'error))
      (delete-file file))))

(ert-deftest midi-utils-rejects-invalid-track-header-tag ()
  (let ((file (make-temp-file "invalid-midi-")))
    (unwind-protect
        (progn
          (with-temp-file file
            (set-buffer-multibyte nil)
            (insert (midi-bytes-to-string
                     '(?M ?T ?h ?d 0 0 0 6
                       0 0 0 1 0 96
                       ?N ?o ?p ?e 0 0 0 0))))
          (should-error (read-midi-file file)
                        :type 'error))
      (delete-file file))))

(ert-deftest midi-utils-reads-bounded-track-payload ()
  (let ((file (make-temp-file "midi-track-")))
    (unwind-protect
        (progn
          (with-temp-file file
            (set-buffer-multibyte nil)
            (insert (midi-bytes-to-string
                     '(?M ?T ?h ?d 0 0 0 6
                       0 0 0 1 0 96
                       ?M ?T ?r ?k 0 0 0 4
                       0 #x90 60 64))))
          (let* ((midi-file (read-midi-file file))
                 (event (car (mt-events (car (mf-tracks midi-file))))))
            (should (eq (me-subsubtype event) 'note-on))
            (should (= (note-on-velocity (me-subsubevent event)) 64))))
      (delete-file file))))

(ert-deftest midi-utils-rejects-event-beyond-track-payload ()
  (let ((file (make-temp-file "invalid-midi-track-")))
    (unwind-protect
        (progn
          (with-temp-file file
            (set-buffer-multibyte nil)
            (insert (midi-bytes-to-string
                     '(?M ?T ?h ?d 0 0 0 6
                       0 0 0 1 0 96
                       ?M ?T ?r ?k 0 0 0 3
                       0 #x90 60))))
          (should-error (read-midi-file file)
                        :type 'error))
      (delete-file file))))

(ert-deftest midi-utils-reads-channel-running-status ()
  (let ((events
         (midi-track--read-events
          '(0 #x90 60 64
            10 62 65
            0 #xc0 40
            0 41))))
    (should (= (length events) 4))
    (should (= (me-delta-time (cadr events)) 10))
    (should (equal
             (cl-loop for event in (cl-subseq events 0 2)
                      collect (note-on-pitch (me-subsubevent event)))
             '("C4" "D4")))
    (should (equal
             (cl-loop for event in (cl-subseq events 2)
                      collect (program-change-instrument
                               (me-subsubevent event)))
             '(violin viola)))))

(ert-deftest midi-utils-rejects-running-status-without-channel-status ()
  (should-error
   (midi-track--read-events '(0 60 64))
   :type 'error))

(ert-deftest midi-utils-meta-event-clears-running-status ()
  (should-error
   (midi-track--read-events
    '(0 #x90 60 64
      0 #xff #x2f 0
      0 62 65))
   :type 'error))

(provide 'test-midi-utils)

;;; test-midi-utils.el ends here
