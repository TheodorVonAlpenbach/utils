;;; test-midi-track.el --- Tests for MIDI tracks -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'ert)
(require 'midi-track)

(defconst midi-track-test-sample
  (expand-file-name "data/test.midi"
                    (file-name-directory load-file-name))
  "Sample MIDI file next to this test.")

(defun midi-track-test-read (bytes)
  "Read every track chunk in BYTES from a hexl buffer."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert (apply #'unibyte-string bytes))
    (hexl-mode)
    (hexl-beginning-of-buffer 1)
    (cl-loop while (< (read-position) (length bytes))
             collect (read-midi-track))))

(defun midi-track-test-sample ()
  "Return the raw bytes and tracks of the sample MIDI file."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally midi-track-test-sample)
    (let* ((raw (string-to-list (buffer-string)))
           (size (length raw)))
      (hexl-mode)
      (hexl-beginning-of-buffer 1)
      (read-bytes 14)
      (list raw
            (cl-loop while (< (read-position) size)
                     collect (read-midi-track))))))

(defun midi-track-test-track (deltas)
  "Return an MTrk chunk whose events have DELTAS."
  (make-midi-track
   :header-tag "MTrk"
   :events (cl-loop for delta in deltas
                    collect (make-midi-event
                             :delta-time delta
                             :subevent (make-end-of-track)))))

(ert-deftest midi-track-round-trip ()
  "The sample tracks and an empty track read back to the same bytes."
  (let* ((sample (midi-track-test-sample))
         (raw (car sample))
         (tracks (nth 1 sample))
         (control (car tracks))
         (melody (nth 1 tracks))
         (alto (nth 2 tracks))
         (tempo (mt-find-first-event control 'set-tempo))
         (signature (mt-find-first-event control 'midi-time-signature)))
    (should (= (length tracks) 3))
    (should (equal (cl-loop for track in tracks
                            append (midi-track-to-bytes track))
                   (nthcdr 14 raw)))
    (should (equal (sequence-or-track-name-text
                    (me-subsubevent (car (mt-events control))))
                   "control track"))
    (should (eq (me-subsubtype tempo) 'set-tempo))
    (should (= (set-tempo-to-bpm (me-subsubevent tempo)) 60))
    (should (= (midi-time-signature-numerator (me-subsubevent signature)) 4))
    (should-not (mt-find-first-event control 'key-signature))
    (should (equal (note-on-pitch (me-subsubevent (car (mt-events melody))))
                   "C4"))
    (should (= (mce-channel (me-subevent (car (mt-events melody)))) 0))
    (should (eql (me-delta-time (nth 1 (mt-events melody))) 384))
    (should (equal (midi-track-to-string melody 1)
                   (concat "Track 1\n"
                           "     0 note-on C4 90\n"
                           "   384 note-on C4 0\n"
                           "     0 end-of-track \n")))
    (should (equal (note-on-pitch (me-subsubevent (car (mt-events alto))))
                   "A4"))
    (should (= (mce-channel (me-subevent (car (mt-events alto)))) 1))
    (let ((empty (car (midi-track-test-read '(77 84 114 107 0 0 0 0)))))
      (should-not (mt-events empty))
      (should (equal (midi-track-to-bytes empty)
                     '(77 84 114 107 0 0 0 0)))
      (should (equal (midi-track-to-string empty 0) "Track 0\n")))))

(ert-deftest midi-track-running-status ()
  "Running status works inside a track and does not cross tracks."
  (let ((track (car (midi-track-test-read
                     (append '(77 84 114 107 0 0 0 11)
                             '(0 #x90 60 90 10 60 0 0 #xff #x2f 0))))))
    (should (equal (me-subsubevent (nth 1 (mt-events track)))
                   (make-note-on :pitch "C4" :velocity 0)))
    (should (equal (midi-event-to-bytes (nth 1 (mt-events track)))
                   '(10 #x90 60 0))))
  (should-error
   (midi-track-test-read
    (append '(77 84 114 107 0 0 0 4 0 #x90 60 90)
            '(77 84 114 107 0 0 0 3 0 60 0)))
   :type 'user-error))

(ert-deftest midi-track-absolute-times ()
  "Absolute time keeps a leading rest and multiplies by the factor."
  (let ((track (midi-track-test-track '(10 20 30))))
    (should (eq (midi-track-with-absolute-times track) track))
    (should (equal (mapcar #'me-delta-time (mt-events track)) '(10 30 60))))
  (let ((track (midi-track-test-track '(10 20 30))))
    (midi-track-with-absolute-times track 0.5)
    (should (equal (mapcar #'me-delta-time (mt-events track))
                   '(5.0 15.0 30.0))))
  (let ((track (midi-track-test-track '(0 384))))
    (midi-track-with-absolute-times track (/ 1.0 384))
    (should (equal (mapcar #'me-delta-time (mt-events track)) '(0.0 1.0)))))

(ert-deftest midi-track-rejects-invalid-input ()
  "A bad tag, a short chunk, and a bad track are user errors."
  (should-error (midi-track-test-read '(77 84 104 100 0 0 0 0))
                :type 'user-error)
  (should-error
   (midi-track-test-read '(77 84 114 107 0 0 0 1 0 #xff #x2f 0))
   :type 'user-error)
  (should-error (midi-track-to-bytes nil) :type 'user-error)
  (should-error (midi-track-to-bytes (make-midi-track :header-tag "MThd"
                                                      :events nil))
                :type 'user-error)
  (should-error (midi-track-to-bytes (make-midi-track :header-tag "MTrk"
                                                      :events 'x))
                :type 'user-error)
  (should-error (midi-track-to-string (midi-track-test-track '(0)) 1.5)
                :type 'user-error)
  (should-error (midi-track-with-absolute-times (midi-track-test-track '(0))
                                                'x)
                :type 'user-error)
  (should-error
   (midi-track-with-absolute-times
    (make-midi-track :header-tag "MTrk"
                     :events (list (make-midi-event
                                    :delta-time nil
                                    :subevent (make-end-of-track)))))
   :type 'user-error))

(provide 'test-midi-track)

;;; test-midi-track.el ends here
