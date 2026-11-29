;;; test-midi-file.el --- Tests for MIDI files -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'ert)
(require 'midi-file)

(defconst midi-file-test-sample
  (expand-file-name "data/test.midi"
                    (file-name-directory load-file-name))
  "Sample MIDI file next to this test.")

(defun midi-file-test-bytes (file)
  "Return the raw bytes of FILE."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (string-to-list (buffer-string))))

(defun midi-file-test-call (bytes function)
  "Write BYTES to a temporary file and call FUNCTION with its path."
  (let ((file (make-temp-file "midi-file-test-" nil ".midi")))
    (unwind-protect
        (progn
          (with-temp-file file
            (set-buffer-multibyte nil)
            (insert (apply #'unibyte-string bytes)))
          (funcall function file))
      (delete-file file))))

(defun midi-file-test-division ()
  "Return a 384 ticks-per-beat division."
  (make-time-division :type 'ticks-per-beat :value 384))

(defun midi-file-test-empty-track ()
  "Return an MTrk chunk with no events."
  (make-midi-track :header-tag "MTrk" :events nil))

(defun midi-file-test-format-zero ()
  "Return a one-track format 0 file with an end-of-track event."
  (append '(77 84 104 100 0 0 0 6 0 0 0 1 1 128)
          '(77 84 114 107 0 0 0 4 0 255 47 0)))

(ert-deftest midi-file-sample-round-trip ()
  "The sample file reads and writes back to the same bytes."
  (let* ((raw (midi-file-test-bytes midi-file-test-sample))
         (mf (read-midi-file midi-file-test-sample))
         (division (mf-time-division mf))
         (control (car (mf-tracks mf)))
         (tempo (mt-find-first-event control 'set-tempo))
         (copy (make-temp-file "midi-file-sample-" nil ".midi")))
    (unwind-protect
        (progn
          (should (= (length raw) 147))
          (should (equal (mf-original-file mf) midi-file-test-sample))
          (should (equal (mf-header-tag mf) "MThd"))
          (should (= (mf-format-type mf) 1))
          (should (= (length (mf-tracks mf)) 3))
          (should (eq (td-type division) 'ticks-per-beat))
          (should (= (td-value division) 384))
          (should (eq (midi-file-ticks-per-beat mf) division))
          (should (equal (midi-file-to-bytes mf) raw))
          (should (equal (sequence-or-track-name-text
                          (me-subsubevent (car (mt-events control))))
                         "control track"))
          (should (= (set-tempo-to-bpm (me-subsubevent tempo)) 60))
          (should (string-prefix-p
                   (concat "\nOriginal file: " midi-file-test-sample
                           "\nFormat type: 1\n"
                           "Time division: 384 ticks-per-beat\n"
                           "Track 1\n")
                   (midi-file-to-string mf)))
          (write-midi-file mf copy)
          (should (equal (midi-file-test-bytes copy) raw)))
      (delete-file copy))))

(ert-deftest midi-file-header ()
  "Format 0 round-trips, and an extended header writes six bytes."
  (let ((bytes (midi-file-test-format-zero)))
    (midi-file-test-call
     bytes
     (lambda (file)
       (let ((mf (read-midi-file file)))
         (should (= (mf-format-type mf) 0))
         (should (= (length (mf-tracks mf)) 1))
         (should (equal (midi-file-to-bytes mf) bytes))))))
  (midi-file-test-call
   (append '(77 84 104 100 0 0 0 8 0 0 0 1 1 128 0 0)
           '(77 84 114 107 0 0 0 4 0 255 47 0))
   (lambda (file)
     (should (equal (midi-file-to-bytes (read-midi-file file))
                    (midi-file-test-format-zero)))))
  (should-error
   (midi-file-test-call '(77 84 104 100 0 0 0 6 0 0 0 2 1 128)
                        #'read-midi-file)
   :type 'user-error))

(ert-deftest midi-file-set-tempo ()
  "Setting the sample tempo stores the same microseconds as before."
  (let ((mf (read-midi-file midi-file-test-sample)))
    (should (= (mf-set-tempo mf 120) 500000))
    (should (= (set-tempo-to-bpm
                (me-subsubevent
                 (mt-find-first-event (car (mf-tracks mf)) 'set-tempo)))
               120))
    (should (= (mf-set-tempo mf 90) 666666)))
  (let ((mf (read-midi-file midi-file-test-sample)))
    (mf-set-tempo mf 120)
    (let ((copy (make-temp-file "midi-file-tempo-" nil ".midi")))
      (unwind-protect
          (progn
            (write-midi-file mf copy)
            (should (= (set-tempo-to-bpm
                        (me-subsubevent
                         (mt-find-first-event
                          (car (mf-tracks (read-midi-file copy)))
                          'set-tempo)))
                       120)))
        (delete-file copy))))
  (should-error
   (midi-file-test-call (midi-file-test-format-zero)
                        (lambda (file)
                          (mf-set-tempo (read-midi-file file) 120)))
   :type 'user-error))

(ert-deftest midi-file-rejects-invalid-input ()
  "A bad header, trailing bytes, and a bad file are user errors."
  (should-error (read-midi-file "/no/such/midi-file.mid") :type 'user-error)
  (should-error
   (midi-file-test-call '(77 84 114 107 0 0 0 6 0 1 0 0 1 128)
                        #'read-midi-file)
   :type 'user-error)
  (should-error
   (midi-file-test-call '(77 84 104 100 0 0 0 4 0 0 0 1)
                        #'read-midi-file)
   :type 'user-error)
  (should-error
   (midi-file-test-call '(77 84 104 100 0 0 0 6 0 3 0 0 1 128)
                        #'read-midi-file)
   :type 'user-error)
  (should-error
   (midi-file-test-call (append (midi-file-test-format-zero) '(0))
                        #'read-midi-file)
   :type 'user-error)
  (should-error (midi-file-to-bytes nil) :type 'user-error)
  (should-error (write-midi-file (make-midi-file) 5) :type 'user-error)
  (should-error
   (midi-file-to-bytes
    (make-midi-file :header-tag "MThd"
                    :format-type 0
                    :time-division (midi-file-test-division)
                    :tracks (list (midi-file-test-empty-track)
                                  (midi-file-test-empty-track))))
   :type 'user-error))

(provide 'test-midi-file)

;;; test-midi-file.el ends here
