;;; test-midi-system-exclusive-event.el --- Sysex -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'ert)
(require 'midi-event)
(require 'midi-system-exclusive-event)

(defun midi-sysex-test-read (bytes count)
  "Read COUNT events from BYTES in a hexl buffer."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert (apply #'unibyte-string bytes))
    (hexl-mode)
    (hexl-beginning-of-buffer 1)
    (cl-loop repeat count collect (read-midi-event))))

(ert-deftest midi-sysex-general-midi-on ()
  "A General MIDI On message keeps F0 outside the stored length."
  (let* ((bytes '(0 #xf0 5 #x7e #x7f 9 1 #xf7))
         (event (car (midi-sysex-test-read bytes 1)))
         (sysex (me-subevent event)))
    (should (equal (midi-event-to-bytes event) bytes))
    (should (eq (me-subsubtype event) 'system-exclusive))
    (should (equal (mse-data sysex) '(#x7e #x7f 9 1 #xf7)))
    (should (equal (me-subsubevent event) '(#x7e #x7f 9 1 #xf7)))
    (should (equal (midi-event-to-string event)
                   "     0 system-exclusive 7E 7F 09 01 F7\n"))
    (should (equal (midi-system-exclusive-event-to-bytes sysex)
                   '(#xf0 5 #x7e #x7f 9 1 #xf7)))))

(ert-deftest midi-sysex-escape-and-empty ()
  "An F7 escape and an empty F0 message round-trip."
  (let* ((bytes '(0 #xf7 3 1 2 #xf7))
         (event (car (midi-sysex-test-read bytes 1))))
    (should (equal (midi-event-to-bytes event) bytes))
    (should (eq (me-subsubtype event) 'sysex-escape))
    (should (equal (mse-data (me-subevent event)) '(1 2 #xf7)))
    (should (equal (midi-event-to-string event)
                   "     0 sysex-escape 01 02 F7\n")))
  (let* ((bytes '(0 #xf0 0))
         (event (car (midi-sysex-test-read bytes 1))))
    (should (equal (midi-event-to-bytes event) bytes))
    (should-not (mse-data (me-subevent event)))
    (should (equal (midi-event-to-string event)
                   "     0 system-exclusive\n")))
  (let* ((data (make-list 128 0))
         (bytes (append '(0 #xf0 #x81 0) data))
         (event (car (midi-sysex-test-read bytes 1))))
    (should (equal (midi-event-to-bytes event) bytes))
    (should (= (length (mse-data (me-subevent event))) 128))))

(ert-deftest midi-sysex-clears-running-status ()
  "A system-exclusive event cancels the previous channel status."
  (let ((events (midi-sysex-test-read
                 '(0 #x90 60 90 0 #xf0 0 0 60 0) 2)))
    (should (eq (me-subsubtype (nth 0 events)) 'note-on))
    (should (eq (me-subsubtype (nth 1 events)) 'system-exclusive)))
  (should-error
   (midi-sysex-test-read '(0 #x90 60 90 0 #xf0 0 0 60 0) 3)
   :type 'user-error))

(ert-deftest midi-sysex-rejects-invalid-input ()
  "A bad status or data byte is a user error."
  (should-error (midi-system-exclusive-event-to-bytes nil)
                :type 'user-error)
  (should-error
   (midi-system-exclusive-event-to-bytes
    (make-midi-system-exclusive-event :status #xf8 :data nil))
   :type 'user-error)
  (should-error
   (midi-system-exclusive-event-to-bytes
    (make-midi-system-exclusive-event :status #xf0 :data '(256)))
   :type 'user-error)
  (should-error
   (read-midi-system-exclusive-event #xf0 'x)
   :type 'user-error)
  (should-error
   (me-subsubtype
    (make-midi-event
     :delta-time 0
     :subevent (list 'midi-system-exclusive-event nil)))
   :type 'user-error))

(provide 'test-midi-system-exclusive-event)

;;; test-midi-system-exclusive-event.el ends here
