;;; test-midi-utils.el --- Tests for MIDI utilities -*- lexical-binding: t; -*-

(require 'ert)
(require 'midi-utils)
(require 'midi-meta-event)
(require 'midi-track)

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

(ert-deftest midi-utils-text-event-byte-round-trip ()
  (let* ((bytes '(0 127 128 255))
         (event (create-text-event bytes)))
    (should-not (multibyte-string-p (text-event-text event)))
    (should (equal (text-event-to-bytes event)
                   (list (length bytes) bytes)))))

(ert-deftest midi-utils-sequence-number-to-bytes ()
  (should
   (equal (sequence-number-to-bytes
           (make-sequence-number :msb #x12 :lsb #x34))
          '(2 #x12 #x34))))

(ert-deftest midi-utils-empty-track-header-bytes ()
  (should
   (equal (midi-track-to-bytes
           (make-midi-track :header-tag (unibyte-string ?M ?T ?r ?k)
                            :events nil))
          '(?M ?T ?r ?k 0 0 0 0))))

(provide 'test-midi-utils)

;;; test-midi-utils.el ends here
