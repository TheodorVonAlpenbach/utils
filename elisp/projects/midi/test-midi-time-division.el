;;; test-midi-time-division.el --- Tests for MIDI header division -*- lexical-binding: t; -*-

(require 'ert)
(require 'midi-time-division)

(ert-deftest midi-time-division-ticks-per-beat ()
  "Bit 15 clear is ticks per quarter note, including the sample files' 384."
  (should (equal (bytes-to-time-division '(1 128))
                 (make-time-division :type 'ticks-per-beat :value 384)))
  (should (equal (time-division-to-bytes
                  (make-time-division :type 'ticks-per-beat :value 384))
                 '(1 128)))
  (should (equal (time-division-to-bytes
                  (make-time-division :type 'ticks-per-beat :value 480))
                 '(1 224)))
  (should (equal (bytes-to-time-division '(#x7f #xff))
                 (make-time-division :type 'ticks-per-beat :value #x7fff)))
  (should (equal (time-division-to-string
                  (make-time-division :type 'ticks-per-beat :value 384))
                 "Time division: 384 ticks-per-beat")))

(ert-deftest midi-time-division-smpte-and-round-trip ()
  "Bit 15 set keeps the low 15 bits, and every sample word round-trips."
  ;; 25 frames per second is the signed byte -25 (#xe7), then 40 ticks.
  (should (equal (bytes-to-time-division '(#xe7 #x28))
                 (make-time-division :type 'frames-per-second :value 26408)))
  (should (equal (time-division-to-bytes
                  (make-time-division :type 'frames-per-second :value 26408))
                 '(#xe7 #x28)))
  (should (equal (bytes-to-time-division '(#x80 0))
                 (make-time-division :type 'frames-per-second :value 0)))
  (dolist (bytes '((0 0) (1 128) (1 224) (#x7f #xff)
                   (#x80 0) (#xff #xff) (#xe7 #x28)))
    (should (equal (time-division-to-bytes (bytes-to-time-division bytes))
                   bytes))))

(ert-deftest midi-time-division-rejects-invalid-input ()
  "Division bytes, types, and 15-bit values are checked before use."
  (dolist (bytes '((1) (1 128 0) (1 . 128) (256 0) (-1 0) nil "384"))
    (should-error (bytes-to-time-division bytes) :type 'user-error))
  (should-error (time-division-to-bytes
                 (make-time-division :type 'ticks-per-beat :value 32768))
                :type 'user-error)
  (should-error (time-division-to-bytes
                 (make-time-division :type 'ticks-per-beat :value -1))
                :type 'user-error)
  (should-error (time-division-to-bytes
                 (make-time-division :type 'metrical :value 384))
                :type 'user-error)
  (should-error (time-division-to-bytes nil) :type 'user-error)
  (should-error (time-division-to-string nil) :type 'user-error)
  (should-error (time-division-to-string
                 (make-time-division :type 'ticks-per-beat :value 384.0))
                :type 'user-error))

(provide 'test-midi-time-division)

;;; test-midi-time-division.el ends here
