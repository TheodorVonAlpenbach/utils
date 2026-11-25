;;; test-midi-constants.el --- Tests for MIDI vocabulary tables -*- lexical-binding: t; -*-

(require 'ert)
(require 'midi-constants)

(ert-deftest midi-constants-channel-events ()
  "Channel-event ids are status nibbles, and unknown names are nil."
  (should (eql (mce-type-id 'note-off) #x8))
  (should (eq (mce-type #x8) 'note-off))
  (should (eql (mce-type-id 'note-aftertouch) #xa))
  (should (eql (mce-type-id 'program-change) #xc))
  (should (eq (mce-type #xe) 'pitch-bend))
  (should-not (mce-type-id 'unknown))
  (should-not (mce-type #x0)))

(ert-deftest midi-constants-meta-events ()
  "Meta-event lookup returns the name or id, not the length column."
  (should (eql (mme-type-id 'cue-point) #x7))
  (should (eq (mme-type #x7) 'cue-point))
  (should (eq (mme-type #x9) 'other-text-event))
  (should (eql (mme-type-id 'other-text-event) #x9))
  (should (eq (mme-type #x51) 'set-tempo))
  (should (eql (mme-type-id 'end-of-track) #x2f))
  (should (eql (mme-type-id 'key-signature) #x59))
  (should-not (mme-type #x8))
  (should-not (mme-type-id 'unknown)))

(ert-deftest midi-constants-controllers ()
  "Controller names resolve to the first id, including duplicate rows."
  (should (eql (midi-controller-type-id 'bank-select) 0))
  (should (eq (midi-controller-type 0) 'bank-select))
  (should (eq (midi-controller-type 32) 'bank-select))
  (should (eql (midi-controller-type-id 'undefined) 3))
  (should (eql (midi-controller-type-id 'pan) 10))
  (should (eq (midi-controller-type 10) 'pan))
  (should (eq (midi-controller-type 66) 'sustenuto-on/off))
  (should (eql (midi-controller-type-id 'data-entry-+1) 96))
  (should (eql (midi-controller-type-id 'data-entry--1) 97))
  (should-not (midi-controller-type 200))
  (should-not (midi-controller-type-id 'unknown)))

(ert-deftest midi-constants-instruments ()
  "Instrument ids stay 1-based through gunshot at 128."
  (should (eq (midi-instrument-name 1) 'acoustic-grand-piano))
  (should (eql (midi-instrument-id 'fretless-bass) 36))
  (should (eq (midi-instrument-name 36) 'fretless-bass))
  (should (eql (midi-instrument-id 'gunshot) 128))
  (should (eq (midi-instrument-name 128) 'gunshot))
  (should-not (midi-instrument-name 0))
  (should-not (midi-instrument-id 'piano)))

(ert-deftest midi-constants-pitch-classes ()
  "Pitch-class lookup compares strings by value."
  (should (eql (midi-chrome-id "C") 0))
  (should (eql (midi-chrome-id (concat "C" "#")) 1))
  (should (eql (midi-chrome-id "E") 4))
  (should (eql (midi-chrome-id "B") 11))
  (should-not (midi-chrome-id "H"))
  (should-not (midi-chrome-id "A# "))
  (should (equal (cadr (assq 'minor midi-key-chromees))
                 '("Ab" "Eb" "Bb" "F" "C" "G" "D" "A" "E" "B"
                   "F#" "C#" "G#" "D#" "A#"))))

(provide 'test-midi-constants)

;;; test-midi-constants.el ends here
