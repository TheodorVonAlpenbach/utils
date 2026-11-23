;;; midi-utils.el --- MIDI encoding and decoding helpers -*- lexical-binding: t; -*-

;;; Commentary:

;; Conversion helpers for MIDI byte streams and variable-length quantities.

;;; Code:

(require 'cl-lib)
(require 'mb-utils-io)
(require 'mb-utils-math)

(defun midi-bytes-to-string (bytes)
  "Convert a list of MIDI BYTES to a unibyte string."
  (apply #'unibyte-string bytes))

(defun midi-data-byte-p (byte)
  "Return non-nil when BYTE is a valid seven-bit MIDI data byte."
  (and (integerp byte) (<= 0 byte #x7f)))

(defun midi-validate-data-bytes (bytes)
  "Return BYTES after validating them as seven-bit MIDI data bytes."
  (dolist (byte bytes)
    (unless (midi-data-byte-p byte)
      (error "Invalid MIDI data byte: %S" byte)))
  bytes)

(defun midi-read-chunk-header (expected-tag)
  "Read a MIDI chunk header and return its tag and payload size.
Signal an error unless the four-byte tag equals EXPECTED-TAG."
  (let ((tag (midi-bytes-to-string (read-bytes 4)))
        (size (bytes-to-int (read-bytes 4))))
    (unless (string= tag expected-tag)
      (error "Invalid MIDI chunk tag: expected %S, got %S"
             expected-tag tag))
    (list tag size)))

(defun midi-read-variable-length-integer ()
  "Read a MIDI variable-length integer from the current hexl stream.
Return a list containing its decoded value and encoded byte count."
  (let ((bytes (cl-loop for byte = (read-byte) then (read-byte)
                       collect (mod byte 128)
                       until (< byte 128))))
    (list (cl-reduce (lambda (value byte) (+ (* value 128) byte))
                     bytes :initial-value 0)
          (length bytes))))

(defun midi-int-to-variable-length-quantity (integer)
  "Convert INTEGER to a MIDI variable-length quantity of at most four bytes."
  (last (int-to-variable-length-quantity integer) 4))

(provide 'midi-utils)

;;; midi-utils.el ends here
