;;; midi-file.el --- Standard MIDI files -*- lexical-binding: t; -*-

;;; Commentary:

;; A Standard MIDI file is the tag "MThd", a 4-byte header length, the
;; format, the track count, the time division, and that many track
;; chunks.  Format 0 contains one track.  Extra header bytes are skipped
;; when reading.  Writing emits a 6-byte header.

;;; Code:

(require 'cl-lib)
(require 'mb-utils-io)
(require 'midi-time-division)
(require 'midi-track)

(defconst midi-file--tag "MThd"
  "Chunk tag of a Standard MIDI File header.")

(cl-defstruct (midi-file (:type list) :named (:conc-name mf-))
  "A Standard MIDI file.
ORIGINAL-FILE is the path that was read, or nil.  HEADER-TAG is
\"MThd\".  FORMAT-TYPE is 0, 1, or 2.  TIME-DIVISION is a
time-division struct.  TRACKS is a list of midi-track values."
  (original-file)
  (header-tag)
  (format-type)
  (time-division)
  (tracks))

(defun midi-file--check (mf)
  "Signal a user error unless MF is a Standard MIDI file."
  (unless (midi-file-p mf)
    (user-error "Not a MIDI file: %S" mf))
  (unless (equal (mf-header-tag mf) midi-file--tag)
    (user-error "MIDI file tag must be %s: %S"
                midi-file--tag (mf-header-tag mf)))
  (unless (memq (mf-format-type mf) '(0 1 2))
    (user-error "MIDI format out of range: %S" (mf-format-type mf)))
  (unless (time-division-p (mf-time-division mf))
    (user-error "Not a MIDI time division: %S" (mf-time-division mf)))
  (unless (proper-list-p (mf-tracks mf))
    (user-error "MIDI tracks must be a list: %S" (mf-tracks mf)))
  (when (and (= (mf-format-type mf) 0)
             (/= (length (mf-tracks mf)) 1))
    (user-error "MIDI format 0 must contain one track: %S"
                (length (mf-tracks mf))))
  (dolist (track (mf-tracks mf))
    (unless (midi-track-p track)
      (user-error "Not a MIDI track: %S" track)))
  mf)

(defun midi-file--integer (bytes)
  "Return the big-endian integer in BYTES."
  (cl-loop for byte in bytes
           for value = byte then (+ (* value 256) byte)
           finally return value))

(defun midi-file--integer-bytes (integer length what)
  "Return INTEGER as LENGTH big-endian bytes."
  (unless (and (integerp integer)
               (<= 0 integer (1- (expt 256 length))))
    (user-error "MIDI %s out of range: %S" what integer))
  (cl-loop for shift from (* 8 (1- length)) downto 0 by 8
           collect (logand (ash integer (- shift)) #xff)))

(defun read-midi-file (file)
  "Read FILE into a MIDI file struct.
The header tag is MThd.  The header length must be at least 6, and
any bytes beyond those six are skipped.  The file must contain the
declared number of tracks and no trailing bytes."
  (unless (and (stringp file)
               (file-regular-p file)
               (file-readable-p file))
    (user-error "MIDI file is not readable: %S" file))
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (let ((size (buffer-size)))
      (hexl-mode)
      (hexl-beginning-of-buffer 1)
      (let ((tag (apply #'unibyte-string (read-bytes 4))))
        (unless (equal tag midi-file--tag)
          (user-error "MIDI file tag must be %s: %S" midi-file--tag tag))
        (let* ((header-size (midi-file--integer (read-bytes 4)))
               (remaining (- size (read-position))))
          (unless (and (integerp header-size)
                       (>= header-size 6)
                       (<= header-size remaining))
            (user-error "MIDI header length out of range: %S" header-size))
          (let ((format-type (midi-file--integer (read-bytes 2)))
                (ntracks (midi-file--integer (read-bytes 2)))
                (division (bytes-to-time-division (read-bytes 2))))
            (unless (memq format-type '(0 1 2))
              (user-error "MIDI format out of range: %S" format-type))
            (when (> header-size 6)
              (read-bytes (- header-size 6)))
            (when (and (= format-type 0) (/= ntracks 1))
              (user-error "MIDI format 0 must contain one track: %S"
                          ntracks))
            (let ((tracks (cl-loop repeat ntracks
                                   collect (read-midi-track))))
              (when (< (read-position) size)
                (user-error "MIDI file has trailing bytes"))
              (make-midi-file :original-file file
                              :header-tag tag
                              :format-type format-type
                              :time-division division
                              :tracks tracks))))))))

(defun midi-file-to-bytes (mf)
  "Return the header and track bytes of MF.
The header length is 6."
  (midi-file--check mf)
  (append (string-to-list midi-file--tag)
          (midi-file--integer-bytes 6 4 "header length")
          (midi-file--integer-bytes (mf-format-type mf) 2 "format")
          (midi-file--integer-bytes (length (mf-tracks mf)) 2
                                    "track count")
          (time-division-to-bytes (mf-time-division mf))
          (cl-loop for track in (mf-tracks mf)
                   append (midi-track-to-bytes track))))

(defun write-midi-file (mf file)
  "Write MF to FILE, replacing any existing contents."
  (unless (stringp file)
    (user-error "MIDI file name must be a string: %S" file))
  (let ((bytes (midi-file-to-bytes mf)))
    (with-temp-file file
      (set-buffer-multibyte nil)
      (insert (apply #'unibyte-string bytes)))))

(defun midi-file-to-string (mf)
  "Return a description of MF and its tracks."
  (midi-file--check mf)
  (apply #'concat
         "\n"
         (format "Original file: %s\n" (mf-original-file mf))
         (format "Format type: %d\n" (mf-format-type mf))
         (format "%s\n" (time-division-to-string (mf-time-division mf)))
         (cl-loop for track in (mf-tracks mf)
                  for number from 1
                  collect (midi-track-to-string track number))))

(defun mf-set-tempo (mf bpm)
  "Set the first set-tempo event in MF to BPM.
Return the stored microseconds.  A file with no set-tempo event is
a user error.  An integer BPM uses the tempo module's truncating
division."
  (midi-file--check mf)
  (let* ((track (car (mf-tracks mf)))
         (events (and track (midi-meta-events (mt-events track))))
         (tempo (car (mme-subevents events '(set-tempo)))))
    (unless tempo
      (user-error "MIDI file has no set-tempo event"))
    (setf-tempo-bpm (me-subsubevent tempo) bpm)))

(defun midi-file-ticks-per-beat (mf)
  "Return the time-division struct of MF."
  (mf-time-division (midi-file--check mf)))

(provide 'midi-file)

;;; midi-file.el ends here
