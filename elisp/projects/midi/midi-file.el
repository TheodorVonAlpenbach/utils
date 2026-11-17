;;; midi-file.el --- Standard MIDI file model and I/O -*- lexical-binding: t; -*-

;;; Commentary:

;; Reading, writing, and manipulating standard MIDI files.

;;; Code:

(require 'cl-lib)
(require 'midi-track)
(require 'midi-time-division)
(require 'midi-utils)

(cl-defstruct (midi-file (:type list) :named (:conc-name mf-))
  (original-file)
  (header-tag)
  (format-type)
  (time-division)
  (tracks))

(defun midi-file--read-header-tag ()
  "Read and return the current MIDI file header tag."
  (let ((header-tag (midi-bytes-to-string (read-bytes 4)))
        (header-size (bytes-to-int (read-bytes 4))))
    (unless (= header-size 6)
      (error "Invalid MIDI header size: %d" header-size))
    header-tag))

(cl-defun read-midi-file (file)
  "Read FILE into an Emacs Lisp MIDI model."
  (with-file-readonly file
    (hexl-mode)
    (hexl-beginning-of-buffer 1)
    (let* ((header-tag (midi-file--read-header-tag))
	   (format-type (bytes-to-int (read-bytes 2)))
	   (number-of-tracks (bytes-to-int (read-bytes 2)))
	   (time-division (bytes-to-time-division (read-bytes 2)))
	   (tracks (cl-loop repeat number-of-tracks
			    collect (read-midi-track))))
      (make-midi-file
       :original-file file
       :header-tag header-tag
       :format-type format-type
       :time-division time-division
       :tracks tracks))))
;;(read-midi-file "c:/Documents and Settings/matsb/My Documents/projects/UiO/project/bach-chorals/midi/000206b_.mid")

(cl-defun write-midi-file (mf file)
  (bytes-to-file (midi-file-to-bytes mf) file))
;;(write-midi-file (read-midi-file "c:/emacs-22.1/site-lisp/mb-lisp/midi/test.midi") "c:/emacs-22.1/site-lisp/mb-lisp/midi/test-new.midi")
;;(read-midi-file "c:/emacs-22.1/site-lisp/mb-lisp/midi/test-new.midi")

(cl-defun midi-file-to-bytes (mf)
  "Converts midi-file MF to bytes.
``write-midi-file''
`write-midi-file'
write-midi-file"
  (append (string-to-list (mf-header-tag mf))
	  (int-to-bytes 6 4)
	  (int-to-bytes (mf-format-type mf) 2)
	  (int-to-bytes (length (mf-tracks mf)) 2)
	  (time-division-to-bytes (mf-time-division mf))
	  (flatten (mapcar #'midi-track-to-bytes (mf-tracks mf)))))

;;; print
(cl-defun midi-file-to-string (mf)
  (apply #'concat 
	 (format "\n")
	 (format "Orignal file: %s\n" (mf-original-file mf))
	 (format "Format type: %d\n" (mf-format-type mf))
	 (format "%s\n" (time-division-to-string (mf-time-division mf))) 
	 (cl-loop for track in (mf-tracks mf)
	       for track-number from 1
	       collect (midi-track-to-string track track-number))))
;;(midi-file-to-string (test-midi))

;;; manipulations
(cl-defun mf-set-tempo (mf bpm)
  "Sets tempo in mf to BPM"
  (let* ((mt (car (mf-tracks mf)))
	 (mes (midi-meta-events (mt-events mt)))
	 (ste (me-subsubevent (car (mme-subevents mes '(set-tempo))))))
    (if ste
      (setf-tempo-bpm ste bpm)
      (error "Couldn't set tempo in midi file MF. The MF lacks an
      existing set-tempo event. This version doesn't support
      adding a new one"))))

;;; queries
(cl-defun midi-file-ticks-per-beat (mf)
  (mf-time-division mf))

(cl-defun get-midi-meta-events (mt &optional type)
  "Return meta events from MIDI track MT.
When TYPE is non-nil, return only events whose subevent has that type."
  (cl-loop for event in (midi-meta-events (mt-events mt))
           when (or (null type)
                    (eq (me-subsubtype event) type))
           collect event))


(provide 'midi-file)

;;; midi-file.el ends here
