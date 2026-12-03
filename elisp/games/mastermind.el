;;; mastermind.el --- Mastermind pegs and scoring -*- lexical-binding: t; -*-

;;; Commentary:

;; A peg is a color pair such as (:red ?r).  Black pegs are the right
;; color in the right place.  White pegs are the right color in
;; another place, and each secret peg is used once.  A positive prefix
;; sets the number of pegs.  A negative prefix also allows duplicates.

;;; Code:

(require 'cl-lib)
(require 'mb-sequences)

(defconst +default-number-of-pegs+ 4
  "Pegs in a game when no prefix is given.")

(defvar +number-of-pegs+ +default-number-of-pegs+
  "Pegs in the current game.")

(defvar *current-fasit* nil
  "Color pairs of the current secret.")

(defconst +peg-colors+
  '((:red ?r)
    (:yellow ?y)
    (:limegreen ?g)
    (:blue ?c)
    (:black ?b)
    (:white ?w))
  "Each color is a pair (COLOR-KEYWORD COLOR-CHARACTER).")

(defconst mastermind-solved-text
  (concat "\n\nCongratulations, you solved the problem! "
          "Press 'n' for starting a new game, "
          "or 'q' to quit Mastermind.")
  "Text inserted when every peg is in place.")

(cl-defun peg-char->color (char-or-string &optional (colors +peg-colors+))
  "Return the color pair for CHAR-OR-STRING."
  (cl-find (if (stringp char-or-string)
               (aref char-or-string 0)
             char-or-string)
           colors :key #'cadr))

(defun draw-list (sequence n &optional with-redrawal-p)
  "Return N elements from SEQUENCE.
With WITH-REDRAWAL-P, an element may be drawn again.  Otherwise
each drawn element is removed from the pool."
  (if with-redrawal-p
      (mastermind--draw-with-replacement sequence n)
    (mastermind--draw-without-replacement sequence n)))

(defun mastermind--draw-with-replacement (sequence n)
  "Return N elements drawn from SEQUENCE, putting each back."
  (cl-loop repeat n
           collect (elt sequence (random (length sequence)))))

(defun mastermind--draw-without-replacement (sequence n)
  "Return N distinct elements drawn from SEQUENCE."
  (cl-loop with pool = (copy-sequence sequence)
           repeat n
           for index = (random (length pool))
           collect (draw-nth index pool)))

(cl-defun draw-pegs (&optional (n +number-of-pegs+) (allow-same-color-p t))
  "Return N pegs from `+peg-colors+'.
Duplicates are allowed when ALLOW-SAME-COLOR-P is non-nil."
  (draw-list (copy-tree +peg-colors+) n allow-same-color-p))

(defun count-whites (row fasit)
  "Return how many pegs in ROW occur somewhere in FASIT.
Each match is removed from FASIT, so a peg is counted once.
ROW and FASIT have already lost their black pegs."
  (cl-loop for peg in row
           for pos = (cl-position peg fasit :test #'equal)
           if pos
           do (setq fasit (remove-nth pos fasit))
           and sum 1))

(defun mastermind--unmatched (row fasit)
  "Return ROW and FASIT without pegs that match in place."
  (cl-loop for peg in row
           for secret in fasit
           unless (equal peg secret)
           collect peg into remaining
           and collect secret into secrets
           finally return (list remaining secrets)))

(defun check-peg-row (row fasit)
  "Return (BLACKS WHITES) for ROW compared with FASIT."
  (let ((n (length row)))
    (cl-destructuring-bind (row* fasit*) (mastermind--unmatched row fasit)
      (list (- n (length row*))
            (count-whites row* fasit*)))))

(defun mastermind--read-peg-names ()
  "Read one symbol name per peg from the current line."
  (cl-loop repeat +number-of-pegs+
           collect (symbol-name (read (current-buffer)))))

(defun read-pegs ()
  "Return the color pairs on the current line."
  (save-excursion
    (move-beginning-of-line 1)
    (mapcar #'peg-char->color (mastermind--read-peg-names))))

(defun insert-judgement (judgement)
  "Insert JUDGEMENT, a list (BLACKS WHITES), after the pegs."
  (move-beginning-of-line 1)
  (forward-sexp +number-of-pegs+)
  (kill-line 1)
  (insert (format "  %d %d" (car judgement) (cadr judgement))))

(defun mm-solution-found-p (judgement)
  "Return non-nil when JUDGEMENT places every peg."
  (= +number-of-pegs+ (car judgement)))

(defun judge-peg-row ()
  "Score the pegs on the current line."
  (interactive)
  (if *current-fasit*
      (mastermind--judge (read-pegs))
    (message "Error! no current fasit is available")))

(defun mastermind--judge (row)
  "Score ROW against `*current-fasit*' and insert the result."
  (let ((judgment (check-peg-row row *current-fasit*)))
    (insert-judgement judgment)
    (when (mm-solution-found-p judgment)
      (insert mastermind-solved-text))))

(defun mastermind-buffer ()
  "Return the Mastermind buffer, creating it if needed."
  (get-buffer-create "*Mastermind*"))

(defun mm-clear-board ()
  "Delete the whole Mastermind board."
  (kill-region (point-min) (point-max)))

(defun mm-submit-row ()
  "Score the current row and start the next one."
  (interactive)
  (judge-peg-row)
  (newline))

(defun mastermind--duplicate-sentence (allow-same-color-p)
  "Return the sentence that says whether duplicates are allowed."
  (format "In this game, the solution %s duplicate colors."
          (if allow-same-color-p "contains" "does not contain")))

(defun mm-insert-instructions (allow-same-color-p)
  "Insert the rules for a game that may allow duplicate colors."
  (insert (format "Play Mastermind. Insert %d pegs from the following colors:\n"
                  +number-of-pegs+))
  (insert-all-pegs)
  (newline)
  (insert (concat "Type the letter in the peg symbol to insert a peg. "
                  "Press Enter to view the result. "
                  "The number of correct placed pegs is followed by "
                  "the number of present, though incorrect placed, pegs. "))
  (insert (mastermind--duplicate-sentence allow-same-color-p))
  (newline)
  (insert "\n"))

(defun mastermind--prefix ()
  "Return the numeric prefix argument, or nil."
  (when (integerp current-prefix-arg)
    current-prefix-arg))

(defun mastermind--use-prefix (prefix)
  "Set the peg count from a non-zero PREFIX."
  (when (and prefix (not (zerop prefix)))
    (setq +number-of-pegs+ (abs prefix))))

(cl-defun mm-new (&optional (force-new-game-p nil) (show-instructions-p t))
  "Start a game in the current buffer.
FORCE-NEW-GAME-P skips the quit question.  A positive prefix sets
the peg count.  A negative prefix also allows duplicate colors."
  (interactive)
  (when (or force-new-game-p
            (yes-or-no-p "Do you want to quit this game? "))
    (let* ((prefix (mastermind--prefix))
           (allow-same-color-p (and prefix (cl-minusp prefix))))
      (mastermind--use-prefix prefix)
      (mm-clear-board)
      (when show-instructions-p
        (mm-insert-instructions allow-same-color-p))
      (setq *current-fasit*
            (draw-pegs +number-of-pegs+ allow-same-color-p)))))

(defun mm-quit ()
  "Kill the Mastermind buffer."
  (interactive)
  (kill-buffer (mastermind-buffer)))

(defun char->color (color-char)
  "Return the color keyword for COLOR-CHAR."
  (car (cl-find color-char +peg-colors+ :key #'cadr)))

(cl-defun insert-peg (color-char &optional (color (char->color color-char)))
  "Insert a peg for COLOR-CHAR, colored with COLOR."
  (insert (propertize (char-to-string color-char)
                      'face (list :foreground (invert-color color)
                                  :background (mastermind--color-name color)
                                  :box "black")))
  (insert " "))

(defun insert-all-pegs (&optional colors)
  "Insert every peg in COLORS, which defaults to `+peg-colors+'."
  (dolist (entry (or colors +peg-colors+))
    (insert-peg (cadr entry) (car entry))))

(defun rgb-complement (rgb-color)
  "Return the foreground complement used for a peg.
RGB-COLOR is accepted and ignored.  The result is three 16-bit
white components."
  (ignore rgb-color)
  '(65535 65535 65535))

(defun invert-color (color)
  "Return the foreground complement of COLOR."
  (rgb-complement color))

(defun mastermind--color-name (color)
  "Return the color name of keyword COLOR, in upper case."
  (if (keywordp color)
      (upcase (substring (symbol-name color) 1))
    color))

(defun mastermind-insert-current-peg ()
  "Insert the peg bound to this key."
  (interactive)
  (insert-peg last-command-event))

(defun mastermind--bind-pegs (map)
  "Bind each color character in MAP to `mastermind-insert-current-peg'."
  (dolist (entry +peg-colors+)
    (define-key map (char-to-string (cadr entry))
                #'mastermind-insert-current-peg))
  map)

(defun mastermind-mode-map ()
  "Return a keymap for `mastermind-mode'."
  (let ((map (make-keymap)))
    (suppress-keymap map)
    (mastermind--bind-pegs map)
    (define-key map "?" 'mastermind-help)
    (define-key map "h" 'mastermind-help)
    (define-key map "n" 'mm-new)
    (define-key map "q" 'mm-quit)
    (define-key map [return] 'mm-submit-row)
    (define-key map [backspace] 'backward-kill-sexp)
    (define-key map [delete] 'kill-sexp)
    map))

(defvar mastermind-mode-map (mastermind-mode-map)
  "Keymap containing Mastermind commands.")

(define-derived-mode mastermind-mode text-mode "MM"
  "Play Mastermind in the current buffer.
\\{mastermind-mode-map}")

(defun mastermind ()
  "Start a new Mastermind game.
A positive prefix sets the number of pegs.  A negative prefix
also allows duplicate colors."
  (interactive)
  (switch-to-buffer (mastermind-buffer))
  (mastermind-mode)
  (mm-new t))

(provide 'mastermind)

;;; mastermind.el ends here
