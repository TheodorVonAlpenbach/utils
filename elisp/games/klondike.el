;;; klondike.el --- Klondike solitaire -*- lexical-binding: t; -*-

;;; Commentary:

;; A state is (hidden visible foundations hand).  Hidden and visible
;; each have seven columns.  Foundations start at -1 through -4.
;; The hand ends with nil, the turn marker.  Cards are the integers
;; from `card.el'.

;;; Code:

(require 'cl-lib)
(require 'face-remap)
(require 'card)
(require 'deck)

(defvar evil-normal-state-local-map)

(defvar *klondike-state* nil
  "The current Klondike state, or nil before the first game.")

(defconst +klondike-buffer+ "*Klondike*"
  "Buffer name of the Klondike game.")

(defun klondike-hidden (state)
  "Return the hidden columns of STATE."
  (nth 0 state))

(defun klondike-visible (state)
  "Return the visible columns of STATE."
  (nth 1 state))

(defun klondike-out (state)
  "Return the foundations of STATE."
  (nth 2 state))

(defun klondike-hand (state)
  "Return the hand of STATE."
  (nth 3 state))

(defun klondike--take (deck n)
  "Return N cards from the front of DECK."
  (cl-subseq deck 0 n))

(defun klondike--deal-hidden (deck)
  "Deal hidden columns of lengths 0 through 6 from DECK.
Return (columns . remaining)."
  (cl-loop for length from 0 to 6
           collect (klondike--take deck length) into columns
           do (setq deck (nthcdr length deck))
           finally return (cons columns deck)))

(defun klondike--deal-tops (deck)
  "Return seven face-up cards and the hand, including the turn marker."
  (list (mapcar #'list (klondike--take deck 7))
        (append (nthcdr 7 deck) (list nil))))

(defun klondike--deal (deck)
  "Deal DECK into a Klondike state."
  (let* ((hidden (klondike--deal-hidden deck))
         (tops (klondike--deal-tops (cdr hidden))))
    (list (car hidden) (car tops) (list -1 -2 -3 -4) (cadr tops))))

(defun klondike-init ()
  "Return a new shuffled Klondike state."
  (klondike--deal (deck-shuffle)))

(defun klondike-format-card (card)
  "Return CARD with a leading space."
  (concat (propertize " " 'font-lock-face '(:height 3.0))
          (card-format card)))

(defun klondike-format-out (out)
  "Return the foundation row OUT."
  (mapconcat #'klondike-format-card out ""))

(defun klondike--column-height (visible)
  "Return the longest column length in VISIBLE."
  (apply #'max (mapcar #'length visible)))

(defun klondike--pad-column (column height)
  "Return COLUMN bottom-first, padded with nil to HEIGHT."
  (reverse (append (make-list (- height (length column)) nil) column)))

(defun klondike--padded-columns (visible)
  "Return VISIBLE columns bottom-first and equally tall."
  (let ((height (klondike--column-height visible)))
    (cl-loop for column in visible
             collect (klondike--pad-column column height))))

(defun klondike--rows (columns)
  "Return COLUMNS transposed into rows."
  (and columns (apply #'cl-mapcar #'list columns)))

(defun klondike--format-row (row)
  "Return one tableau ROW."
  (mapconcat #'klondike-format-card row ""))

(defun klondike-format-visible (visible)
  "Return the tableau VISIBLE."
  (mapconcat #'klondike--format-row
             (klondike--rows (klondike--padded-columns visible))
             "\n"))

(defun klondike-format-hand (hand)
  "Return the hand display for HAND."
  (cond ((= (length hand) 1) "Empty")
        ((null (car hand)) "Turn hand!")
        (t (klondike-format-card (car hand)))))

(defun klondike--state-text (state)
  "Return the display text of STATE."
  (concat (klondike-format-out (klondike-out state)) "\n\n"
          (klondike-format-visible (klondike-visible state)) "\n\n"
          (klondike-format-hand (klondike-hand state)) "\n\n"))

(defun klondike-insert-state (&optional state)
  "Insert STATE, or the current game, at point."
  (insert (klondike--state-text (or state *klondike-state*))))

(defun klondike--rotate (list n)
  "Return LIST rotated left by N positions."
  (when list
    (let ((k (mod n (length list))))
      (append (nthcdr k list) (cl-subseq list 0 k)))))

(defun klondike--set-hand (state hand)
  "Set the hand of STATE to HAND."
  (setf (nth 3 state) hand))

(defun klondike-rotate-hand (&optional n state)
  "Rotate the hand of STATE left by N cards."
  (let ((state (or state *klondike-state*)))
    (klondike--set-hand state
                        (klondike--rotate (klondike-hand state) (or n 1)))))

(defun klondike-legal-out-p (n m)
  "Return non-nil when card N can sit on foundation card M.
A negative M is an empty foundation and accepts only an ace."
  (if (cl-minusp m)
      (card-ace-p n)
    (and (= (card-color n) (card-color m))
         (= n (1+ m)))))

(defun klondike--descending-p (n m)
  "Return non-nil when N is one rank below M."
  (zerop (mod (- m n 1) 13)))

(defun klondike-legal-visible-p (n m)
  "Return non-nil when card N can sit on tableau card M.
A nil M is an empty column and accepts only a king."
  (if m
      (and (not (eq (card-red-p n) (card-red-p m)))
           (klondike--descending-p n m))
    (card-king-p n)))

(defun klondike-push-card-out (n out)
  "Place card N on its foundation in OUT when the move is legal."
  (let ((index (card-color n)))
    (when (klondike-legal-out-p n (nth index out))
      (setf (nth index out) n))))

(defun klondike--bottom-card (cards)
  "Return the last card in CARDS."
  (car (last cards)))

(defun klondike-push-card-visible (cards index visible)
  "Place CARDS on column INDEX of VISIBLE when the bottom card fits."
  (when (klondike-legal-visible-p (klondike--bottom-card cards)
                                  (car (nth index visible)))
    (setf (nth index visible)
          (append cards (nth index visible)))))

(defun klondike--place-hand (card column state)
  "Place CARD on COLUMN, or on its foundation when COLUMN is nil."
  (if column
      (klondike-push-card-visible (list card) column
                                  (klondike-visible state))
    (klondike-push-card-out card (klondike-out state))))

(defun klondike-move-hand (&optional column state)
  "Move the top hand card to COLUMN, or to its foundation."
  (let* ((state (or state *klondike-state*))
         (card (car (klondike-hand state))))
    (cond ((null card) (message "Hand is empty!"))
          ((klondike--place-hand card column state) (pop (nth 3 state)))
          (t (message "Illegal move!")))))

(defun klondike-find-visible (n visible)
  "Return (COLUMN ROW) of card N in VISIBLE, or nil."
  (cl-loop for column in visible
           for index from 0
           for row = (cl-position n column)
           when row return (list index row)))

(defun klondike--pile (state column-index row)
  "Return the pile in COLUMN-INDEX of STATE down through ROW."
  (cl-subseq (nth column-index (klondike-visible state)) 0 (1+ row)))

(defun klondike--accept-foundation (column-index row state)
  "Move the top card of COLUMN-INDEX to its foundation when ROW is 0."
  (and (zerop row)
       (klondike-push-card-out
        (car (nth column-index (klondike-visible state)))
        (klondike-out state))))

(defun klondike--accept-pile (column-index row column state)
  "Move the pile at COLUMN-INDEX, ROW onto COLUMN or its foundation."
  (if column
      (klondike-push-card-visible
       (klondike--pile state column-index row)
       column (klondike-visible state))
    (klondike--accept-foundation column-index row state)))

(defun klondike--reveal (column-index state)
  "Turn one hidden card onto visible column COLUMN-INDEX."
  (let ((card (pop (nth column-index (klondike-hidden state)))))
    (when card
      (push card (nth column-index (klondike-visible state))))))

(defun klondike--drop-pile (column-index row state)
  "Remove the pile through ROW and reveal a card when that empties it."
  (let ((visible (klondike-visible state)))
    (setf (nth column-index visible)
          (nthcdr (1+ row) (nth column-index visible)))
    (unless (nth column-index visible)
      (klondike--reveal column-index state))))

(defun klondike--transfer (place column state)
  "Transfer the pile at PLACE onto COLUMN.  PLACE is (column row)."
  (cl-destructuring-bind (column-index row) place
    (when (klondike--accept-pile column-index row column state)
      (klondike--drop-pile column-index row state))))

(defun klondike-move-visible (n &optional column state)
  "Move card N onto COLUMN, or to its foundation when COLUMN is nil."
  (let* ((state (or state *klondike-state*))
         (place (klondike-find-visible n (klondike-visible state))))
    (if place
        (klondike--transfer place column state)
      (message "Card is not visible!"))))

(defun klondike-ui-refresh ()
  "Redraw the Klondike buffer."
  (interactive)
  (with-current-buffer +klondike-buffer+
    (erase-buffer)
    (klondike-insert-state)))

(defun klondike-ui-new ()
  "Deal a new game and draw it."
  (setq *klondike-state* (klondike-init))
  (klondike-ui-refresh))

(defun klondike-ui-restart ()
  "Deal again after confirmation."
  (interactive)
  (when (yes-or-no-p "Are you sure you want to quit this solitaire?")
    (klondike-ui-new)))

(defun klondike-ui-quit ()
  "Kill the game buffer after confirmation."
  (interactive)
  (when (yes-or-no-p "Are you sure you want to quit this solitaire?")
    (kill-buffer)))

(defun klondike-ui-hand-out ()
  "Move the hand card to its foundation and redraw."
  (interactive)
  (klondike-move-hand)
  (klondike-ui-refresh))

(defun klondike-ui-hand-out-visible ()
  "Move the hand card to a chosen column and redraw."
  (interactive)
  (let ((column (read-from-minibuffer "Move hand to visible column: ")))
    (klondike-move-hand (klondike-parse-column column)))
  (klondike-ui-refresh)
  (klondike-finished))

(defun klondike-ui-hand-next-card ()
  "Turn to the next hand card and redraw."
  (interactive)
  (klondike-rotate-hand 1)
  (klondike-ui-refresh))

(defun klondike-ui-hand-previous-card ()
  "Turn to the previous hand card and redraw."
  (interactive)
  (klondike-rotate-hand -1)
  (klondike-ui-refresh))

(defun klondike--column-letter (col)
  "Return the index of letter COL, or nil."
  (let ((letter (downcase col)))
    (when (string-match "\\`[a-g]\\'" letter)
      (- (aref letter 0) ?a))))

(defun klondike--column-digit (col)
  "Return the index of digit COL, or a warning."
  (if (string-match "\\`[0-6]\\'" col)
      (string-to-number col)
    (message "Illegal column descriptor")))

(defun klondike-parse-column (col)
  "Return the tableau index of COL, a letter a-g or a digit 0-6."
  (or (klondike--column-letter col)
      (klondike--column-digit col)))

(defun klondike-ui-move-visible-to-column ()
  "Move a named visible card to a chosen column and redraw."
  (interactive)
  (let ((card (read-from-minibuffer "Move visible card: "))
        (column (read-from-minibuffer "... to column: ")))
    (klondike-move-visible (card-parse card) (klondike-parse-column column)))
  (klondike-ui-refresh))

(defun klondike-finished (&optional out)
  "Announce a win when every foundation card in OUT is a king."
  (when (cl-every #'card-king-p
                  (or out (klondike-out *klondike-state*)))
    (message "Klondike accomplished, congratulations!")))

(defun klondike--move-top (column state)
  "Try to move COLUMN's top card to its foundation."
  (when (car column)
    (klondike-move-visible (car column) nil state)))

(defun klondike-push-visible-out (&optional state)
  "Move the leftmost legal top card to its foundation."
  (let ((state (or state *klondike-state*)))
    (cl-loop for column in (klondike-visible state)
             until (klondike--move-top column state))))

(defun klondike-ui-move-visible-out ()
  "Move one tableau card to a foundation and redraw."
  (interactive)
  (klondike-push-visible-out *klondike-state*)
  (klondike-ui-refresh)
  (klondike-finished))

(defun klondike--hand-map ()
  "Return the hand prefix keymap."
  (let ((map (make-sparse-keymap)))
    (define-key map "o" #'klondike-ui-hand-out)
    (define-key map "v" #'klondike-ui-hand-out-visible)
    (define-key map "n" #'klondike-ui-hand-next-card)
    (define-key map "p" #'klondike-ui-hand-previous-card)
    map))

(defun klondike--visible-map ()
  "Return the tableau prefix keymap."
  (let ((map (make-sparse-keymap)))
    (define-key map "o" #'klondike-ui-move-visible-out)
    (define-key map "v" #'klondike-ui-move-visible-to-column)
    map))

(defun klondike--define-keys ()
  "Bind Klondike commands when Evil's local normal map exists."
  (when (boundp 'evil-normal-state-local-map)
    (define-key evil-normal-state-local-map "n" #'klondike-ui-restart)
    (define-key evil-normal-state-local-map "q" #'klondike-ui-quit)
    (define-key evil-normal-state-local-map "r" #'klondike-ui-refresh)
    (define-key evil-normal-state-local-map "h" (klondike--hand-map))
    (define-key evil-normal-state-local-map "v" (klondike--visible-map))))

(define-derived-mode klondike-mode text-mode "Klondike"
  "Klondike mode, same as text mode, except return submits the response.
\\{klondike-mode-map}"
  (klondike--define-keys))

(defun klondike (&optional _unused)
  "Start a Klondike game."
  (interactive)
  (switch-to-buffer +klondike-buffer+)
  (setq buffer-face-mode-face
        '(:family "DejaVu Sans" :height 200 :width semi-condensed))
  (klondike-mode)
  (klondike-ui-new))

(provide 'klondike)

;;; klondike.el ends here
