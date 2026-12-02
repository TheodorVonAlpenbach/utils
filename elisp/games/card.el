;;; card.el --- Playing-card numbers -*- lexical-binding: t; -*-

;;; Commentary:

;; A card is an integer from 0 through 51.  The rank is the remainder
;; modulo 13 and the suit is the quotient, in the order spades,
;; hearts, diamonds, and clubs.  Ten is the symbol T.  Letters b
;; through i are the old shorthand for ranks 2 through 9.  A negative
;; number is an empty foundation of that suit.

;;; Code:

(require 'cl-lib)

(defconst +card-values+
  (append (cons 'A (number-sequence 2 9)) '(T J Q K))
  "Ranks in card order.  Ten is the symbol T.")

(defconst +card-colors+
  (list (propertize "♠" 'font-lock-face '(:foreground "black" :height 3.0))
        (propertize "♥" 'font-lock-face '(:foreground "red" :height 3.0))
        (propertize "♦" 'font-lock-face '(:foreground "red" :height 3.0))
        (propertize "♣" 'font-lock-face '(:foreground "black" :height 3.0)))
  "Suit glyphs in card order: spades, hearts, diamonds, clubs.")

(defun card-format (n &optional pos)
  "Return a two-character display of card N.
A negative N is an empty foundation.  NIL is two spaces.  POS is
accepted for existing callers and ignored."
  (ignore pos)
  (cond
   ((null n)
    (propertize "  " 'font-lock-face '(:height 3.0)))
   ((cl-minusp n)
    (concat (propertize " " 'font-lock-face '(:height 3.0))
            (nth (1- (- n)) +card-colors+)))
   (t
    (concat (propertize (format "%S" (nth (mod n 13) +card-values+))
                        'font-lock-face '(:height 3.0))
            (nth (/ n 13) +card-colors+)))))

(defun card-value (n)
  "Return the rank index of card N."
  (mod n 13))

(defun card-color (n)
  "Return the suit index of card N."
  (/ n 13))

(defun card-red-p (n)
  "Return non-nil when card N is a heart or a diamond."
  (< 0 (card-color n) 3))

(defun card-black-p (n)
  "Return non-nil when card N is a spade or a club."
  (not (card-red-p n)))

(defun card-ace-p (n)
  "Return non-nil when card N is an ace."
  (zerop (card-value n)))

(defun card-king-p (n)
  "Return non-nil when card N is a king."
  (= (card-value n) 12))

(defun card-parse-value (char)
  "Return the rank index of character CHAR.
Letters B through I are the shorthand for ranks 2 through 9."
  (let ((upcased (upcase char)))
    (if (<= ?B upcased ?I)
        (- upcased ?A)
      (cl-position (read (upcase (char-to-string char)))
                   +card-values+))))

(defun card--text (string-or-symbol)
  "Return STRING-OR-SYMBOL as an uppercase card string."
  (upcase (cond
           ((stringp string-or-symbol) string-or-symbol)
           ((symbolp string-or-symbol) (symbol-name string-or-symbol))
           (t (format "%S" string-or-symbol)))))

(defun card-parse (string-or-symbol &optional split-p)
  "Return the card number of STRING-OR-SYMBOL.
The text is a rank character plus a suit S, H, D, or C.  With
SPLIT-P, return (rank suit) instead of the card number."
  (let* ((text (card--text string-or-symbol))
         (rank (card-parse-value (aref text 0)))
         (suit (cl-position (read (substring text 1 2))
                            '(S H D C))))
    (if split-p
        (list rank suit)
      (+ (* 13 suit) rank))))

(provide 'card)

;;; card.el ends here
