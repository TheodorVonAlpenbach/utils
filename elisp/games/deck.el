;;; deck.el --- Shuffled playing-card deck -*- lexical-binding: t; -*-

;;; Commentary:

;; `deck-shuffle' returns a fresh permutation of the cards 0 through
;; 51.  The order comes from `randomize'.  The solitaire face is the
;; height used by card buffers.

;;; Code:

(require 'mb-sequences)

(defun deck-shuffle ()
  "Return cards 0 through 51 in random order."
  (randomize (number-sequence 0 51)))

(defface solitaire
  '((t :height 3.0))
  "Basic face for solitaire buffers."
  :group 'basic-faces)

(provide 'deck)

;;; deck.el ends here
