;;; test-deck.el --- Shuffled deck -*- lexical-binding: t; -*-

(require 'ert)
(require 'deck)

(ert-deftest test-deck-shuffle ()
  "A shuffle is a fresh permutation of cards 0 through 51."
  (let ((deck (deck-shuffle)))
    (should (equal (sort (copy-sequence deck) #'<)
                   (number-sequence 0 51)))
    (setcar deck -1)
    (should (equal (sort (deck-shuffle) #'<)
                   (number-sequence 0 51)))))

(ert-deftest test-deck-solitaire-face ()
  "The solitaire face keeps its relative height."
  (should (facep 'solitaire))
  (should (equal (face-attribute 'solitaire :height) 3.0)))

(provide 'test-deck)

;;; test-deck.el ends here
