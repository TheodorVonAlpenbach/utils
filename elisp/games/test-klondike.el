;;; test-klondike.el --- Klondike solitaire -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'ert)
(require 'klondike)

(defun klondike-test-cards (state)
  "Return every card in STATE, without the hand's turn marker."
  (cl-remove nil (append (apply #'append (klondike-hidden state))
                         (apply #'append (klondike-visible state))
                         (klondike-hand state))))

(ert-deftest test-klondike-legal-visible-p ()
  "A card sits on the next higher rank of the opposite color."
  (should (klondike-legal-visible-p 1 15))
  (should-not (klondike-legal-visible-p 1 16))
  (should (klondike-legal-visible-p 1 28))
  (should-not (klondike-legal-visible-p 1 41))
  (should (klondike-legal-visible-p 12 nil))
  (should-not (klondike-legal-visible-p 0 nil)))

(ert-deftest test-klondike-legal-out-p ()
  "Foundations accept an ace, then the next card of that suit."
  (should (klondike-legal-out-p 0 -1))
  (should-not (klondike-legal-out-p 1 -1))
  (should (klondike-legal-out-p 1 0))
  (should-not (klondike-legal-out-p 14 0)))

(ert-deftest test-klondike-parse-column ()
  "Columns are letters a-g or digits 0-6."
  (should (equal (klondike-parse-column "a") 0))
  (should (equal (klondike-parse-column "A") 0))
  (should (equal (klondike-parse-column "0") 0))
  (should (equal (klondike-parse-column "b") 1))
  (should (equal (klondike-parse-column "g") 6))
  (should (equal (klondike-parse-column "6") 6))
  (should (equal (klondike-parse-column "7")
                 "Illegal column descriptor")))

(ert-deftest test-klondike-deal-and-hand ()
  "A deal uses each card once, and the hand rotates as a ring."
  (let ((state (klondike-init)))
    (should (equal (mapcar #'length (klondike-hidden state))
                   '(0 1 2 3 4 5 6)))
    (should (equal (mapcar #'length (klondike-visible state))
                   '(1 1 1 1 1 1 1)))
    (should (equal (klondike-out state) '(-1 -2 -3 -4)))
    (should (equal (last (klondike-hand state)) '(nil)))
    (should (= (length (klondike-hand state)) 25))
    (should (equal (sort (klondike-test-cards state) #'<)
                   (number-sequence 0 51))))
  (let ((*klondike-state* (list nil nil nil '(1 2 nil))))
    (klondike-rotate-hand)
    (should (equal (klondike-hand *klondike-state*) '(2 nil 1)))
    (klondike-rotate-hand -1)
    (should (equal (klondike-hand *klondike-state*) '(1 2 nil)))
    (should (equal (klondike-format-hand '(nil)) "Empty"))
    (should (equal (klondike-format-hand '(nil 1)) "Turn hand!"))))

(ert-deftest test-klondike-moves-and-display ()
  "Tableau moves, foundations, and the display keep the old rules."
  (should (equal (substring-no-properties
                  (klondike-format-visible '((5 7) (1))))
                 " 8♠ 2♠\n 6♠   "))
  (let ((*klondike-state*
         (list (list '(8) nil nil nil nil nil nil)
               (list '(1) '(15) nil nil nil nil nil)
               (list -1 -2 -3 -4)
               '(0 nil))))
    (klondike-move-visible 1 1)
    (should (equal (klondike-visible *klondike-state*)
                   '((8) (1 15) nil nil nil nil nil)))
    (klondike-move-hand)
    (should (equal (klondike-out *klondike-state*) '(0 -2 -3 -4)))
    (should (equal (klondike-hand *klondike-state*) '(nil)))
    (should-not (klondike-move-visible 15 0))
    (should (equal (car (klondike-visible *klondike-state*)) '(8)))))

(ert-deftest test-klondike-mode ()
  "Klondike mode derives from text mode without loading Evil."
  (with-temp-buffer
    (klondike-mode)
    (should (eq major-mode 'klondike-mode))
    (should (derived-mode-p 'text-mode))))

(provide 'test-klondike)

;;; test-klondike.el ends here
