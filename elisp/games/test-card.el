;;; test-card.el --- Playing cards -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'ert)
(require 'card)

(ert-deftest test-card-color ()
  "Suits repeat every thirteen cards."
  (should (equal (mapcar #'card-color (number-sequence 0 51))
                 (cl-loop for suit below 4
                          append (make-list 13 suit)))))

(ert-deftest test-card-value ()
  "Ranks repeat inside each suit."
  (should (equal (mapcar #'card-value (number-sequence 0 51))
                 (cl-loop repeat 4
                          append (number-sequence 0 12)))))

(ert-deftest test-card-red-p ()
  "Hearts and diamonds are red."
  (should (equal (mapcar #'card-red-p '(0 13 26 39))
                 '(nil t t nil))))

(ert-deftest test-card-black-p ()
  "Spades and clubs are black."
  (should (equal (mapcar #'card-black-p '(0 13 26 39))
                 '(t nil nil t))))

(ert-deftest test-card-ace-p ()
  "The first card of each suit is an ace."
  (should (equal (cl-loop for n from 0 to 51
                          when (card-ace-p n) collect n)
                 '(0 13 26 39))))

(ert-deftest test-card-king-p ()
  "The last card of each suit is a king."
  (should (equal (cl-loop for n from 0 to 51
                          when (card-king-p n) collect n)
                 '(12 25 38 51))))

(ert-deftest test-card-parse ()
  "Names, the b-i shorthand, and symbols parse to the same numbers."
  (should (equal +card-values+
                 '(A 2 3 4 5 6 7 8 9 T J Q K)))
  (should (equal (mapcar #'card-parse-value
                         '(?a ?b ?c ?i ?2 ?3 ?8 ?9 ?t ?j ?q ?k))
                 '(0 1 2 8 1 2 7 8 9 10 11 12)))
  (should (equal (mapcar #'card-parse '("ah" "2d" "ts" "kh" "as" "9c"))
                 '(13 27 9 25 0 47)))
  (should (equal (card-parse "ah" t) '(0 1)))
  (should (equal (card-parse 'kh) 25))
  (should (equal (card-parse "bh") (card-parse "2h")))
  (should (equal (card-parse "ih") (card-parse "9h"))))

(ert-deftest test-card-format ()
  "The display keeps rank, suit, and empty foundations."
  (should (equal (substring-no-properties (card-format nil)) "  "))
  (should (equal (substring-no-properties (card-format 0)) "A♠"))
  (should (equal (substring-no-properties (card-format 13)) "A♥"))
  (should (equal (substring-no-properties (card-format 51)) "K♣"))
  (should (equal (substring-no-properties (card-format -1)) " ♠"))
  (should (equal (substring-no-properties (card-format -4)) " ♣"))
  (should (equal (get-text-property 0 'font-lock-face (card-format 0))
                 '(:height 3.0)))
  (should (equal (get-text-property 1 'font-lock-face (card-format 13))
                 '(:foreground "red" :height 3.0)))
  (should (equal (card-format 0 1) (card-format 0))))

(provide 'test-card)

;;; test-card.el ends here
