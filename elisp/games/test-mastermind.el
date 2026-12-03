;;; test-mastermind.el --- Mastermind scoring -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'mastermind)

(defun test-mastermind-names (items)
  "Return ITEMS as sorted symbol names."
  (cl-sort (mapcar #'symbol-name items) #'string<))

(ert-deftest test-mastermind-score ()
  "Black pegs take their place, and each secret peg is used once."
  (should (equal (count-whites '(2 1 3 4) '(1 5 1 2)) 2))
  (should (equal (count-whites '(1) '(2)) 0))
  (should (equal (check-peg-row '(2 1 3 4) '(0 5 1 3)) '(0 2)))
  (should (equal (check-peg-row '(1 2 3 4) '(1 4 2 3)) '(1 3)))
  (should (equal (check-peg-row '(1 1 2) '(1 2 1)) '(1 2)))
  (should (equal (check-peg-row '(1 1) '(1 2)) '(1 0)))
  (should (equal (check-peg-row '(2 2) '(2 2)) '(2 0)))
  (let ((secret '(1 5 1 2)))
    (should (equal (count-whites '(2) secret) 1))
    (should (equal secret '(1 5 1 2)))))

(ert-deftest test-mastermind-pegs ()
  "Letters select colors, and a draw without replacement is a peg."
  (should (equal (peg-char->color "r") '(:red ?r)))
  (should (equal (peg-char->color ?b) '(:black ?b)))
  (should (eq (char->color ?y) :yellow))
  (should (equal (mastermind--color-name :limegreen) "LIMEGREEN"))
  (should (equal (invert-color :red) '(65535 65535 65535)))
  (let* ((source '(a b c))
         (drawn (draw-list source 3)))
    (should (equal source '(a b c)))
    (should (equal (test-mastermind-names drawn) '("a" "b" "c"))))
  (let ((drawn (draw-list '(a b c) 5 t)))
    (should (= (length drawn) 5))
    (should (cl-loop for item in drawn always (memq item '(a b c)))))
  (should (keywordp (car (car (draw-pegs 4 nil))))))

(ert-deftest test-mastermind-judge ()
  "A solved line is scored and congratulated."
  (with-temp-buffer
    (insert "r y")
    (let ((+number-of-pegs+ 2))
      (insert-judgement '(1 0))
      (should (equal (buffer-string) "r y  1 0"))))
  (with-temp-buffer
    (insert "r y g c")
    (goto-char (point-min))
    (let ((*current-fasit* '((:red ?r) (:yellow ?y)
                             (:limegreen ?g) (:blue ?c)))
          (+number-of-pegs+ 4))
      (judge-peg-row)
      (should (string-prefix-p "r y g c  4 0" (buffer-string)))
      (should (string-search "Congratulations" (buffer-string)))
      (should (mm-solution-found-p '(4 0)))
      (should-not (mm-solution-found-p '(3 1))))))

(ert-deftest test-mastermind-mode ()
  "The mode binds color letters and derives from text mode."
  (with-temp-buffer
    (mastermind-mode)
    (should (eq major-mode 'mastermind-mode))
    (should (eq (key-binding "r") 'mastermind-insert-current-peg))
    (should (eq (key-binding [delete]) 'kill-sexp))
    (let ((last-command-event ?r))
      (mastermind-insert-current-peg))
    (should (string-prefix-p "r " (buffer-string)))))

(provide 'test-mastermind)

;;; test-mastermind.el ends here
