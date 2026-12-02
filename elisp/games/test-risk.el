;;; test-risk.el --- Risk battle rolls -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'risk)

(defun test-risk-face-p (face)
  "Return non-nil when FACE is a plain die face."
  (<= 0 face 5))

(defun test-risk-descending-p (dice)
  "Return non-nil when DICE is ordered highest first."
  (cl-loop for (a b) on dice
           while b
           always (>= a b)))

(defun test-risk-rolls (n)
  "Return every equally likely roll of N plain dice."
  (if (zerop n)
      '(())
    (cl-loop for face from 0 to 5
             nconc (cl-loop for rest in (test-risk-rolls (1- n))
                            collect (cons face rest)))))

(defun test-risk-total-losses (blacks reds)
  "Return total (BLACKS-LOST REDS-LOST) over every dice outcome."
  (cl-loop for black in (test-risk-rolls blacks)
           with blacks-lost = 0
           with reds-lost = 0
           do (cl-loop for red in (test-risk-rolls reds)
                       for (lost-black lost-red) =
                       (risk-losses (sort (copy-sequence black) #'>)
                                    (sort (copy-sequence red) #'>))
                       do (setq blacks-lost (+ blacks-lost lost-black))
                       do (setq reds-lost (+ reds-lost lost-red)))
           finally return (list blacks-lost reds-lost)))

(ert-deftest test-risk-losses ()
  "The higher face wins, a tie goes to red, and extra dice wait."
  (should (equal (risk-losses '(6) '(1)) '(0 1)))
  (should (equal (risk-losses '(1) '(6)) '(1 0)))
  (should (equal (risk-losses '(4) '(4)) '(1 0)))
  (should (equal (risk-losses '(6 6) '(6 5)) '(1 1)))
  (should (equal (risk-losses '(3 2 1) '(4 0)) '(1 1))))

(ert-deftest test-risk-odds ()
  "One die and three-against-two have exact loss totals."
  (should (equal (test-risk-total-losses 1 1) '(21 15)))
  (should (equal (test-risk-total-losses 3 2) '(7161 8391))))

(ert-deftest test-risk-roll ()
  "A roll is sorted, stays in range, and reports the dice it used."
  (let ((dice (roll-dices 3)))
    (should (= (length dice) 3))
    (should (cl-every #'test-risk-face-p dice))
    (should (test-risk-descending-p dice)))
  (should (<= 1 (roll-dice 1) 6))
  (let ((result (risk-roll-loss 3 2)))
    (should (= (length result) 4))
    (cl-destructuring-bind (blacks-lost reds-lost black-dice red-dice) result
      (should (= (+ blacks-lost reds-lost) 2))
      (should (= (length black-dice) 3))
      (should (= (length red-dice) 2))
      (should (equal (risk-losses black-dice red-dice)
                     (list blacks-lost reds-lost)))))
  (let ((prediction (risk-roll-loss-prediction 1 1 20)))
    (should (= (length prediction) 2))
    (should (< (abs (- (apply #'+ prediction) 1)) 1e-6))))

(ert-deftest test-risk-simulate ()
  "A battle ends when one side is eliminated."
  (cl-destructuring-bind (blacks reds losses) (risk-simulate 4 3)
    (should (or (and (cl-plusp blacks) (zerop reds))
                (and (zerop blacks) (cl-plusp reds))))
    (should (= (+ blacks (apply #'+ (mapcar #'car losses))) 4))
    (should (= (+ reds (apply #'+ (mapcar #'cadr losses))) 3))
    (dolist (loss losses)
      (should (<= (length (nth 2 loss)) 3))
      (should (<= (length (nth 3 loss)) 2)))))

(provide 'test-risk)

;;; test-risk.el ends here
