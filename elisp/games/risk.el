;;; risk.el --- Risk battle rolls -*- lexical-binding: t; -*-

;;; Commentary:

;; Black is the attacker and rolls up to three dice.  Red is the
;; defender and rolls up to two.  Faces are compared from the
;; highest, and a tie is a red win.  A plain roll is 0 through 5,
;; which orders the same way as faces 1 through 6.

;;; Code:

(require 'cl-lib)

(defun roll-dice (&optional base)
  "Return one die face.
Without BASE the face is 0 through 5.  With BASE it is BASE
through BASE plus 5."
  (if base
      (+ base (random 6))
    (random 6)))

(defun roll-dices-no-sort (n)
  "Return N unsorted die faces."
  (cl-loop repeat n collect (roll-dice)))

(defun roll-dices (n)
  "Return N die faces, highest first."
  (sort (roll-dices-no-sort n) #'>))

(defun risk-losses (black-dice red-dice)
  "Return (BLACKS-LOST REDS-LOST) for dice ordered highest first.
Comparison stops at the shorter list.  A tie is a red win."
  (let ((wins (cl-mapcar #'> black-dice red-dice)))
    (list (cl-count nil wins) (cl-count t wins))))

(defun risk-roll-loss (blacks reds)
  "Roll BLACKS and REDS dice and return the losses.
The result is (BLACKS-LOST REDS-LOST BLACK-DICE RED-DICE)."
  (let ((black-dice (roll-dices blacks))
        (red-dice (roll-dices reds)))
    (append (risk-losses black-dice red-dice)
            (list black-dice red-dice))))

(defun risk--average (numbers)
  "Return the mean of NUMBERS as a float."
  (/ (apply #'+ numbers) (float (length numbers))))

(defun risk--averages (rows)
  "Return the mean of each column in ROWS."
  (mapcar #'risk--average (apply #'cl-mapcar #'list rows)))

(defun risk-roll-loss-prediction (blacks reds &optional n)
  "Return average losses over N rolls of BLACKS and REDS dice.
N defaults to 100000.  The result is (BLACKS-LOST REDS-LOST)."
  (risk--averages
   (cl-loop repeat (or n 100000)
            collect (cl-subseq (risk-roll-loss blacks reds) 0 2))))

(defun risk-simulate (blacks reds)
  "Fight until one side is eliminated.
Return (BLACKS-LEFT REDS-LEFT LOSSES).  Each roll uses at most
three black dice and two red dice."
  (cl-loop while (and (cl-plusp blacks) (cl-plusp reds))
           for loss = (risk-roll-loss (min blacks 3) (min reds 2))
           for (blacks-lost reds-lost) = loss
           collect loss into losses
           do (cl-decf blacks blacks-lost)
           do (cl-decf reds reds-lost)
           finally return (list blacks reds losses)))

(defun risk--black-win-p (outcome)
  "Return non-nil when OUTCOME leaves black with more armies."
  (> (car outcome) (cadr outcome)))

(defun risk-simulate-prediction (blacks reds &optional n)
  "Simulate N battles and return (BLACK-WIN-RATE REMAINING-BLACKS).
N defaults to 10000.  REMAINING-BLACKS is the average black army
left in the battles black wins."
  (let* ((results (cl-loop repeat (or n 10000)
                           collect (cl-subseq
                                    (risk-simulate blacks reds) 0 2)))
         (wins (cl-remove-if-not #'risk--black-win-p results)))
    (list (/ (length wins) (float (or n 10000)))
          (risk--average (mapcar #'car wins)))))

(defun risk-simulate-prediction-table (blacks reds &optional n)
  "Predict every battle with up to BLACKS and REDS armies.
Black counts vary slowest.  N defaults to 1000 simulations each."
  (let ((n (or n 1000)))
    (cl-loop for black from 1 to blacks
             nconc (cl-loop for red from 1 to reds
                            collect (risk-simulate-prediction black red n)))))

(provide 'risk)

;;; risk.el ends here
