;;; test-cube-utils.el --- Rubik move notation -*- lexical-binding: t; -*-

(require 'ert)
(require 'cube-utils)

(ert-deftest test-cube-revert ()
  "Reverting toggles wide markers and reverses a sequence."
  (should (equal (mapcar #'cube-revert-symbol '(U Uw U2 Uw2))
                 '(Uw U Uw2 U2)))
  (should (equal (cube-revert '((R U Uw Rw U2) (U R Uw Rw U2)))
                 '((Uw2 R U Rw Uw) (Uw2 R U Uw Rw)))))

(ert-deftest test-cube-fliplr ()
  "A left-right mirror swaps l and r and toggles wide markers."
  (should (equal (mapcar #'cube-fliplr-symbol '(l rw L2 Rw2 M U Uw))
                 '(rw l Rw2 L2 M Uw U)))
  (should (equal (symbol-name 'l) "l"))
  (should (equal (cube-fliplr '((r U2) 2)) '((lw Uw2) 2)))
  (should-error (cube-fliplr-symbol 'E) :type 'user-error))

(ert-deftest test-cube-rotate ()
  "A quarter turn keeps a 2 or w suffix."
  (should (equal (cube-rotate-symbol 'F) 'L))
  (should (equal (cube-rotate-symbol 'R2) 'F2))
  (should (equal (cube-rotate-symbol 'Mw) 'sw))
  (should (equal (cube-rotate-symbol 'U2) 'U2))
  (should (equal (cube-rotate-symbol 'F 2) 'B))
  (should (equal (cube-rotate-symbol 'U 1 :x) 'F)))

(ert-deftest test-cube-algorithm-text ()
  "Primes, repeats, and a mirrored algorithm keep their spelling."
  (should (equal (cube-parse-algorithm "l' U' l (L' U' L U) l' U l")
                 '(lw Uw l (Lw Uw L U) lw U l)))
  (should (equal (cube-parse-algorithm "(r U2 R' U') (R U' r')")
                 '((r U2 Rw Uw) (R Uw rw))))
  (should (equal (cube-sexp-to-string '((R U Rw Uw) 2))
                 "(R U R' U')2"))
  (should (equal (cube-with-algorithm #'cube-fliplr
                                      "(r U2 R' U') (R U' r')")
                 "(l' U'2 L U) (L' U l)")))

(provide 'test-cube-utils)

;;; test-cube-utils.el ends here
