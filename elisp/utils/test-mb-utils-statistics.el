;;; test-mb-utils-statistics.el --- Tests for mb-utils-statistics -*- lexical-binding: t; -*-

(require 'ert)
(require 'mb-utils-statistics)

(ert-deftest mb-utils-statistics-average ()
  "Test of `average'."
  (should (equal (average (list 1 2 3)) 2.0))
  (should (equal (average (list 1 2 3) :key #'1+) 3.0)))

(ert-deftest mb-utils-statistics-median ()
  "Test of `median'."
  (should (equal (median (list 3 1 2)) 2.0))
  (should (equal (median (list 1 2 3 4)) 2.5))
  (should (equal (median (list 4 1 3) :key #'1+) 4.0))
  (should (equal (median (list 7)) 7.0)))

(ert-deftest mb-utils-statistics-mode ()
  "Test of `mode'."
  (should (equal (mode (list 1 2 2 3)) '(2)))
  (should (equal (mode (list 1 1 2 2 3)) '(1 2)))
  (should (equal (mode (list 1 2 3)) '(1 2 3))))

(ert-deftest mb-utils-statistics-variance ()
  "Test of `variance'."
  (should (equal (variance (list 2 4 4 4 5 5 7 9)) 4.0))
  (should (equal (variance (list 5 5 5)) 0.0)))

(ert-deftest mb-utils-statistics-standard-deviation ()
  "Test of `standard-deviation'."
  (should (equal (standard-deviation (list 2 4 4 4 5 5 7 9)) 2.0))
  (should (equal (standard-deviation (list 5 5 5)) 0.0)))

(ert-deftest mb-utils-statistics-range ()
  "Test of `range'."
  (should (equal (range (list 4 1 3 9 2)) 8))
  (should (equal (range (list 4 1 3) :key #'1+) 3)))

(provide 'test-mb-utils-statistics)

;;; test-mb-utils-statistics.el ends here
