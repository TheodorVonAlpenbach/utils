;;; test-oll.el --- OLL shorthand for rubikcube TeX -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'oll)

(defconst test-oll-directory
  (file-name-directory load-file-name))

(defun test-oll-csv ()
  "Return the algorithm CSV beside this test."
  (expand-file-name "oll_algorithms.csv" test-oll-directory))

(ert-deftest test-oll-expand-corners ()
  "Relevant corners fill the unyellow positions, anti-clockwise."
  (should (equal (oll-expand-corners '(3 4 5 6 9) '(r l)) '(r u u l)))
  (should (equal (oll-expand-corners '(5 9) '(r r r)) '(r r u r)))
  (should (equal (oll-expand-corners '(2 3 4 5 6 8 9) '(r l))
                 '(r u u l)))
  (let ((roc (list 'r 'l)))
    (oll-expand-corners '(3 4 5 6 9) roc)
    (should (equal roc '(r l))))
  (should-error (oll-expand-corners '(5 9) '(r r)) :type 'user-error))

(ert-deftest test-oll-ufs ()
  "Each upper face is yellow or not."
  (should (oll-uf-p 2 '(1 2 3)))
  (should-not (oll-uf-p 4 '(1 2 3)))
  (should (equal (oll-ufs '(2 3 5 6 7))
                 '(nil t t nil t t t nil nil)))
  (should (equal (oll-ufs '(5 9))
                 '(nil nil nil nil t nil nil nil t)))
  (should (equal (oll-ufs '(2 3 4 5 6 8 9))
                 '(nil t t t t t nil t t))))

(ert-deftest test-oll-sides ()
  "Side triplets follow the corner letters and the yellow edges."
  (should (equal (oll-sides '(5 9) '(r r r))
                 '((Y Y X) (Y Y X) (X Y X) (Y Y X))))
  (should (equal (oll-sides '(2 3 4 5 6 8 9) '(r l))
                 '((Y X X) (X X X) (X X Y) (X X X)))))

(ert-deftest test-oll-tex ()
  "A shorthand becomes faces, corners, and one cube picture."
  (should (equal (oll-parse "59 rrr") '((5 9) (r r r))))
  (should (equal (oll-parse "23567 rl") '((2 3 5 6 7) (r l))))
  (should (equal (oll-parse "13579") '((1 3 5 7 9) nil)))
  (should (equal (oll-tex "59 rrr")
                 "\\ShowCube{1cm}{0.3}{
  \\RubikFaceUp{X}{X}{Y}{X}{Y}{X}{X}{X}{X}
  \\RubikFaceFront{Y}{Y}{X}{X}{X}{X}{X}{X}{X}
  \\RubikFaceRight{Y}{Y}{X}{X}{X}{X}{X}{X}{X}
  \\RubikFaceBack{X}{Y}{X}{X}{X}{X}{X}{X}{X}
  \\RubikFaceLeft{Y}{Y}{X}{X}{X}{X}{X}{X}{X}
  \\DrawRubikFaceUpSide
}")))

(ert-deftest test-oll-table ()
  "G in a cell is the left-right mirror of the other algorithm."
  (let ((algorithm "F (U R U' R'2) F' (R U R) U' R'"))
    (should (equal (oll-algorithm-cell algorithm "G") algorithm))
    (should (equal (oll-algorithm-cell "G" algorithm)
                   "F' (U' L' U L2) F (L' U' L') U L"))
    (should (equal (oll-algorithm-cell "NA" algorithm) "NA")))
  (let ((table (oll-table
                '("Gun; 1456 lll; F (U R U' R'2) F' (R U R) U' R'; G; Kite"))))
    (should (string-prefix-p "\\begin{tabular}{c l l l l}\n" table))
    (should (string-suffix-p "\n\\end{tabular}" table))
    (should (string-search
             (concat " & Gun\n & "
                     "F (U R U' R'2) F' (R U R) U' R'\n & "
                     "F' (U' L' U L2) F (L' U' L') U L\n & Kite")
             table))))

(ert-deftest test-oll-document ()
  "The CSV beside this library still groups algorithms into sections."
  (let ((sections (parse-oll-csv (test-oll-csv)))
        (doc (oll-doc (test-oll-csv))))
    (should (= (length sections) 7))
    (should (null (car sections)))
    (should (string-prefix-p "Blank;" (car (cadr sections))))
    (should (cl-find "Gun;" (nth 3 sections) :test #'string-prefix-p))
    (should (file-exists-p (oll-csv-file)))
    (should (string-prefix-p
             "\\begin{document}\n\n\n\\begin{tabular}"
             doc))
    (should (string-suffix-p "\\end{document}\n" doc))))

(provide 'test-oll)

;;; test-oll.el ends here
