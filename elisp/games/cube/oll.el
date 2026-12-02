;;; oll.el --- OLL shorthand for rubikcube TeX -*- lexical-binding: t; -*-

;;; Commentary:

;; Faces are numbered 1 to 9.  Corners are L or R when the yellow
;; sticker points left or right.  Only the relevant corners are
;; listed, always anti-clockwise.  A yellow corner is U.
;;
;;   D         C
;;    |7‾‾8‾‾9|
;;    |4  5  6|
;;    |1__2__3|
;;   A         B
;;
;; "Gun: 1456 lll" means faces 1, 4, 5, and 6 are yellow and corners
;; B, C, and D point left.  These functions take the face and corner
;; part, for example "1456 lll".  A table cell G is the left-right
;; mirror of the other algorithm.  The CSV sits beside this file.

;;; Code:

(require 'cl-lib)
(require 'cube-utils)

(defconst +oll-tex-direction+ '(6 7 8  3 4 5  0 1 2)
  "Indexes of the upper faces in rubikcube TeX order.")

(defconst +oll-corner-faces+ '(1 3 9 7)
  "Corner faces A, B, C, and D, anti-clockwise.")

(defun oll-expand-corners (uf roc)
  "Return all four corner orientations for yellow faces UF.
ROC lists the relevant corners.  A yellow corner is u.  ROC is
not modified."
  (let ((roc (copy-sequence roc)))
    (unless (oll--corners-match-p uf roc)
      (user-error "Malformed oll. UF: %S, ROC: %S" uf roc))
    (cl-loop for face in +oll-corner-faces+
             collect (if (member face uf) 'u (pop roc)))))

(defun oll--corners-match-p (uf roc)
  "Return non-nil when ROC has one letter per unyellow corner."
  (= (length (cl-set-difference +oll-corner-faces+ uf))
     (length roc)))

(defun oll-uf-p (i uf)
  "Return non-nil if upper face I is yellow in UF."
  (and (member i uf) t))

(defun oll-ufs (uf)
  "Map faces 1 through 9 to nil or t according to UF."
  (cl-loop for i from 1 to 9 collect (oll-uf-p i uf)))

(defun oll--reorder-faces (marks)
  "Return MARKS in rubikcube TeX order."
  (cl-loop for index in +oll-tex-direction+
           collect (nth index marks)))

(defun oll--color (yellow)
  "Return Y when YELLOW is non-nil, otherwise X."
  (if yellow 'Y 'X))

(defun oll-uf-xy-tex (uf)
  "Return UF as X and Y symbols in TeX order."
  (mapcar #'oll--color (oll--reorder-faces (oll-ufs uf))))

(defun oll-side (left middle right)
  "Return the side colors beside LEFT, MIDDLE, and RIGHT.
A corner is yellow when LEFT is r or RIGHT is l.  A yellow
middle sticker leaves the side center unyellow."
  (list (if (eq left 'r) 'Y 'X)
        (if middle 'X 'Y)
        (if (eq right 'l) 'Y 'X)))

(defun oll-sides (uf roc)
  "Return the front, right, back, and left color triplets."
  (let ((oc (oll-expand-corners uf roc))
        (xy (oll-ufs uf)))
    (list (oll-side (nth 0 oc) (nth 1 xy) (nth 1 oc))
          (oll-side (nth 1 oc) (nth 5 xy) (nth 2 oc))
          (oll-side (nth 2 oc) (nth 7 xy) (nth 3 oc))
          (oll-side (nth 3 oc) (nth 3 xy) (nth 0 oc)))))

(defun oll-embrace (color)
  "Return COLOR wrapped in TeX braces, such as \"{Y}\"."
  (format "{%S}" color))

(defun oll-face-tex (uf)
  "Return the upper-face TeX for UF."
  (concat "  \\RubikFaceUp"
          (mapconcat #'oll-embrace (oll-uf-xy-tex uf) "")))

(defun oll-side-tex (side colors)
  "Return TeX for SIDE and its visible COLORS.
Six X stickers stand for the hidden part of the face."
  (concat (format "\\RubikFace%s" side)
          (mapconcat #'oll-embrace
                     (append colors '(X X X X X X))
                     "")))

(defun oll--side-lines (uf roc)
  "Return the four side TeX lines for UF and ROC."
  (cl-loop for side in '("Front" "Right" "Back" "Left")
           for colors in (oll-sides uf roc)
           collect (oll-side-tex side colors)))

(defun oll-sides-tex (uf roc)
  "Return the four side faces as one indented TeX block."
  (concat "  " (mapconcat #'identity (oll--side-lines uf roc) "\n  ")))

(defun oll--digit (character)
  "Return the face number of CHARACTER, or nil if it is not a digit."
  (when (<= ?0 character ?9)
    (- character ?0)))

(defun oll--faces (text)
  "Return one face number for each character in TEXT."
  (cl-loop for character across text
           collect (oll--digit character)))

(defun oll--corners (text)
  "Return one corner symbol for each character in TEXT."
  (cl-loop for character across text
           collect (intern (char-to-string character))))

(defun oll-parse (oll)
  "Return yellow faces and corner letters from OLL.
OLL is \"FACES\" or \"FACES CORNERS\", for example \"59 rrr\"."
  (let ((parts (split-string oll nil t)))
    (list (oll--faces (car parts))
          (when (cdr parts)
            (oll--corners (cadr parts))))))

(defun oll-tex (oll &optional cm ratio)
  "Return a rubikcube TeX picture of OLL.
CM is the cube size in centimeters and defaults to 1.
RATIO defaults to 0.3."
  (cl-destructuring-bind (uf roc) (oll-parse oll)
    (format "\\ShowCube{%gcm}{%g}{\n%s\n%s\n  \\DrawRubikFaceUpSide\n}"
            (or cm 1)
            (or ratio 0.3)
            (oll-face-tex uf)
            (oll-sides-tex uf roc))))

(defun oll-algorithm-cell (cell other)
  "Return CELL, or the left-right mirror of OTHER when CELL is \"G\"."
  (if (string= cell "G")
      (cube-with-algorithm #'cube-fliplr other)
    cell))

(defun oll-table-row (row)
  "Return one LaTeX row for ROW.
ROW is (NAME FACES ALGORITHM ANTI REVERSE)."
  (cl-destructuring-bind (name faces algorithm anti reverse) row
    (mapconcat #'identity
               (list (oll-tex faces)
                     name
                     (oll-algorithm-cell algorithm anti)
                     (oll-algorithm-cell anti algorithm)
                     reverse)
               "\n & ")))

(defun oll--split-csv-row (line)
  "Split a semicolon-separated algorithm LINE."
  (split-string line ";" nil " "))

(defun oll-table (lines)
  "Return a LaTeX table for algorithm LINES.
An empty LINES returns nil."
  (let ((rows (mapcar #'oll--split-csv-row lines)))
    (when rows
      (concat "\\begin{tabular}{c l l l l}\n"
              "% & Name & Algorithm & Anti & Reverse\\\\[0.3cm]\n"
              (mapconcat #'oll-table-row rows
                         "\n \\\\[0.7cm]\n\n")
              "\n\\end{tabular}"))))

(defun oll--file-lines (filename)
  "Return the lines of FILENAME."
  (with-temp-buffer
    (insert-file-contents filename)
    (string-lines (buffer-string))))

(defun oll--comment-line-p (line)
  "Return non-nil when LINE starts a CSV comment."
  (string-prefix-p "#" line))

(defun oll--blank-positions (lines)
  "Return the indexes of blank lines in LINES."
  (cl-loop for line in lines
           for index from 0
           when (string= line "")
           collect index))

(defun oll--split-at (lines positions)
  "Split LINES before each index in POSITIONS."
  (cl-loop for position in (append positions (list (length lines)))
           for start = 0 then end
           for end = position
           collect (cl-subseq lines start end)))

(defun oll--sections (lines)
  "Group LINES into the sections used by the algorithm CSV.
A leading blank line yields an empty first section.  Each later
section drops the blank line that opened it.  A section that is
only a blank line is omitted."
  (let ((chunks (cl-remove (list "")
                           (oll--split-at lines (oll--blank-positions lines))
                           :test #'equal)))
    (cons (car chunks) (mapcar #'cdr (cdr chunks)))))

(defun parse-oll-csv (filename)
  "Return the algorithm sections in FILENAME.
Comment lines are ignored.  The first section is empty when the
file content starts with a blank line."
  (oll--sections
   (cl-remove-if #'oll--comment-line-p (oll--file-lines filename))))

(defun oll-csv-file ()
  "Return the algorithm CSV beside this library."
  (expand-file-name
   "oll_algorithms.csv"
   (file-name-directory
    (or (locate-library "oll.el" t)
        (locate-library "oll" t)
        buffer-file-name))))

(defun oll-doc (&optional filename)
  "Return a LaTeX document for the algorithms in FILENAME.
FILENAME defaults to `oll-csv-file'."
  (concat "\\begin{document}\n"
          (mapconcat #'oll-table
                     (parse-oll-csv (or filename (oll-csv-file)))
                     "\n\n")
          "\n\\end{document}\n"))

(provide 'oll)

;;; oll.el ends here
