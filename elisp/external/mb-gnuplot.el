;;; mb-gnuplot.el --- Plot data and expressions with Gnuplot -*- lexical-binding: t; -*-

;;; Commentary:

;; `mb-gnuplot' writes a Gnuplot script, runs Gnuplot, and visits the
;; resulting PDF.  Plot files live in a temporary directory.  Supported
;; plot types are :function, :points, :expression, and :polynomial.

;;; Code:

(require 'cl-lib)
(require 'mb-polynomials)

(defun mb-gnuplot--temporary-prefix (prefix)
  "Create a temporary plot directory and return its file prefix.
PREFIX supplies the directory's name."
  (unless (and (stringp prefix) (not (string-empty-p prefix)))
    (user-error "Gnuplot prefix must be a nonempty string: %S" prefix))
  (let ((directory
         (make-temp-file
          (format "%s-" (file-name-nondirectory prefix))
          t)))
    (expand-file-name "plot" directory)))

(defun mb-gnuplot--path (prefix type)
  "Return the path for PREFIX and TYPE.
TYPE is :pdf, :script, or :data."
  (concat prefix
          (cl-ecase type
            (:pdf ".pdf")
            (:script ".gp")
            (:data ".dat"))))

(defun mb-gnuplot--quoted-path (path)
  "Return PATH as a quoted Gnuplot string."
  (prin1-to-string (expand-file-name path)))

(defun mb-gnuplot--check-range (range)
  "Return RANGE when it is a pair of numbers.
A nil RANGE is omitted.  Signal a user error for any other shape."
  (when range
    (unless (and (consp range)
                 (numberp (car range))
                 (consp (cdr range))
                 (numberp (cadr range))
                 (null (cddr range)))
      (user-error "Gnuplot range must be a pair of numbers: %S" range))
    range))

(defun mb-gnuplot--range-commands (x-range y-range)
  "Return Gnuplot commands that set X-RANGE and Y-RANGE."
  (let ((x-range (mb-gnuplot--check-range x-range))
        (y-range (mb-gnuplot--check-range y-range)))
    (concat
     (when x-range
       (format "set xrange [%s:%s]\n" (car x-range) (cadr x-range)))
     (when y-range
       (format "set yrange [%s:%s]\n" (car y-range) (cadr y-range))))))

(defun mb-gnuplot--normalize-points (points)
  "Return POINTS as a list of numeric (X Y) pairs.
A list of numbers uses the zero-based index as X."
  (unless (and (consp points) (proper-list-p points))
    (user-error "Gnuplot points must be a nonempty list: %S" points))
  (if (cl-every #'numberp points)
      (cl-loop for y in points
               for x from 0
               collect (list x y))
    (cl-loop for point in points
             unless (and (consp point)
                         (null (cddr point))
                         (numberp (car point))
                         (numberp (cadr point)))
             do (user-error
                 "Gnuplot point must be a pair of numbers: %S" point)
             collect (list (car point) (cadr point)))))

(defun mb-gnuplot--write-data (points path)
  "Write numeric POINTS to PATH and return PATH."
  (with-temp-file path
    (dolist (point (mb-gnuplot--normalize-points points))
      (insert (format "%s %s\n" (car point) (cadr point)))))
  path)

(defun mb-gnuplot--sample-function (function x-range resolution)
  "Return samples of FUNCTION across X-RANGE.
RESOLUTION is the positive number of steps between the endpoints.
X-RANGE defaults to (-1 1)."
  (unless (functionp function)
    (user-error "Gnuplot function must be a function: %S" function))
  (unless (and (numberp resolution) (> resolution 0))
    (user-error "Gnuplot resolution must be positive: %S" resolution))
  (let ((x-range (or (mb-gnuplot--check-range x-range) '(-1 1))))
    (cl-destructuring-bind (xmin xmax) x-range
      (when (<= xmax xmin)
        (user-error
         "Gnuplot x range must have positive width: %S" x-range))
      (cl-loop for x from xmin to xmax
               by (/ (- xmax xmin) (float resolution))
               for y = (funcall function x)
               unless (numberp y)
               do (user-error
                   "Gnuplot function returned a non-number: %S" y)
               collect (list x y)))))

(defun mb-gnuplot--check-expression (expression)
  "Return EXPRESSION when it is a single-line Gnuplot expression."
  (unless (and (stringp expression)
               (not (string-empty-p expression))
               (not (string-match-p "\n" expression)))
    (user-error
     "Gnuplot expression must be a single-line string: %S"
     expression))
  expression)

(defun mb-gnuplot--specification (expression type x-range y-range resolution)
  "Return (KIND PAYLOAD X-RANGE Y-RANGE) for EXPRESSION.
KIND is `data' or `expression'.  TYPE selects the plot contract."
  (cond
   ((eq type :function)
    (list 'data
          (mb-gnuplot--sample-function expression x-range resolution)
          (or x-range '(-1 1))
          y-range))
   ((eq type :points)
    (list 'data
          (mb-gnuplot--normalize-points expression)
          x-range
          y-range))
   ((eq type :expression)
    (list 'expression
          (mb-gnuplot--check-expression expression)
          x-range
          y-range))
   ((eq type :polynomial)
    (unless (or (polynom-p expression) (fp-p expression))
      (user-error "Gnuplot polynomial is invalid: %S" expression))
    (list 'expression
          (pfp expression :multiplication "*" :exponent "**")
          x-range
          y-range))
   (t
    (user-error "Unknown Gnuplot plot type: %S" type))))

(defun mb-gnuplot--write-script (prefix clause x-range y-range)
  "Write a Gnuplot script for PREFIX that plots CLAUSE.
Return the script path.  X-RANGE and Y-RANGE may be nil."
  (let ((script-path (mb-gnuplot--path prefix :script))
        (pdf-path (mb-gnuplot--path prefix :pdf)))
    (with-temp-file script-path
      (insert "set terminal pdfcairo\n")
      (insert (format "set output %s\n"
                      (mb-gnuplot--quoted-path pdf-path)))
      (insert (mb-gnuplot--range-commands x-range y-range))
      (insert (format "plot %s\n" clause)))
    script-path))

(defun mb-gnuplot--run (script-path pdf-path)
  "Run Gnuplot with SCRIPT-PATH and visit PDF-PATH.
Signal a user error when Gnuplot is unavailable, exits
unsuccessfully, or does not create the expected PDF."
  (unless (executable-find "gnuplot")
    (user-error "Gnuplot executable was not found"))
  (let ((status
         (call-process "gnuplot" nil nil nil script-path)))
    (unless (and (integerp status) (zerop status))
      (user-error "Gnuplot failed with status %S" status))
    (unless (file-exists-p pdf-path)
      (user-error "Gnuplot did not create %s" pdf-path))
    (find-file pdf-path)))

(cl-defun mb-gnuplot
    (expression &key (type :function) (prefix "gnuplot")
                x-range y-range (resolution 200))
  "Plot EXPRESSION with Gnuplot and visit the resulting PDF.
TYPE is :function, :points, :expression, or :polynomial.
A :function is sampled across X-RANGE, which defaults to (-1 1),
using RESOLUTION steps.  :points accepts Y values or (X Y) pairs.
:expression is a Gnuplot expression string, and :polynomial is a
coefficient list or polynomial fraction.  PREFIX names the
temporary plot directory."
  (cl-destructuring-bind (kind payload plot-x-range plot-y-range)
      (mb-gnuplot--specification
       expression type x-range y-range resolution)
    (let* ((path-prefix (mb-gnuplot--temporary-prefix prefix))
           (clause
            (if (eq kind 'data)
                (format
                 "%s with lines"
                 (mb-gnuplot--quoted-path
                  (mb-gnuplot--write-data
                   payload
                   (mb-gnuplot--path path-prefix :data))))
              payload)))
      (mb-gnuplot--run
       (mb-gnuplot--write-script
        path-prefix clause plot-x-range plot-y-range)
       (mb-gnuplot--path path-prefix :pdf)))))

(provide 'mb-gnuplot)

;;; mb-gnuplot.el ends here
