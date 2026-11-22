;;; test-mb-gnuplot.el --- Tests for mb-gnuplot -*- lexical-binding: t; -*-

(require 'ert)
(require 'mb-gnuplot)

(ert-deftest mb-gnuplot-normalizes-point-lists ()
  (should (equal (mb-gnuplot--normalize-points '(5 6))
                 '((0 5) (1 6))))
  (should (equal (mb-gnuplot--normalize-points '((2 3) (4 5)))
                 '((2 3) (4 5))))
  (should-error (mb-gnuplot--normalize-points '()) :type 'user-error)
  (should-error (mb-gnuplot--normalize-points '(1 (2 3)))
                :type 'user-error)
  (should-error (mb-gnuplot--normalize-points '((1))) :type 'user-error))

(ert-deftest mb-gnuplot-samples-functions ()
  (should (equal (mb-gnuplot--sample-function #'identity '(0 1) 2)
                 '((0 0) (0.5 0.5) (1.0 1.0))))
  (should (equal (car (mb-gnuplot--sample-function #'identity nil 2))
                 '(-1 -1)))
  (should-error (mb-gnuplot--sample-function "sqrt" '(-1 1) 2)
                :type 'user-error)
  (should-error (mb-gnuplot--sample-function #'identity '(0 0) 2)
                :type 'user-error)
  (should-error (mb-gnuplot--sample-function #'identity '(0 1) 0)
                :type 'user-error)
  (should-error
   (mb-gnuplot--sample-function (lambda (_x) 'nope) '(0 1) 1)
   :type 'user-error))

(ert-deftest mb-gnuplot-prepares-expressions-and-polynomials ()
  (should (equal (mb-gnuplot--specification "x**2" :expression '(0 2) nil 4)
                 '(expression "x**2" (0 2) nil)))
  (should (equal (nth 1 (mb-gnuplot--specification '(1 2 3) :polynomial nil nil 4))
                 (pfp '(1 2 3) :multiplication "*" :exponent "**")))
  (should-error (mb-gnuplot--specification "" :expression nil nil 4)
                :type 'user-error)
  (should-error (mb-gnuplot--specification '(a b) :polynomial nil nil 4)
                :type 'user-error)
  (should-error (mb-gnuplot--specification 1 :type-missing nil nil 4)
                :type 'user-error)
  (should-error (mb-gnuplot--check-range '(0)) :type 'user-error))

(ert-deftest mb-gnuplot-writes-quoted-pdf-script ()
  (let* ((directory (make-temp-file "mb gnuplot " t))
         (prefix (expand-file-name "plot" directory)))
    (unwind-protect
        (let ((script
               (mb-gnuplot--write-script prefix "x**2" '(0 1) '(2 3))))
          (with-temp-buffer
            (insert-file-contents script)
            (let ((text (buffer-string)))
              (should (string-match-p "set terminal pdfcairo" text))
              (should (string-match-p "plot x\\*\\*2" text))
              (should (string-match-p "set xrange \\[0:1\\]" text))
              (should (string-match-p "set yrange \\[2:3\\]" text))
              (should (string-match-p "mb gnuplot .+plot\\.pdf" text))
              (should-not (string-match-p "ps2pdf\\|postscript" text)))))
      (delete-directory directory t))))

(ert-deftest mb-gnuplot-reports-process-failures ()
  (let ((pdf (make-temp-file "mb-gnuplot-" nil ".pdf")))
    (unwind-protect
        (progn
          (delete-file pdf)
          (cl-letf (((symbol-function 'executable-find)
                     (lambda (_program) nil)))
            (should-error
             (mb-gnuplot--run "plot.gp" pdf)
             :type 'user-error))
          (cl-letf (((symbol-function 'executable-find)
                     (lambda (_program) "/usr/bin/gnuplot"))
                    ((symbol-function 'call-process)
                     (lambda (&rest _) 1)))
            (should-error
             (mb-gnuplot--run "plot.gp" pdf)
             :type 'user-error))
          (cl-letf (((symbol-function 'executable-find)
                     (lambda (_program) "/usr/bin/gnuplot"))
                    ((symbol-function 'call-process)
                     (lambda (&rest _) 0)))
            (should-error
             (mb-gnuplot--run "plot.gp" pdf)
             :type 'user-error)))
      (when (file-exists-p pdf)
        (delete-file pdf)))))

(ert-deftest mb-gnuplot-plots-points-without-starting-gnuplot ()
  (let (script visited)
    (unwind-protect
        (cl-letf (((symbol-function 'executable-find)
                   (lambda (_program) "/usr/bin/gnuplot"))
                  ((symbol-function 'call-process)
                   (lambda (_program _infile _destination _display
                                     script-path)
                     (setq script script-path)
                     (write-region
                      "" nil
                      (concat (file-name-sans-extension script-path) ".pdf"))
                     0))
                  ((symbol-function 'find-file)
                   (lambda (path) (setq visited path) 'visited-buffer)))
          (should
           (eq (mb-gnuplot '(4 9) :type :points :x-range '(0 1))
               'visited-buffer))
          (should (equal visited
                         (concat (file-name-sans-extension script) ".pdf")))
          (with-temp-buffer
            (insert-file-contents script)
            (should (string-match-p "set terminal pdfcairo" (buffer-string)))
            (should (string-match-p "set xrange \\[0:1\\]" (buffer-string))))
          (with-temp-buffer
            (insert-file-contents
             (concat (file-name-sans-extension script) ".dat"))
            (should (equal (buffer-string) "0 4\n1 9\n"))))
      (when script
        (delete-directory (file-name-directory script) t)))))

(provide 'test-mb-gnuplot)

;;; test-mb-gnuplot.el ends here
