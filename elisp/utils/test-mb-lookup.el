;;; test-mb-lookup.el --- Tests for mb-lookup -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'mb-lookup)

(ert-deftest mb-lookup-builds-url ()
  (let ((mb-lookup-sources
         '(("Dictionary" . "https://example.org/search?q=%s"))))
    (should
     (equal
      (mb-lookup-url "Dictionary" "blå himmel")
      "https://example.org/search?q=bl%C3%A5%20himmel"))))

(ert-deftest mb-lookup-uses-word-at-point ()
  (with-temp-buffer
    (insert "one encyclopædia two")
    (goto-char (+ (point-min) 7))
    (should (equal (mb-lookup--text) "encyclopædia"))))

(ert-deftest mb-lookup-uses-active-region ()
  (with-temp-buffer
    (insert "selected phrase")
    (transient-mark-mode 1)
    (goto-char (point-min))
    (push-mark (point-min))
    (goto-char (point-max))
    (activate-mark)
    (should (equal (mb-lookup--text) "selected phrase"))))

(ert-deftest mb-lookup-browses-constructed-url ()
  (let ((mb-lookup-sources
         '(("Dictionary" . "https://example.org/search?q=%s")))
        opened)
    (cl-letf (((symbol-function 'browse-url)
               (lambda (url) (setq opened url))))
      (mb-lookup-at-point " exact phrase " "Dictionary"))
    (should
     (equal opened
            "https://example.org/search?q=exact%20phrase"))))

(provide 'test-mb-lookup)

;;; test-mb-lookup.el ends here
