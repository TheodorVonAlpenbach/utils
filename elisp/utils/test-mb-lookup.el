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
        (mb-lookup-source "Dictionary")
        opened)
    (cl-letf (((symbol-function 'browse-url)
               (lambda (url) (setq opened url))))
      (mb-lookup-at-point " exact phrase " "Dictionary"))
    (should
     (equal opened
            "https://example.org/search?q=exact%20phrase"))))

(ert-deftest mb-lookup-uses-and-remembers-default-source ()
  (let ((mb-lookup-sources
         '(("Dictionary" . "https://dictionary.example/%s")
           ("Encyclopedia" . "https://encyclopedia.example/%s")))
        (mb-lookup-source "Dictionary")
        opened)
    (cl-letf (((symbol-function 'browse-url)
               (lambda (url) (setq opened url))))
      (mb-lookup-at-point "term")
      (should (equal opened "https://dictionary.example/term"))
      (mb-lookup-at-point "topic" "Encyclopedia")
      (should (equal opened "https://encyclopedia.example/topic"))
      (should (equal mb-lookup-source "Encyclopedia")))))

(ert-deftest mb-lookup-rejects-an-empty-unconfirmed-query ()
  (should-error (mb-lookup-at-point " ")
                :type 'user-error))

(ert-deftest mb-lookup-selects-sources-with-prefix ()
  (let ((mb-lookup-sources
         '(("Dictionary" . "https://dictionary.example/%s")
           ("Encyclopedia" . "https://encyclopedia.example/%s")))
        (mb-lookup-source "Dictionary"))
    (should (equal (mb-lookup--source-for-prefix nil) "Dictionary"))
    (should (equal (mb-lookup--source-for-prefix 2) "Encyclopedia"))
    (should-error (mb-lookup--source-for-prefix 3) :type 'user-error)
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _) "Encyclopedia")))
      (should
       (equal (mb-lookup--source-for-prefix '(4)) "Encyclopedia")))))

(provide 'test-mb-lookup)

;;; test-mb-lookup.el ends here
