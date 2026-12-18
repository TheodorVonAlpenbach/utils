;;; test-quiz-import.el --- Tests for pasted quiz import -*- lexical-binding: t; -*-

(require 'ert)
(require 'quiz-import)

(ert-deftest quiz-import-region-appends-to-daily-quiz ()
  (with-temp-buffer
    (let ((target (current-buffer))
          destination)
      (insert "Q2: Earlier\nA2: Answer\nS2: Source\n\n")
      (with-temp-buffer
        (insert (propertize "  Selected text\ncontinues  " 'face 'bold))
        (cl-letf (((symbol-function 'quiz-get-buffer)
                   (lambda (&optional name)
                     (setq destination name)
                     target))
                  ((symbol-function 'pop-to-buffer)
                   (lambda (buffer &rest _)
                     (set-buffer buffer))))
          (quiz-import-region (point-min) (point-max)))
        (should-not destination)
        (with-current-buffer target
          (should
           (equal (buffer-string)
                  (concat "Q2: Earlier\nA2: Answer\nS2: Source\n\n"
                          "Q3: Selected text\ncontinues\nA3: \nS3: \n\n")))
          (should (looking-at "Selected text"))
          (should-not (text-properties-at (point))))))))

(ert-deftest quiz-import-region-selects-scratch-and-eww-url ()
  (require 'eww)
  (with-temp-buffer
    (let ((target (current-buffer))
          destination)
      (with-temp-buffer
        (eww-mode)
        (setq-local eww-data '(:url "https://example.org/article"))
        (let ((inhibit-read-only t))
          (insert " Article "))
        (cl-letf (((symbol-function 'quiz-get-buffer)
                   (lambda (&optional name)
                     (setq destination name)
                     target))
                  ((symbol-function 'pop-to-buffer)
                   (lambda (buffer &rest _)
                     (set-buffer buffer))))
          (quiz-import-region (point-min) (point-max) t))
        (should (equal destination quiz-scratch-buffer-name))
        (with-current-buffer target
          (should
           (equal (buffer-string)
                  "Q1: Article\nA1: \nS1: https://example.org/article\n\n")))))))

(ert-deftest quiz-import-region-uses-elfeed-article-url ()
  (with-temp-buffer
    (let ((major-mode 'elfeed-show-mode))
      (cl-progv '(elfeed-show-entry) '(entry)
        (cl-letf (((symbol-function 'elfeed-entry-link)
                   (lambda (_entry) "https://example.org/entry")))
          (should (equal (quiz-import--region-source)
                         "https://example.org/entry")))))))

(ert-deftest quiz-import-region-reads-real-elfeed-entry ()
  (skip-unless (locate-library "elfeed-show"))
  (require 'elfeed-show)
  (with-temp-buffer
    (let ((target (current-buffer)))
      (with-temp-buffer
        (elfeed-show-mode)
        (setq-local elfeed-show-entry
                    (elfeed-entry--create :link "https://example.org/entry"))
        (let ((inhibit-read-only t))
          (insert "Article text"))
        (cl-letf (((symbol-function 'quiz-get-buffer) (lambda (&rest _) target))
                  ((symbol-function 'pop-to-buffer)
                   (lambda (buffer &rest _) (set-buffer buffer))))
          (quiz-import-region (point-min) (point-max)))
        (with-current-buffer target
          (should (equal (buffer-string)
                         "Q1: Article text\nA1: \nS1: https://example.org/entry\n\n")))))))

(ert-deftest quiz-import-region-rejects-empty-text ()
  (with-temp-buffer
    (insert " \n ")
    (cl-letf (((symbol-function 'quiz-get-buffer)
               (lambda (&rest _)
                 (ert-fail "Should not open a quiz buffer"))))
      (should-error (quiz-import-region (point-min) (point-max))
                    :type 'user-error))))

(ert-deftest quiz-import-parses-aftenposten-question ()
  (should
   (equal
    (quiz-import-aftenposten-parse-question
     "1. What is the answer?\nRiktig svar: Forty-two")
    '("What is the answer?" . "Forty-two"))))

(ert-deftest quiz-import-trims-field-whitespace ()
  (should
   (equal
    (quiz-import-aftenposten-parse-question
     "  7.   Question text  \n  Riktig svar:   Answer text  ")
    '("Question text" . "Answer text"))))

(ert-deftest quiz-import-rejects-malformed-question ()
  (should-error
   (quiz-import-aftenposten-parse-question
    "Question without expected labels")
   :type 'user-error))

(ert-deftest quiz-import-converts-question-region ()
  (with-temp-buffer
    (insert
     "1. Question?\n"
     "Riktig svar: Answer")
    (quiz-import-aftenposten-question
     (point-min)
     (point-max)
     3
     "Source")
    (should
     (equal
      (buffer-string)
      (concat
       "Q3: Question?\n"
       "A3: Answer\n"
       "S3: Source\n")))))

(ert-deftest quiz-import-converts-whole-buffer ()
  (with-temp-buffer
    (insert
     "1. First?\n"
     "Riktig svar: One\n\n"
     "2. Second?\n"
     "Riktig svar: Two\n")
    (should
     (= (quiz-import-aftenposten-buffer) 2))
    (should
     (equal
      (buffer-string)
      (concat
       "Q1: First?\n"
       "A1: One\n\n"
       "Q2: Second?\n"
       "A2: Two\n\n")))))

(ert-deftest quiz-import-validates-before-modifying-buffer ()
  (with-temp-buffer
    (insert
     "1. Valid?\n"
     "Riktig svar: Yes\n\n"
     "Malformed second question")
    (let ((original (buffer-string)))
      (should-error
       (quiz-import-aftenposten-buffer)
       :type 'user-error)
      (should
       (equal (buffer-string) original)))))

(ert-deftest quiz-entrypoint-loads-maintained-features ()
  (require 'quiz)
  (dolist (feature
           '(quiz-format
             quiz-navigation
             quiz-mode
             quiz-config
             quiz-edit
             quiz-layout
             quiz-cleanup
             quiz-csv
             quiz-summary
             quiz-mail
             quiz-import
             quiz))
    (should (featurep feature))))

(provide 'test-quiz-import)

;;; test-quiz-import.el ends here
