;;; mb-lookup.el --- Look up words and regions on the web -*- lexical-binding: t; -*-

;;; Code:

(require 'subr-x)

(defcustom mb-lookup-sources
  '(("Ordbokene" .
     "https://ordbokene.no/bm/search?q=%s")
    ("Store norske leksikon" .
     "https://snl.no/.search?query=%s")
    ("Wikipedia (Norwegian)" .
     "https://no.wikipedia.org/w/index.php?search=%s")
    ("Wikipedia (English)" .
     "https://en.wikipedia.org/w/index.php?search=%s"))
  "Named web lookup services.
Each value is a cons of display name and URL template containing
one `%s' placeholder for the URL-encoded query."
  :type '(alist :key-type string :value-type string)
  :group 'mb)

(defun mb-lookup--text ()
  "Return the active region or the word at point."
  (string-trim
   (if (use-region-p)
       (buffer-substring-no-properties (region-beginning) (region-end))
     (or (thing-at-point 'word t) ""))))

(defun mb-lookup-url (source query)
  "Return the lookup URL for SOURCE and QUERY."
  (let ((template (cdr (assoc-string source mb-lookup-sources))))
    (unless template
      (user-error "Unknown lookup source: %s" source))
    (format template (url-hexify-string query))))

(defun mb-lookup-at-point (query source)
  "Look up QUERY in SOURCE using `browse-url'.
When called interactively, use the active region or word at point as
the initial query."
  (interactive
   (let ((initial (mb-lookup--text)))
     (list
      (read-string "Lookup: " (unless (string-empty-p initial) initial))
      (completing-read "Source: " (mapcar #'car mb-lookup-sources)
                       nil t nil nil (caar mb-lookup-sources)))))
  (when (string-empty-p (string-trim query))
    (user-error "Lookup query is empty"))
  (browse-url (mb-lookup-url source (string-trim query))))

(provide 'mb-lookup)

;;; mb-lookup.el ends here
