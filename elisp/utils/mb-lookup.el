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

(defcustom mb-lookup-source "Ordbokene"
  "Default source for `mb-lookup-at-point'.
The most recently selected source becomes the value for this option."
  :type 'string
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

(defun mb-lookup--source-for-prefix (prefix)
  "Return a lookup source for interactive PREFIX.
With no prefix return the default source.  With a non-numeric prefix
prompt for a source.  With a numeric prefix select the corresponding
entry in `mb-lookup-sources'."
  (cond
   ((null prefix)
    mb-lookup-source)
   ((integerp prefix)
    (unless (> prefix 0)
      (user-error "Lookup source number must be positive: %d" prefix))
    (let ((source (nth (1- prefix) mb-lookup-sources)))
      (unless source
        (user-error "Lookup source %d is not defined" prefix))
      (car source)))
   (t
    (completing-read "Source: " (mapcar #'car mb-lookup-sources)
                     nil t mb-lookup-source nil mb-lookup-source))))

(defun mb-lookup-at-point (query &optional source prefix)
  "Look up QUERY in SOURCE using `browse-url'.
When called interactively, use the active region or word at point.
SOURCE defaults to `mb-lookup-source'.  A plain prefix prompts for
a source; numeric prefixes select that numbered source.  Selected
sources are remembered for later lookups."
  (interactive
   (list (mb-lookup--text)
         nil
         current-prefix-arg))
  (when (string-empty-p (string-trim query))
    (user-error "Lookup query is empty"))
  (let ((selected-source
         (or source
             (mb-lookup--source-for-prefix prefix)))
        (url))
    (setq url (mb-lookup-url selected-source (string-trim query)))
    (setq mb-lookup-source selected-source)
    (browse-url url)))

(provide 'mb-lookup)

;;; mb-lookup.el ends here
