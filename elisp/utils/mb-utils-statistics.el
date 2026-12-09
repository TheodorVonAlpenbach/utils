;;; mb-utils-statistics.el --- Descriptive statistics utilities -*- lexical-binding: t; -*-

;;; Commentary:

;; Central tendency, dispersion, and other descriptive statistics for lists
;; of numbers: `average', `median', `mode', `variance',
;; `standard-deviation', and `range'.

;;; Code:

(require 'cl-lib)

(cl-defun average (list &key key)
  "Return the arithmetic mean of LIST.
When KEY is non-nil, apply it to each element before averaging."
  (/ (apply #'+ (if key (mapcar key list) list))
     (float (length list))))
;;(average (list 1 2 3) :key #'1+)

(cl-defun median (list &key key)
  "Return the median of LIST.
When KEY is non-nil, apply it to each element before sorting.  For a
LIST of even length, return the mean of the two middle values."
  (let* ((values (cl-sort (copy-sequence (if key (mapcar key list) list)) #'<))
	 (n (length values)))
    (if (cl-oddp n)
	(float (nth (/ n 2) values))
      (/ (+ (nth (1- (/ n 2)) values) (nth (/ n 2) values))
	 2.0))))
;;(median (list 3 1 2))
;;(median (list 1 2 3 4))
;;(median (list 4 1 3) :key #'1+)

(cl-defun mode (list &key (key #'identity) (test #'eql))
  "Return the most frequently occurring values of LIST.
Elements are compared using TEST after applying KEY.  The result is a
list of every value tied for the highest frequency, ordered by first
occurrence in LIST."
  (let ((counts (make-hash-table :test test))
	(order nil))
    (cl-loop for x in list
	     for k = (funcall key x)
	     unless (gethash k counts)
	     do (push k order)
	     do (puthash k (1+ (gethash k counts 0)) counts))
    (let ((max-count (cl-loop for v being the hash-values of counts
			      maximize v)))
      (cl-loop for k in (nreverse order)
	       when (= (gethash k counts) max-count)
	       collect k))))
;;(mode (list 1 2 2 3))
;;(mode (list 1 1 2 2 3))

(cl-defun variance (list &key key)
  "Return the population variance of LIST.
When KEY is non-nil, apply it to each element before computing the
mean and squared deviations."
  (let* ((values (if key (mapcar key list) list))
	 (mean (average values)))
    (average (mapcar (lambda (x) (expt (- x mean) 2)) values))))
;;(variance (list 2 4 4 4 5 5 7 9))

(cl-defun standard-deviation (list &key key)
  "Return the population standard deviation of LIST.
When KEY is non-nil, apply it to each element before computing the
variance."
  (sqrt (variance list :key key)))
;;(standard-deviation (list 2 4 4 4 5 5 7 9))

(cl-defun range (list &key key)
  "Return the difference between the greatest and least elements of LIST.
When KEY is non-nil, apply it to each element first."
  (let ((values (if key (mapcar key list) list)))
    (- (apply #'max values) (apply #'min values))))
;;(range (list 4 1 3 9 2))

(provide 'mb-utils-statistics)

;;; mb-utils-statistics.el ends here
