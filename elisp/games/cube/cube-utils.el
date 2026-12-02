;;; cube-utils.el --- Rubik move notation -*- lexical-binding: t; -*-

;;; Commentary:

;; Moves are symbols such as R, Uw, and U2.  A prime is the character
;; ?' in an algorithm string and the letter w inside a move symbol.
;; A trailing 2 is a half turn.  Lists of moves reverse under
;; `cube-revert' and stay in order under `cube-fliplr'.

;;; Code:

(require 'cl-lib)
(require 'mb-sequences)

(defun cube-revert-string (text)
  "Toggle the wide marker in move string TEXT."
  (if (and (> (length text) 1) (eql (aref text 1) ?w))
      (remove-nth 1 text)
    (insert-sequence text "w" :start1 1)))

(defun cube-revert-symbol (symbol)
  "Toggle the wide marker of move SYMBOL."
  (intern (cube-revert-string (symbol-name symbol))))

(defun cube-revert (sexp)
  "Return SEXP reversed, with each wide marker toggled.
A symbol is one move.  A list is reversed after each element is
reverted."
  (when sexp
    (if (symbolp sexp)
        (cube-revert-symbol sexp)
      (reverse (mapcar #'cube-revert sexp)))))

(defun cube-rotate-symbol-y (symbol)
  "Return SYMBOL turned one quarter about y."
  (cl-case symbol
    (r 'f) (R 'F) (f 'l) (F 'L) (l 'b) (L 'B) (b 'r) (B 'R)
    (M 's) (s 'm) (m 'S) (S 'M)
    (otherwise symbol)))

(defun cube-rotate-symbol-x (symbol)
  "Return SYMBOL turned one quarter about x."
  (cl-case symbol
    (u 'f) (U 'F) (f 'd) (F 'D) (d 'b) (D 'B) (b 'u) (B 'U)
    (E 'S) (S 'e) (e 's) (s 'E)
    (otherwise symbol)))

(defun cube-rotate-symbol-z (symbol)
  "Return SYMBOL turned one quarter about z."
  (cl-case symbol
    (u 'l) (U 'L) (l 'd) (L 'D) (d 'r) (D 'R) (r 'u) (R 'U)
    (M 'E) (E 'm) (m 'e) (e 'M)
    (otherwise symbol)))

(defun cube--turn-face (face dir)
  "Return FACE turned one quarter about DIR."
  (cl-case dir
    (:y (cube-rotate-symbol-y face))
    (:x (cube-rotate-symbol-x face))
    (:z (cube-rotate-symbol-z face))
    (otherwise face)))

(defun cube--turn-once (symbol dir)
  "Return SYMBOL turned one quarter about DIR, keeping its suffix."
  (let ((name (symbol-name symbol)))
    (intern (concat (symbol-name
                     (cube--turn-face (intern (substring name 0 1)) dir))
                    (substring name 1)))))

(defun cube--repeat-turn (symbol n dir)
  "Turn SYMBOL N quarter turns about DIR."
  (if (<= n 0)
      symbol
    (cube--repeat-turn (cube--turn-once symbol dir) (1- n) dir)))

(defun cube-rotate-symbol (symbol &optional n dir)
  "Return SYMBOL rotated N quarter turns about DIR.
N defaults to 1 and DIR to :y.  A suffix such as 2 or w stays.
About y, F becomes L and M becomes s, so R2 becomes F2 and Mw
becomes sw."
  (cube--repeat-turn symbol (or n 1) (or dir :y)))

(defun cube--swap-face (name new-face)
  "Return NAME with its face replaced by NEW-FACE, then wide-toggled."
  (cube-revert-string
   (cl-replace (copy-sequence name) new-face :end1 1)))

(defun cube-fliplr-symbol (symbol)
  "Mirror move SYMBOL left to right."
  (let ((name (symbol-name symbol)))
    (intern
     (cl-case (aref name 0)
       (?l (cube--swap-face name "r"))
       (?r (cube--swap-face name "l"))
       (?L (cube--swap-face name "R"))
       (?R (cube--swap-face name "L"))
       (?M name)
       ((?U ?u ?D ?d ?F ?f ?B ?b ?y)
        (symbol-name (cube-revert-symbol symbol)))
       (otherwise (user-error "Cannot handle symbol %S" symbol))))))

(defun cube-fliplr (sexp)
  "Mirror SEXP left to right.
A symbol is one move.  An integer is unchanged.  A list is mirrored
element by element and is not reversed."
  (when sexp
    (cond ((symbolp sexp) (cube-fliplr-symbol sexp))
          ((integerp sexp) sexp)
          (t (mapcar #'cube-fliplr sexp)))))

(defun cube--read-moves (text)
  "Read move forms from TEXT."
  (cl-loop with index = 0
           while (< index (length text))
           for (move . next) = (read-from-string text index)
           do (setq index next)
           collect move))

(defun cube-parse-algorithm (algorithm &optional reverse-char)
  "Return ALGORITHM as Lisp forms.
REVERSE-CHAR, which defaults to ?', is read as the wide marker."
  (cube--read-moves
   (subst-char-in-string (or reverse-char ?') ?w algorithm)))

(defun cube-sexp-to-string (sexp &optional reverse-char)
  "Return SEXP as an algorithm string.
REVERSE-CHAR defaults to ?'.  A repeated sequence is glued to its
count, so ((R U) 2) prints as \"(R U)2\"."
  (replace-regexp-in-string
   " 2" "2"
   (substring
    (subst-char-in-string ?w (or reverse-char ?') (format "%S" sexp))
    1 -1)))

(defun cube-with-algorithm (function algorithm &optional reverse-char)
  "Apply FUNCTION to ALGORITHM and return an algorithm string."
  (let ((reverse-char (or reverse-char ?')))
    (cube-sexp-to-string
     (funcall function (cube-parse-algorithm algorithm reverse-char))
     reverse-char)))

(provide 'cube-utils)

;;; cube-utils.el ends here
