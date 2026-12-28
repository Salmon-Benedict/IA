;;;; ia-report.cld.lisp -- which IA functions are Stewart Breier's, and which
;;;; are still Claude's scaffolding.  Written by Claude (an AI).
;;;;
;;;; Run:  sbcl --script ia-report.cld.lisp
;;;;
;;;; ia.cld.lisp loads intervalsC.cld.lisp (the scaffolding) and then his
;;;; files, so where both define a name, his definition is the one in use.
;;;; This reads the files (it does not load them) and sorts the names:
;;;;   yours, replacing scaffolding   defined in both; yours is in use
;;;;   yours, new                     only in your files
;;;;   scaffolding                    only in intervalsC.cld.lisp
;;;; "Public" means a name starting with interval-: the operations that the
;;;; tests and Maxima call.  The decorated d-interval- versions call these by
;;;; name, so they follow along and are only counted.  The rest are helpers,
;;;; which you need not replace one for one.

(defparameter *yours* '("../SJB-code/lisp-h.lsp" "../SJB-code/intervals.lsp"))
(defparameter *scaffolding* "intervalsC.cld.lisp")

(defparameter *defining-forms*
  '("DEFUN" "DEFMACRO" "DEF-INTERVAL-OP" "DEF-DEC")
  "Forms whose second element is the name of a function or macro.")

(defun here (file)
  "FILE, as a path next to this file."
  (merge-pathnames file (or *load-truename* *default-pathname-defaults*)))

(defun names-in (file)
  "The names a file defines at top level (or inside an eval-when or progn),
in order, without repeats."
  (let ((names '())
        (*read-eval* nil)
        (*package* (find-package "CL-USER")))
    (labels ((walk (form)
               (when (and (consp form) (symbolp (first form)))
                 (let ((head (symbol-name (first form))))
                   (cond ((and (member head *defining-forms* :test #'string=)
                               (symbolp (second form)))
                          (pushnew (string-downcase (symbol-name (second form)))
                                   names :test #'string=))
                         ((member head '("PROGN" "EVAL-WHEN" "UNLESS" "WHEN")
                                  :test #'string=)
                          (mapc #'walk (rest form))))))))
      (with-open-file (in (here file))
        (loop for form = (read in nil in)
              until (eq form in)
              do (walk form))))
    (nreverse names)))

(defun public-p (name)
  "Is NAME (a string) a public operation, one whose name starts with interval-?"
  (eql 0 (search "interval-" name)))

(defun decorated-p (name)
  "Is NAME (a string) a decorated operation, one whose name starts with
d-interval-?"
  (eql 0 (search "d-interval-" name)))

(defun alias-p (name)
  "interval-add-tight and the like just call the plain name."
  (let ((n (length name)))
    (and (> n 6) (string= "-tight" name :start2 (- n 6)))))

(defun show (title names)
  "Print TITLE with the number of NAMES, then the names, wrapped."
  (format t "~%~a (~d)~%" title (length names))
  (if names
      (format t "~{  ~<~%  ~1:;~a~>~^ ~}~%" names)
      (format t "  (none)~%")))

(let* ((yours (remove-duplicates (mapcan #'names-in *yours*)
                                 :test #'string= :from-end t))
       (mine (names-in *scaffolding*))
       (replaced (remove-if-not (lambda (n) (member n mine :test #'string=)) yours))
       (new (remove-if (lambda (n) (member n mine :test #'string=)) yours))
       (left (remove-if (lambda (n) (or (member n yours :test #'string=) (alias-p n)))
                        mine))
       (public (remove-if (lambda (n) (or (not (public-p n)) (alias-p n)))
                          (append mine new)))
       (public-yours (remove-if-not (lambda (n) (member n yours :test #'string=))
                                    public)))
  (format t "IA: your functions and the scaffolding~%")
  (format t "Your files: ~{~a~^, ~}.  Scaffolding: ~a.~%"
          (mapcar #'file-namestring *yours*) *scaffolding*)
  (format t "~%Public operations: ~d of ~d are yours.~%"
          (length public-yours) (length (remove-duplicates public :test #'string=)))
  (show "Yours, replacing scaffolding" replaced)
  (show "Yours, new" new)
  (show "Scaffolding, public operations still to write"
        (remove-if-not #'public-p left))
  (format t "~%Decorated versions (d-interval-...): ~d, which call the above~%"
          (count-if #'decorated-p left))
  (format t "Scaffolding helpers: ~d (replace only as you need to)~%"
          (count-if (lambda (n) (not (or (public-p n) (decorated-p n)))) left)))
