;;;; ia.cld.lisp -- loads IA.  Written by Claude (an AI).
;;;;
;;;; Load with  (load "ia.cld.lisp").  Every test file and the Maxima
;;;; interface load IA through this file.
;;;;
;;;; Order:
;;;;   1. intervalsC.cld.lisp   Claude's library: the scaffolding
;;;;   2. intervals.lsp         Stewart Breier's library (it loads lisp-h.lsp)
;;;;
;;;; In Lisp the definition loaded last wins.  So a function in intervals.lsp
;;;; with the same name as one in intervalsC.cld.lisp replaces it everywhere,
;;;; including inside intervalsC.cld.lisp: interval-sum, the decorated
;;;; d-interval-add and Maxima's + all call interval-add by name, and get his.
;;;;
;;;; A replacement keeps the scaffolding's contract: the same name, the same
;;;; arguments, and the same answer: (lo hi), nil for the empty interval, inf
;;;; and minf for infinite ends.  ia-report.cld.lisp lists which functions are
;;;; his and which are still scaffolding.
;;;;
;;;; Loading this file twice does nothing the second time.

(defvar *ia-loaded* nil)

(defun ia-muffle-redefinition (c)
  "Hide the 'redefining X' warnings: replacing is the point.  The warning's
type is implementation-specific, so it is looked up by name."
  (let ((type (and (find-package "SB-KERNEL")
                   (find-symbol "REDEFINITION-WARNING" "SB-KERNEL"))))
    (when (and type (typep c type))
      (muffle-warning c))))

(unless *ia-loaded*
  (setf *ia-loaded* t)
  (let ((here *load-truename*))
    ;; One compilation unit: a function used before it is defined further on
    ;; is reported only if it is still undefined at the end.
    (with-compilation-unit ()
      (handler-bind ((warning #'ia-muffle-redefinition))
        (load (merge-pathnames "intervalsC.cld.lisp" here))
        (load (merge-pathnames "../SJB-code/intervals.lsp" here))))))
