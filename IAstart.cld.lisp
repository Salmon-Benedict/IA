#|
IAstart.cld.lisp: start IA (interval arithmetic) in Maxima.

In Maxima, from the IA folder:

    load("IAstart.cld.lisp")$

or from anywhere, with the full path:

    load("/path/to/IA/IAstart.cld.lisp")$

This loads everything IA needs: intervalA-ops.cld.lisp, which loads the
library (ia.cld.lisp: Claude's scaffolding, then Stewart Breier's
intervals.lsp and lisp-h.lsp), the named functions, the operators, the
IEEE 1788 functions and the complex shapes (imagine.lsp); then the way IA
joins Maxima's + * ^: prototype 2 (ia-core.cld.lisp) if this Maxima has the
number-like hook, otherwise the old way (old-way.cld.lisp).  The files are
found in the folder this file is in, whatever Maxima's current folder is.
Loading it again is harmless.

Written by Claude (an AI) for Stewart Breier's interval package.
|#

;;; Which way IA is joined to Maxima's + * ^:
;;;   :auto         prototype 2 (ia-core.cld.lisp) if this Maxima has the
;;;                 number-like hook, otherwise the old way (old-way.cld.lisp)
;;;   :prototype-2  the same as :auto
;;;   :old-way      the old way, always
;;; Set it before loading, e.g.  :lisp (defparameter cl-user::*ia-way* :old-way)
(defvar cl-user::*ia-way* :auto)

(if (find-package "MAXIMA")
    (progn
      ;; SBCL's style warnings while compiling are for developers; hide them
      (handler-bind ((style-warning #'muffle-warning))
        (load (merge-pathnames "Claude-code/intervalA-ops.cld.lisp" *load-truename*))
        (let* ((hook (fboundp (find-symbol "REGISTER-NUMBER-LIKE" "MAXIMA")))
               (way (if (and hook (member cl-user::*ia-way* '(:auto :prototype-2)))
                        "ia-core.cld.lisp"
                        "old-way.cld.lisp")))
          (when (and (eq cl-user::*ia-way* :prototype-2) (not hook))
            (format t "~&IA: this Maxima has no number-like hook, so IA uses the old way.~%"))
          (load (merge-pathnames (concatenate 'string "Claude-code/" way) *load-truename*))
          (format t "~&IA joined to Maxima's + * ^ by ~a~%"
                  (if (string= way "ia-core.cld.lisp")
                      "Maxima's number-like hook (prototype 2)"
                      "IA's own simplifiers (the old way)"))))
      (format t "~&IA loaded. Try: ia(1,2) + ia(3,4);~%~
                 ia_ops: false$ turns the interval operators off; ia_ops: true$ on.~%"))
    (format t "~&IAstart.cld.lisp is for Maxima: in Maxima, type load(\"IAstart.cld.lisp\")$~%"))
