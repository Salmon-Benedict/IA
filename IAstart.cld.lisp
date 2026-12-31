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
number-like hook, otherwise the old way (old-way.cld.lisp), unless another
is asked for (below).  intervalA-ops.cld.lisp chooses the way itself, so loading it
alone works too.  The files are
found in the folder this file is in, whatever Maxima's current folder is.
Loading it again is harmless.

Written by Claude (an AI) for Stewart Breier's interval package.
|#

;;; Which way IA is joined to Maxima's + * ^:
;;;   :prototype-3b the default: anything with an interval in it held;
;;;                 simp_intervals(expr) does the interval arithmetic
;;;                 (ia-walk-3b.cld.lisp)
;;;   :auto         prototype 2 (ia-core.cld.lisp) if this Maxima has the
;;;                 number-like hook, otherwise the old way
;;;   :prototype-2  the same as :auto
;;;   :old-way      IA's own + * ^ (old-way.cld.lisp), always
;;;   :prototype-3  Maxima's own + * ^, and simp_intervals(expr) does the
;;;                 interval arithmetic (ia-walk.cld.lisp)
;;; Set it before loading, e.g.  :lisp (defparameter cl-user::*ia-way* :old-way)
;;; and load this file again to switch.
(defvar cl-user::*ia-way* :prototype-3b)

(if (find-package "MAXIMA")
    (progn
      ;; SBCL's style warnings while compiling are for developers; hide them
      (handler-bind ((style-warning #'muffle-warning))
        (load (merge-pathnames "Claude-code/intervalA-ops.cld.lisp" *load-truename*)))
      (format t "~&IA loaded. Try: ~a~%"
              (if (member (symbol-value (find-symbol "$IA_WAY" "MAXIMA"))
                          (list (find-symbol "$PROTOTYPE_3" "MAXIMA")
                                (find-symbol "$PROTOTYPE_3B" "MAXIMA")))
                  "simp_intervals(ia(1,2) + ia(3,4));"
                  "ia(1,2) + ia(3,4);
ia_ops: false$ turns the interval operators off; ia_ops: true$ on.")))
    (format t "~&IAstart.cld.lisp is for Maxima: in Maxima, type load(\"IAstart.cld.lisp\")$~%"))
