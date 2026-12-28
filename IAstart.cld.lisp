#|
IAstart.cld.lisp: start IA (interval arithmetic) in Maxima.

In Maxima, from the IA folder:

    load("IAstart.cld.lisp")$

or from anywhere, with the full path:

    load("/path/to/IA/IAstart.cld.lisp")$

This loads everything IA needs: intervalA-ops.cld.lisp, which loads the
library (ia.cld.lisp: Claude's scaffolding, then Stewart Breier's
intervals.lsp and lisp-h.lsp), the named functions, the operators, the
IEEE 1788 functions and the complex shapes (imagine.lsp).  The files are
found in the folder this file is in, whatever Maxima's current folder is.
Loading it again is harmless.

Written by Claude (an AI) for Stewart Breier's interval package.
|#

(if (find-package "MAXIMA")
    (progn
      ;; SBCL's style warnings while compiling are for developers; hide them
      (handler-bind ((style-warning #'muffle-warning))
        (load (merge-pathnames "Claude-code/intervalA-ops.cld.lisp" *load-truename*)))
      (format t "~&IA loaded. Try: ia(1,2) + ia(3,4);~%~
                 ia_ops: false$ turns the interval operators off; ia_ops: true$ on.~%"))
    (format t "~&IAstart.cld.lisp is for Maxima: in Maxima, type load(\"IAstart.cld.lisp\")$~%"))
