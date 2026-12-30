#|
IAstart.cld.lisp in Claude-code/: a shortcut to the IAstart.cld.lisp in the
folder above, so that IA can be started from this folder too:
    load("IAstart.cld.lisp")$
Written by Claude (an AI) for Stewart Breier's interval package.
|#

(load (merge-pathnames "../IAstart.cld.lisp" *load-truename*))
