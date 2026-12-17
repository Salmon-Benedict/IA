
      (defun inf-p (&rest n)
  "Returns T if any argument in n is 'inf or 'minf.
n: the values to check."
  (if (some (lambda (x) (or (eq x 'inf) (eq x 'minf))) n)
      t
      nil))