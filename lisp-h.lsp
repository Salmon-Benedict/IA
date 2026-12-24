
  (defun inf-p (&rest n)
  "Returns T if any argument in n is 'inf or 'minf.
n: the values to check."
  (if (some (lambda (x) (or (eq x 'inf) (eq x 'minf))) n)
      t
      nil))

  (defun any (c &rest args)
  "Returns t if any parameters match condition c, otherwise nil."
    (if (some (lambda (x) (equal x c)) args) t nil))


