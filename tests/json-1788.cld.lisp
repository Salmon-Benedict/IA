;;; Run a JSON file of interval tests against intervalsC.cld.lisp.
;;; Written by Claude (an AI).
;;;
;;;   sbcl --script json-1788.cld.lisp [file.json] [verbose]
;;;
;;; The default file is mpfr-tests.json, whose expected answers come from MPFR
;;; (see mpfr-tests-gen.py, which also describes the format).
;;;
;;; exact = the expected interval;  accurate = wider, but inside the test's
;;; "accurate" answer, if it gives one;  wider = contains the expected one;
;;; WRONG = misses part of it, or is narrower than the tightest answer;
;;; error = a Lisp error;  skip = a function or precision not handled here.

(load (merge-pathnames "../Claude-code/ia.cld.lisp" *load-truename*))

(defparameter *args* (rest sb-ext:*posix-argv*))
(defparameter *verbose* (member "verbose" *args* :test #'string-equal))
(defparameter *file*
  (or (find "verbose" *args* :test-not #'string-equal)
      (merge-pathnames "mpfr-tests.json" *load-truename*)))

;;; A small JSON reader.  Objects become alists with string keys, arrays
;;; become lists, and numbers stay as their text, so none is rounded here.

(defun skip-space (in)
  "Skip white space in the stream IN; return the next character without reading
it."
  (peek-char t in))

(defun read-json (in)
  "Read one JSON value from the stream IN: an object as an alist (key . value),
an array as a list, a string, true as t, false and null as nil, and a number
as its text."
  (case (skip-space in)
    (#\{ (read-json-items in #\} (lambda ()
                                   (skip-space in)
                                   (let ((key (read-json-string in)))
                                     (skip-space in)
                                     (unless (char= (read-char in) #\:) (error "JSON: no colon"))
                                     (cons key (read-json in))))))
    (#\[ (read-json-items in #\] (lambda () (read-json in))))
    (#\" (read-json-string in))
    (t (let ((word (with-output-to-string (out)
                     (loop for c = (peek-char nil in nil nil)
                           while (and c (or (alphanumericp c) (find c "+-.")))
                           do (write-char (read-char in) out)))))
         (cond ((string= word "") (error "JSON: unexpected ~s" (peek-char nil in)))
               ((string= word "true") t)
               ((member word '("false" "null") :test #'string=) nil)
               (t word))))))

(defun read-json-items (in close item)
  "Comma-separated items up to CLOSE, each read by calling ITEM."
  (read-char in)
  (if (char= (skip-space in) close)
      (progn (read-char in) nil)
      (loop collect (funcall item)
            do (skip-space in)
               (let ((c (read-char in)))
                 (cond ((char= c close) (loop-finish))
                       ((char/= c #\,) (error "JSON: unexpected ~s" c)))))))

(defun read-json-string (in)
  "Read a JSON string from IN, from its opening quote to its closing one; a
backslash takes the next character literally."
  (unless (char= (read-char in) #\") (error "JSON: string expected"))
  (with-output-to-string (out)
    (loop for c = (read-char in)
          until (char= c #\")
          do (write-char (if (char= c #\\) (read-char in) c) out))))

(defun field (key object)
  "The value under KEY in the JSON object OBJECT (an alist)."
  (cdr (assoc key object :test #'string=)))

;;; Values

(defun json-end (text)
  "An interval end: the double written in TEXT, or inf / minf."
  (let ((q (or (parse-real-text text) (error "Not a number: ~s" text))))
    (if (symbolp q)
        q
        (let ((x (rat-double q 'down)))
          (unless (and (numberp x) (= (rational x) q)) (error "Not a double: ~a" text))
          x))))

(defun json-interval (object)
  "(lo hi), or (nil nil) for the empty interval (inf above sup)."
  (let ((lo (json-end (field "inf" object))) (hi (json-end (field "sup" object))))
    (if (bad-interval-p lo hi) (list nil nil) (list lo hi))))

;;; Judging

(defun end<= (x y)
  "x <= y for ends that may be inf or minf."
  (or (eq x 'minf) (eq y 'inf) (and (numberp x) (numberp y) (<= x y))))

(defun within-p (a b)
  "Is interval A inside B?  (Neither empty.)"
  (and (end<= (first b) (first a)) (end<= (second a) (second b))))

(defun judge (ours tight accurate)
  "Compare our interval OURS with the expected tightest one TIGHT and, if
given, the accurate one ACCURATE: :exact (equal to TIGHT), :accurate (inside
ACCURATE), :wider (encloses TIGHT), or :wrong."
  (let ((ours (or ours (list nil nil))))
    (cond ((and (null (first ours)) (null (first tight))) :exact)
          ((or (null (first ours)) (null (first tight))) :wrong)
          ((not (within-p tight ours)) :wrong)
          ((within-p ours tight) :exact)
          ((and accurate (first accurate) (within-p ours accurate)) :accurate)
          (t :wider))))

(defparameter *functions*
  (list (cons "add" #'interval-add) (cons "sub" #'interval-sub)
        (cons "mul" #'interval-multiply) (cons "div" #'interval-div)
        (cons "recip" #'interval-recip) (cons "sqr" #'interval-sqr)
        (cons "sqrt" #'interval-sqrt) (cons "rSqrt" #'interval-rsqrt)
        (cons "cbrt" (lambda (a b) (interval-rootn a b 3)))
        (cons "rootn" #'interval-rootn) (cons "pown" #'interval-pown)
        (cons "pow" #'interval-pow) (cons "hypot" #'interval-hypot)
        (cons "exp" #'interval-exp) (cons "exp2" #'interval-exp2)
        (cons "exp10" #'interval-exp10) (cons "expm1" #'interval-expm1)
        (cons "log" #'interval-log) (cons "log2" #'interval-log2)
        (cons "log10" #'interval-log10) (cons "logp1" #'interval-logp1)
        (cons "sin" #'interval-sin) (cons "cos" #'interval-cos)
        (cons "tan" #'interval-tan) (cons "asin" #'interval-asin)
        (cons "acos" #'interval-acos) (cons "atan" #'interval-atan)
        (cons "atan2" #'interval-atan2) (cons "sinh" #'interval-sinh)
        (cons "cosh" #'interval-cosh) (cons "tanh" #'interval-tanh)
        (cons "asinh" #'interval-asinh) (cons "acosh" #'interval-acosh)
        (cons "atanh" #'interval-atanh)))

(defun run-case (test)
  "Two values: the verdict and our answer."
  (let ((f (field (field "function" test) *functions*)) (ours nil))
    (if (or (null f) (not (equal (field "precision" test) "53")))
        :skip
        (handler-case
            (let* ((out (field "output" test))
                   (acc (field "accurate" out)))
              (setf ours (apply f (loop for x in (field "input" test)
                                        append (if (string= (field "type" x) "interval")
                                                   (json-interval x)
                                                   (list (parse-integer (field "val" x)))))))
              (values (judge ours (json-interval (field "tight" out))
                             (and acc (json-interval acc)))
                      ours))
          (serious-condition (c) (values :error (princ-to-string c)))))))

(defparameter *verdicts* '(:exact :accurate :wider :wrong :error :skip))

(let ((tests (with-open-file (in *file*) (read-json in)))
      (names nil) (tally (make-hash-table :test #'equal)) (failures nil))
  (dolist (test tests)
    (let ((name (field "function" test)))
      (pushnew name names :test #'string=)
      (multiple-value-bind (verdict ours) (run-case test)
        (incf (gethash (cons name verdict) tally 0))
        (when (member verdict '(:wider :wrong :error))
          (push (list verdict test ours) failures)))))
  (format t "~12a~{~10@a~}~%" "function" '("exact" "accurate" "wider" "WRONG" "error" "skip"))
  (setf names (sort names #'string<))
  (dolist (name names)
    (format t "~12a~{~10d~}~%" name
            (loop for v in *verdicts* collect (gethash (cons name v) tally 0))))
  (format t "~12a~{~10d~}~%" "TOTAL"
          (loop for v in *verdicts*
                collect (loop for n in names sum (gethash (cons n v) tally 0))))
  (loop for (verdict test ours) in (reverse failures)
        for i from 0
        while (or *verbose* (< i 20))
        do (format t "~%~a ~a~%  input    ~s~%  expected ~s~%  ours     ~s~%" verdict
                   (field "function" test)
                   (loop for x in (field "input" test)
                         collect (or (field "val" x) (list (field "inf" x) (field "sup" x))))
                   (let ((x (field "tight" (field "output" test))))
                     (list (field "inf" x) (field "sup" x)))
                   ours))
  (sb-ext:exit :code (if failures 1 0)))
