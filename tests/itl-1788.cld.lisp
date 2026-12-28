;;; Run the ITF1788 test suite against the IEEE 1788 functions in intervalsC.cld.lisp.
;;; Written by Claude (an AI).
;;;
;;; The test files are not part of this repo (https://github.com/oheim/ITF1788).
;;; Clone it anywhere, then from this folder:
;;;   sbcl --script itl-1788.cld.lisp /path/to/ITF1788/
;;; Add  verbose  after the path to list every failure.
;;;
;;; Each test line is  operation arguments = expected ;
;;; exact  = the same answer;  wider = an interval that contains the expected
;;; one but is looser;  narrower = inside the expected interval (tighter than
;;; the suite's answer: right only if it still contains the true set, which
;;; the suite cannot tell; these are listed for checking by other means);
;;; WRONG = misses part of it, or a wrong value;
;;; error = a Lisp error;  skip = an operation or form not handled here.
;;; signal = the right value, but not the exception the test expects (or one
;;; it does not expect).
;;; (itl-tests.cld.lisp runs the suite's bare cases on the core library's operations.)

(load (merge-pathnames "../Claude-code/ia.cld.lisp" *load-truename*))

(defparameter *args* (rest sb-ext:*posix-argv*))
(defparameter *itl*
  (let ((dir (first *args*)))
    (unless dir
      (format t "Usage: sbcl --script itl-1788.cld.lisp /path/to/ITF1788/ [verbose]~%")
      (sb-ext:exit :code 1))
    (concatenate 'string (string-right-trim "/" dir) "/itl/")))
(defparameter *verbose* (member "verbose" *args* :test #'string-equal))

;;; Reading the values

(defun parse-hex (s)
  "The exact rational of a hexadecimal float written [-]0x1.abcp+n, as in the
test files."
  (let* ((neg (char= (char s 0) #\-))
         (start (+ 2 (if (member (char s 0) '(#\- #\+)) 1 0)))
         (p (position #\p s :test #'char-equal))
         (digits (subseq s start p))
         (dot (position #\. digits))
         (mant (parse-integer (remove #\. digits) :radix 16))
         (places (if dot (- (length digits) dot 1) 0))
         (ex (parse-integer s :start (1+ p))))
    (* (if neg -1 1) mant (expt 16 (- places)) (expt 2 ex))))

(defun parse-decimal (s)
  "The exact rational of a decimal number written like -1.5e-3."
  (let* ((s (string-left-trim "+" s))
         (neg (and (plusp (length s)) (char= (char s 0) #\-)))
         (s (string-left-trim "-" s))
         (e (position #\e s :test #'char-equal))
         (mant (subseq s 0 e))
         (ex (if e (parse-integer s :start (1+ e)) 0))
         (dot (position #\. mant))
         (digits (remove #\. mant))
         (places (if dot (- (length mant) dot 1) 0)))
    (* (if neg -1 1) (if (string= digits "") 0 (parse-integer digits))
       (expt 10 (- ex places)))))

(defun parse-num (s)
  "A number as written in the tests, as a double (or inf / minf / nan)."
  (let ((s (string-trim " " s)))
    (cond ((member s '("infinity" "+infinity" "inf" "+inf") :test #'string-equal) 'inf)
          ((member s '("-infinity" "-inf") :test #'string-equal) 'minf)
          ((string-equal s "nan") 'nan)
          ((search "0x" s :test #'char-equal) (cl:float (parse-hex s) 1d0))
          (t (cl:float (parse-decimal s) 1d0)))))

(defun parse-interval (s)
  "The interval written inside [ ]: empty, entire, nai, a pair lo,hi, or one
value v for [v,v]."
  (let ((s (string-trim " " s)))
    (cond ((string-equal s "empty") (list nil nil))
          ((string-equal s "entire") (list 'minf 'inf))
          ((string-equal s "nai") :nai)
          (t (let ((c (position #\, s)))
               (if c
                   (list (parse-num (subseq s 0 c)) (parse-num (subseq s (1+ c))))
                   (let ((v (parse-num s))) (list v v))))))))

(defun tokens (text)
  "Split one side of a test into tokens: (:interval lo hi dec), (:string s),
(:list values...), or (:word w)."
  (let ((i 0) (n (length text)) (out nil))
    (loop
      (loop while (and (< i n) (member (char text i) '(#\Space #\Tab))) do (incf i))
      (when (>= i n) (return (nreverse out)))
      (let ((c (char text i)))
        (cond ((char= c #\[)
               (let* ((close (position #\] text :start i))
                      (iv (parse-interval (subseq text (1+ i) close)))
                      (j (1+ close)) (dec nil))
                 (when (and (< j n) (char= (char text j) #\_))
                   (let ((e (or (position #\Space text :start j) n)))
                     (setf dec (subseq text (1+ j) e) j e)))
                 (push (list :interval iv dec) out)
                 (setf i j)))
              ((char= c #\")
               (let ((close (position #\" text :start (1+ i))))
                 (push (list :string (subseq text (1+ i) close)) out)
                 (setf i (1+ close))))
              ((char= c #\{)
               (let ((close (position #\} text :start i)))
                 (push (cons :list (mapcar #'parse-num
                                           (mapcar (lambda (x) (string-trim " " x))
                                                   (split-commas (subseq text (1+ i) close)))))
                       out)
                 (setf i (1+ close))))
              (t (let ((e (or (position-if (lambda (ch) (member ch '(#\Space #\Tab))) text :start i) n)))
                   (push (list :word (subseq text i e)) out)
                   (setf i e))))))))

(defun split-commas (s)
  "The pieces of the string S between commas."
  (loop for start = 0 then (1+ pos)
        for pos = (position #\, s :start start)
        collect (subseq s start pos)
        while pos))

;;; Judging

(defun le (x y)
  "x <= y for test ends that may be inf or minf."
  (or (eq x 'minf) (eq y 'inf)
                    (and (numberp x) (numberp y) (<= x y))))
(defun same (x y)
  "Are the test ends X and Y equal (numbers by =, inf and minf by eq)?"
  (if (and (numberp x) (numberp y)) (= x y) (eq x y)))

(defun judge-interval (ours want)
  "Compare our interval OURS with the expected WANT: :exact, :wider (encloses
it), :narrower (inside it, so wrong for an enclosure but listed apart), or
:wrong."
  (let ((w-empty (null (first want)))
        (o-empty (or (null ours) (null (first ours)))))
    (cond ((and w-empty o-empty) :exact)
          ((or w-empty o-empty) :wrong)
          ((and (same (first ours) (first want)) (same (second ours) (second want))) :exact)
          ((and (le (first ours) (first want)) (le (second want) (second ours))) :wider)
          ((and (le (first want) (first ours)) (le (second ours) (second want))) :narrower)
          (t :wrong))))

(defun judge-value (ours want)
  "Compare our value OURS (number, boolean or symbol) with the expected WANT:
:exact or :wrong."
  (cond ((and (numberp ours) (numberp want)) (if (= ours want) :exact :wrong))
        ((equal ours want) :exact)
        (t :wrong)))

;;; The operations.  Each entry: name, function, argument kinds.
;;;   i = an interval (two arguments lo hi), n = a number, k = an integer,
;;;   s = a string, l = a list of numbers.
;;; Result kinds: i = interval, ii = two intervals, v = value (number, boolean,
;;; symbol), vv = two values.

(defparameter *ops* nil)
(defmacro op (name fn args result)
  "Add the operation NAME to the table *ops*: its function FN, argument kinds
ARGS and result kind RESULT."
  `(push (list ,name ,fn ',args ',result) *ops*))

(defun boolean-word (w)
  "true as t, false as nil; any other word as :none."
  (cond ((string-equal w "true") t) ((string-equal w "false") nil) (t :none)))

(defun want-value (tok)
  "An expected value: number, boolean, nan, or a symbol such as before."
  (let ((w (second tok)))
    (cond ((not (eq (boolean-word w) :none)) (boolean-word w))
          ((ignore-errors (parse-num w)))
          (t (intern (string-upcase w) :keyword)))))

(defun dec-symbol (text)
  "The decoration named by TEXT (com, dac, def, trv, ill) as the library's
symbol."
  (intern (string-upcase text) (symbol-package 'nai)))

(defun dec-arg (tok)
  "A decorated interval (lo hi dec) from a token; [nai] -> NaI; no suffix ->
(lo hi nil)."
  (if (eq (second tok) :nai)
      (nai)
      (let ((lo (first (second tok))) (hi (second (second tok))))
        (if (third tok)
            (list lo hi (dec-symbol (third tok)))
            (new-dec lo hi)))))

(defun judge-decorated (ours want-tok)
  "Judge a decorated result against a wanted token: the interval as in
judge-interval, and the decoration must match (else WRONG)."
  (cond ((eq (second want-tok) :nai) (if (nai-p ours) :exact :wrong))
        ((nai-p ours) :wrong)
        (t (let ((j (judge-interval (list (first ours) (second ours)) (second want-tok))))
             (if (or (null (third want-tok))
                     (eq (third ours) (dec-symbol (third want-tok))))
                 j
                 :wrong)))))

(defparameter *dops* nil "Decorated versions: name, function, kinds, result.")
(defmacro dop (name fn args result)
  "Add the decorated operation NAME to the table *dops*, as op does for *ops*."
  `(push (list ,name ,fn ',args ',result) *dops*))

(defun decorated-entry (entry)
  "For a bare operation with interval results, its decorated entry; for a
value operation, a wrapper that applies it to the interval parts (NaI in
gives NaN or false)."
  (let ((name (first entry)))
    (or (find name *dops* :key #'first :test #'string=)
        (and (member (fourth entry) '(v vv))
             (let ((kinds (third entry)) (fn (second entry)) (res (fourth entry)))
               (list name
                     (lambda (&rest args)
                       (if (some (lambda (x) (and (listp x) (eq (third x) 'ill))) args)
                           (let ((v (apply fn (loop for x in args for k in kinds
                                                    append (if (eq k 'i) (list nil nil) (list x))))))
                             (cond ((eq res 'vv) (list 'nan 'nan))
                                   ((member v '(t nil)) nil)
                                   (t 'nan)))
                           (apply fn (loop for x in args for k in kinds
                                           append (if (eq k 'i)
                                                      (let ((ip (interval-part x)))
                                                        (if ip ip (list nil nil)))
                                                      (list x))))))
                     (mapcar (lambda (k) (if (eq k 'i) 'd k)) kinds)
                     res))))))

(defun call-op (entry toks)
  "Apply the operation to the argument tokens; returns the result or :skip."
  (let ((args nil))
    (loop for kind in (third entry)
          for tok in toks do
            (ecase kind
              (i (unless (eq (first tok) :interval) (return-from call-op :skip))
                 (when (or (third tok) (eq (second tok) :nai)) (return-from call-op :skip))
                 (setf args (append args (second tok))))
              ((n k) (unless (eq (first tok) :word) (return-from call-op :skip))
               (let ((v (parse-num (second tok))))
                 (setf args (append args (list (if (eq kind 'k) (round v) v))))))
              (d (unless (eq (first tok) :interval) (return-from call-op :skip))
                 (setf args (append args (list (dec-arg tok)))))
              (w (setf args (append args (list (second tok)))))
              (s (setf args (append args (list (second tok)))))
              (l (setf args (append args (list (rest tok)))))))
    (if (/= (length toks) (length (third entry)))
        :skip
        (apply (second entry) args))))

(defparameter *tally* (make-hash-table :test #'equal))
(defparameter *samples* (make-hash-table :test #'equal))

(defun record (name result line)
  "Count RESULT for the operation NAME, and keep the test line LINE as an
example of a failure (the first three, or all with *verbose*)."
  (incf (gethash (list name result) *tally* 0))
  (when (and (member result '(:wrong :error :narrower :signal))
             (or *verbose* (< (length (gethash name *samples*)) 3)))
    (push line (gethash name *samples*))))

(defun run-line (text)
  "Run one test line of the ITF1788 files, 'name args = expected [signal
Name]': find the operation (decorated if the line has decorations), call it,
judge the result, check that the expected exception was signalled, and
record the outcome."
  (let* ((eqpos (search " = " text))
         (lhs (subseq text 0 eqpos))
         (rhs (string-right-trim "; " (subseq text (+ eqpos 3))))
         (sig-pos (search "signal" rhs))
         (want-signal (and sig-pos (string-trim " " (subseq rhs (+ sig-pos 6)))))
         (rhs (if sig-pos (subseq rhs 0 sig-pos) rhs))
         (raised nil)
         (sp (position-if (lambda (c) (member c '(#\Space #\Tab))) lhs))
         (name (subseq lhs 0 sp))
         (entry (find name *ops* :key #'first :test #'string=))
         (toks (tokens (subseq lhs sp)))
         (want (tokens rhs)))
    (let ((decorated (some (lambda (tk) (and (eq (first tk) :interval)
                                             (or (third tk) (eq (second tk) :nai))))
                           (append toks want))))
      (when (and entry decorated (not (member (fourth entry) '(d dd w)))
                 (not (member 'd (third entry))) (not (member 's (third entry))))
        (setf entry (decorated-entry entry))))
    (cond ((null entry) (record name :skip text))
          (t (let ((result
                     (handler-case
                         (let ((ours (let ((*standard-output* (make-broadcast-stream)))
                                       (handler-bind ((interval-exception
                                                        (lambda (c) (push (exception-name c) raised))))
                                         (call-op entry toks)))))
                           (cond ((eq ours :skip) :skip)
                                 ((eq (fourth entry) 'i)
                                  (judge-interval ours (second (first want))))
                                 ((eq (fourth entry) 'd)
                                  (judge-decorated ours (first want)))
                                 ((eq (fourth entry) 'dd)
                                  (let ((a (judge-decorated (first ours) (first want)))
                                        (b (judge-decorated (second ours) (second want))))
                                    (cond ((or (eq a :wrong) (eq b :wrong)) :wrong)
                                          ((and (eq a :exact) (eq b :exact)) :exact)
                                          ((or (eq a :narrower) (eq b :narrower)) :narrower)
                                          (t :wider))))
                                 ((eq (fourth entry) 'w)
                                  (if (string-equal (symbol-name ours) (second (first want)))
                                      :exact :wrong))
                                 ((eq (fourth entry) 'ii)
                                  (let ((a (judge-interval (first ours) (second (first want))))
                                        (b (judge-interval (second ours) (second (second want)))))
                                    (cond ((or (eq a :wrong) (eq b :wrong)) :wrong)
                                          ((and (eq a :exact) (eq b :exact)) :exact)
                                          ((or (eq a :narrower) (eq b :narrower)) :narrower)
                                          (t :wider))))
                                 ((eq (fourth entry) 'vv)
                                  (if (and (eq (judge-value (first ours) (want-value (first want))) :exact)
                                           (eq (judge-value (second ours) (want-value (second want))) :exact))
                                      :exact :wrong))
                                 (t (judge-value ours (want-value (first want))))))
                       (serious-condition () :error))))
               ;; the value is right but the signal is not
               (when (and (member result '(:exact :narrower :wider))
                          (not (equal (and want-signal (list want-signal))
                                      (remove-duplicates raised :test #'string=))))
                 (setf result :signal))
               (record name result text))))))

;;; Table of operations (filled in as functions are written)

(op "pos" #'interval-pos (i) i)
(op "neg" #'interval-neg (i) i)
(op "add" #'interval-add-tight (i i) i)
(op "sub" #'interval-sub-tight (i i) i)
(op "mul" #'interval-mult-tight (i i) i)
(op "div" #'interval-div-tight (i i) i)
(op "recip" #'interval-recip-tight (i) i)
(op "sqr" #'interval-sqr-tight (i) i)
(op "sqrt" #'interval-sqrt (i) i)
(op "fma" #'interval-fma (i i i) i)
(op "pown" #'interval-pown (i k) i)
(op "pow" #'interval-pow (i i) i)
(op "exp" #'interval-exp (i) i)
(op "exp2" #'interval-exp2 (i) i)
(op "exp10" #'interval-exp10 (i) i)
(op "log" #'interval-log (i) i)
(op "log2" #'interval-log2 (i) i)
(op "log10" #'interval-log10 (i) i)
(op "sin" #'interval-sin (i) i)
(op "cos" #'interval-cos (i) i)
(op "tan" #'interval-tan (i) i)
(op "asin" #'interval-asin (i) i)
(op "acos" #'interval-acos (i) i)
(op "atan" #'interval-atan (i) i)
(op "atan2" #'interval-atan2 (i i) i)
(op "sinh" #'interval-sinh (i) i)
(op "cosh" #'interval-cosh (i) i)
(op "tanh" #'interval-tanh (i) i)
(op "asinh" #'interval-asinh (i) i)
(op "acosh" #'interval-acosh (i) i)
(op "atanh" #'interval-atanh (i) i)
(op "sign" #'interval-sign (i) i)
(op "ceil" #'interval-ceil (i) i)
(op "floor" #'interval-floor (i) i)
(op "trunc" #'interval-trunc (i) i)
(op "roundTiesToEven" #'interval-round-ties-to-even (i) i)
(op "roundTiesToAway" #'interval-round-ties-to-away (i) i)
(op "abs" #'interval-abs (i) i)
(op "min" #'interval-min (i i) i)
(op "max" #'interval-max (i i) i)
(op "rootn" #'interval-rootn (i k) i)
(op "intersection" #'interval-intersect (i i) i)
(op "convexHull" #'interval-hull (i i) i)

(op "expm1" #'interval-expm1 (i) i)
(op "logp1" #'interval-logp1 (i) i)
(op "hypot" #'interval-hypot (i i) i)
(op "rSqrt" #'interval-rsqrt (i) i)
(op "cbrt" (lambda (a b) (interval-rootn a b 3)) (i) i)
(op "inf" #'interval-inf (i) v)
(op "sup" #'interval-sup (i) v)
(op "mid" #'interval-mid (i) v)
(op "rad" #'interval-rad (i) v)
(op "midRad" #'interval-mid-rad (i) vv)
(op "wid" #'interval-wid (i) v)
(op "mag" #'interval-mag (i) v)
(op "mig" #'interval-mig (i) v)
(op "isEmpty" #'interval-empty-p (i) v)
(op "isEntire" #'interval-entire-p (i) v)
(op "equal" #'interval-equal-p (i i) v)
(op "subset" #'interval-subset-p (i i) v)
(op "less" #'interval-less-p (i i) v)
(op "precedes" #'interval-precedes-p (i i) v)
(op "interior" #'interval-interior-p (i i) v)
(op "strictLess" #'interval-strict-less-p (i i) v)
(op "strictPrecedes" #'interval-strict-precedes-p (i i) v)
(op "disjoint" #'interval-disjoint-p (i i) v)
(op "isCommonInterval" #'interval-common-p (i) v)
(op "isSingleton" #'interval-singleton-p (i) v)
(op "isMember" #'interval-member-p (n i) v)
(op "overlap" #'interval-overlap (i i) v)
(op "cancelMinus" #'interval-cancel-minus (i i) i)
(op "cancelPlus" #'interval-cancel-plus (i i) i)
(op "sum_nearest" #'interval-sum (l) v)
(op "sum_abs_nearest" #'interval-sum-abs (l) v)
(op "sum_sqr_nearest" #'interval-sum-sqr (l) v)
(op "dot_nearest" #'interval-dot (l l) v)
(op "absRev" #'interval-abs-rev (i) i)
(op "absRevBin" #'interval-abs-rev (i i) i)
(op "sqrRev" #'interval-sqr-rev (i) i)
(op "sqrRevBin" #'interval-sqr-rev (i i) i)
(op "pownRev" #'interval-pown-rev (i k) i)
(op "pownRevBin" (lambda (c1 c2 a b n) (interval-pown-rev c1 c2 n a b)) (i i k) i)
(op "coshRev" #'interval-cosh-rev (i) i)
(op "coshRevBin" #'interval-cosh-rev (i i) i)
(op "sinRev" #'interval-sin-rev (i) i)
(op "sinRevBin" #'interval-sin-rev (i i) i)
(op "cosRev" #'interval-cos-rev (i) i)
(op "cosRevBin" #'interval-cos-rev (i i) i)
(op "tanRev" #'interval-tan-rev (i) i)
(op "tanRevBin" #'interval-tan-rev (i i) i)
(op "mulRevToPair" #'interval-mul-rev-to-pair (i i) ii)
(op "mulRev" #'interval-mul-rev (i i) i)
(op "mulRevTen" #'interval-mul-rev (i i i) i)
(op "powRev1" #'interval-pow-rev1 (i i i) i)
(op "powRev2" #'interval-pow-rev2 (i i i) i)

;;; Decoration functions and constructors (bare and decorated)

(op "newDec" #'new-dec (i) d)
(op "setDec" (lambda (lo hi w) (set-dec lo hi (dec-symbol w))) (i w) d)
(op "intervalPart" #'interval-part (d) i)
(op "decorationPart" #'decoration-part (d) w)
(op "isNaI" #'nai-p (d) v)
(op "b-numsToInterval" #'interval-from-nums (n n) i)
(op "d-numsToInterval" #'d-interval-from-nums (n n) d)
(op "b-textToInterval" #'text-to-interval (s) i)
(op "d-textToInterval" #'d-text-to-interval (s) d)

;;; Decorated versions, used when an argument or the answer is decorated

(dop "pos" #'d-interval-pos (d) d)
(dop "neg" #'d-interval-neg (d) d)
(dop "add" #'d-interval-add (d d) d)
(dop "sub" #'d-interval-sub (d d) d)
(dop "mul" #'d-interval-mult (d d) d)
(dop "div" #'d-interval-div (d d) d)
(dop "recip" #'d-interval-recip (d) d)
(dop "sqr" #'d-interval-sqr (d) d)
(dop "sqrt" #'d-interval-sqrt (d) d)
(dop "rSqrt" #'d-interval-rsqrt (d) d)
(dop "fma" #'d-interval-fma (d d d) d)
(dop "pown" #'d-interval-pown (d k) d)
(dop "pow" #'d-interval-pow (d d) d)
(dop "rootn" #'d-interval-rootn (d k) d)
(dop "cbrt" (lambda (x) (d-interval-rootn x 3)) (d) d)
(dop "hypot" #'d-interval-hypot (d d) d)
(dop "exp" #'d-interval-exp (d) d)
(dop "exp2" #'d-interval-exp2 (d) d)
(dop "exp10" #'d-interval-exp10 (d) d)
(dop "expm1" #'d-interval-expm1 (d) d)
(dop "log" #'d-interval-log (d) d)
(dop "log2" #'d-interval-log2 (d) d)
(dop "log10" #'d-interval-log10 (d) d)
(dop "logp1" #'d-interval-logp1 (d) d)
(dop "sin" #'d-interval-sin (d) d)
(dop "cos" #'d-interval-cos (d) d)
(dop "tan" #'d-interval-tan (d) d)
(dop "asin" #'d-interval-asin (d) d)
(dop "acos" #'d-interval-acos (d) d)
(dop "atan" #'d-interval-atan (d) d)
(dop "atan2" #'d-interval-atan2 (d d) d)
(dop "sinh" #'d-interval-sinh (d) d)
(dop "cosh" #'d-interval-cosh (d) d)
(dop "tanh" #'d-interval-tanh (d) d)
(dop "asinh" #'d-interval-asinh (d) d)
(dop "acosh" #'d-interval-acosh (d) d)
(dop "atanh" #'d-interval-atanh (d) d)
(dop "sign" #'d-interval-sign (d) d)
(dop "ceil" #'d-interval-ceil (d) d)
(dop "floor" #'d-interval-floor (d) d)
(dop "trunc" #'d-interval-trunc (d) d)
(dop "roundTiesToEven" #'d-interval-round-ties-to-even (d) d)
(dop "roundTiesToAway" #'d-interval-round-ties-to-away (d) d)
(dop "abs" #'d-interval-abs (d) d)
(dop "min" #'d-interval-min (d d) d)
(dop "max" #'d-interval-max (d d) d)
(dop "intersection" #'d-interval-intersect (d d) d)
(dop "convexHull" #'d-interval-hull (d d) d)
(dop "cancelMinus" #'d-interval-cancel-minus (d d) d)
(dop "cancelPlus" #'d-interval-cancel-plus (d d) d)
(dop "absRev" #'d-interval-abs-rev (d) d)
(dop "absRevBin" #'d-interval-abs-rev (d d) d)
(dop "sqrRev" #'d-interval-sqr-rev (d) d)
(dop "sqrRevBin" #'d-interval-sqr-rev (d d) d)
(dop "coshRev" #'d-interval-cosh-rev (d) d)
(dop "coshRevBin" #'d-interval-cosh-rev (d d) d)
(dop "sinRev" #'d-interval-sin-rev (d) d)
(dop "sinRevBin" #'d-interval-sin-rev (d d) d)
(dop "cosRev" #'d-interval-cos-rev (d) d)
(dop "cosRevBin" #'d-interval-cos-rev (d d) d)
(dop "tanRev" #'d-interval-tan-rev (d) d)
(dop "tanRevBin" #'d-interval-tan-rev (d d) d)
(dop "pownRev" (lambda (c n) (d-interval-pown-rev c (list 'minf 'inf 'dac) n)) (d k) d)
(dop "pownRevBin" #'d-interval-pown-rev (d d k) d)
(dop "mulRev" #'d-interval-mul-rev (d d) d)
(dop "mulRevTen" #'d-interval-mul-rev (d d d) d)
(dop "mulRevToPair" #'d-interval-mul-rev-to-pair (d d) dd)
(dop "powRev1" #'d-interval-pow-rev1 (d d d) d)
(dop "powRev2" #'d-interval-pow-rev2 (d d d) d)

;;; Run every file

(dolist (path (directory (concatenate 'string *itl* "*.itl")))
  (with-open-file (in path)
    (loop for line = (read-line in nil) while line do
      (let ((text (string-trim '(#\Space #\Tab) line)))
        (when (and (search " = " text)
                   (plusp (length text))
                   (alpha-char-p (char text 0))
                   (not (search "testcase" text)))
          (run-line text))))))

(let ((names (sort (remove-duplicates (loop for k being the hash-keys of *tally* collect (first k))
                                      :test #'string=)
                   #'string<))
      (totals (list 0 0 0 0 0 0 0)))
  (format t "~%~20a ~7a ~7a ~8a ~7a ~7a ~7a ~7a~%" "operation" "exact" "wider" "narrower" "WRONG" "error" "skip" "signal")
  (dolist (nm names)
    (let ((row (mapcar (lambda (r) (gethash (list nm r) *tally* 0))
                       '(:exact :wider :narrower :wrong :error :skip :signal))))
      (setf totals (mapcar #'+ totals row))
      (format t "~20a ~{~7d ~}~%" nm row)))
  (format t "~20a ~{~7d ~}~%" "TOTAL" totals)
  (format t "~%Failures~a:~%" (if *verbose* "" " (up to 3 per operation; add verbose for all)"))
  (dolist (nm names)
    (dolist (s (reverse (gethash nm *samples*)))
      (format t "  ~a~%" s))))
