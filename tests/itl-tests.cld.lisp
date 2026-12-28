;;; Run ITF1788 .itl cases against intervals.lsp (bare, undecorated cases only).
;;; Written by Claude (an AI).
;;;
;;; The test files are not part of this repo (https://github.com/oheim/ITF1788).
;;; Clone it anywhere, then from this folder:
;;;   sbcl --script itl-tests.cld.lisp /path/to/ITF1788/
;;;
;;; exact = matches; wider = contains the expected interval but is looser;
;;; WRONG = misses part of it, or should be empty; error = Lisp error.

(load (merge-pathnames "../Claude-code/ia.cld.lisp" *load-truename*))   ; the library (core migrated from intervals.lsp)

(defparameter *itl*
  (let ((dir (second sb-ext:*posix-argv*)))
    (unless dir
      (format t "Usage: sbcl --script itl-tests.cld.lisp /path/to/ITF1788/~%")
      (sb-ext:exit :code 1))
    (concatenate 'string (string-right-trim "/" dir) "/itl/")))

(defun parse-hex (s)            ; [-]0X1.ABCP+n  ->  exact rational
  (let* ((neg (char= (char s 0) #\-))
         (start (+ 2 (if (member (char s 0) '(#\- #\+)) 1 0)))
         (p (position #\p s :test #'char-equal))
         (digits (subseq s start p))
         (dot (position #\. digits))
         (mant (parse-integer (remove #\. digits) :radix 16))
         (places (if dot (- (length digits) dot 1) 0))
         (ex (parse-integer s :start (1+ p))))
    (* (if neg -1 1) mant (expt 16 (- places)) (expt 2 ex))))

(defun parse-num (s)
  (let ((s (string-trim " " s)))
    (cond ((string-equal s "infinity") 'inf)
          ((string-equal s "+infinity") 'inf)
          ((string-equal s "-infinity") 'minf)
          ((search "0x" s :test #'char-equal) (coerce (parse-hex s) 'double-float))
          (t (let ((*read-default-float-format* 'double-float) (*read-eval* nil))
               (coerce (read-from-string s) 'double-float))))))

(defun parse-interval (s)       ; text inside [ ]
  (cond ((string-equal s "empty") (list nil nil))
        ((string-equal s "entire") (list 'minf 'inf))
        (t (let ((c (position #\, s)))
             (list (parse-num (subseq s 0 c)) (parse-num (subseq s (1+ c))))))))

(defun intervals-in (line)
  (loop for open = (position #\[ line) then (position #\[ line :start close)
        while open
        for close = (position #\] line :start open)
        collect (parse-interval (string-trim " " (subseq line (1+ open) close)))))

(defun le (x y) (or (eq x 'minf) (eq y 'inf)
                    (and (numberp x) (numberp y) (<= x y))))
(defun same (x y) (if (and (numberp x) (numberp y)) (= x y) (eq x y)))

(defun judge (ours want)
  (let ((w-empty (null (first want)))
        (o-empty (or (null ours) (null (first ours)))))
    (cond ((and w-empty o-empty) :exact)
          ((or w-empty o-empty) :wrong)
          ((and (same (first ours) (first want)) (same (second ours) (second want))) :exact)
          ((and (le (first ours) (first want)) (le (second want) (second ours))) :wider)
          (t :wrong))))

(defparameter *ops*
  (list (list "add" #'interval-add) (list "sub" #'interval-sub)
        (list "mul" #'interval-multiply) (list "div" #'interval-div)
        (list "recip" #'interval-recip) (list "sqr" #'interval-sqr)
        (list "intersection" #'interval-intersect) (list "convexHull" #'interval-hull)))

(defparameter *tally* (make-hash-table :test #'equal))
(defparameter *samples* (make-hash-table :test #'equal))

(dolist (file '("libieeep1788_elem.itl" "libieeep1788_set.itl"))
  (with-open-file (in (concatenate 'string *itl* file))
    (let (decorated)
      (loop for line = (read-line in nil) while line do
        (let* ((text (string-trim '(#\Space #\Tab) line))
               (sp (position #\Space text))
               (name (and sp (subseq text 0 sp)))
               (op (and name (assoc name *ops* :test #'string=))))
          (cond ((and name (string= name "testcase")) (setf decorated (search "_dec" text)))
                ((and op (not decorated))
                 (let* ((ivs (intervals-in text))
                        (args (apply #'append (butlast ivs)))
                        (want (car (last ivs)))
                        (result (handler-case
                                    (let ((*standard-output* (make-broadcast-stream)))
                                      (judge (apply (second op) args) want))
                                  (serious-condition () :error)))
                        (key (list name (if (member nil args) "empty-in" "normal") result)))
                   (incf (gethash key *tally* 0))
                   (when (< (length (gethash key *samples*)) 3)
                     (push text (gethash key *samples*))))))))))) 

(format t "~%~14a ~9a ~6a ~6a ~6a ~6a~%" "op" "inputs" "exact" "wider" "WRONG" "error")
(dolist (op *ops*)
  (dolist (kind '("normal" "empty-in"))
    (let ((row (mapcar (lambda (r) (gethash (list (first op) kind r) *tally* 0))
                       '(:exact :wider :wrong :error))))
      (when (some #'plusp row)
        (format t "~14a ~9a ~{~6d ~}~%" (first op) kind row)))))

(format t "~%Samples of non-empty-input failures:~%")
(dolist (op *ops*)
  (dolist (r '(:wrong :error))
    (dolist (s (gethash (list (first op) "normal" r) *samples*))
      (format t "~a ~a~%" r s))))
