; vim: set ts=2 sw=2 sts=2 et lisp cc=75 lispwords+=format,loop,aif,defm :
;;; aim: fft.py, in lisp. Bin once at load: rows keep cells, plus a
;;; parallel vector of bin #s. Grow one tree on bins; squash it into
;;; the best fast-and-frugal tree (FFT).
;;; (c) 2026, Tim Menzies <timm@ieee.org>, MIT license
;;; Run: sbcl --script aim.lisp [--key=val ...] [-h|NAME ...]
#+sbcl (declaim (sb-ext:muffle-conditions style-warning)) ; unused args
#+sbcl (unless (find-package :slynk)              ; crash = 1 line, exit
  (setf sb-ext:*invoke-debugger-hook* (lambda (c h) h
    (format t "~&!! ~a~%" c) (sb-ext:exit :code 1 :abort t))))
(unless (find-package :bald)                   ; script: needs lithp
  (load (merge-pathnames "lithp" *load-truename*)))
(in-package :bald)

; ------------------------------------------------------------------------
; config
(defstruct about (file "~/gits/moot/optimize/misc/auto93.csv")
  (seed 1234567891) (leaf 3) (depth 5) (bins 16))

(defvar *k* (make-about))

; ------------------------------------------------------------------------
; structs
(defstruct tbl rows x y)
(defstruct row cells bins)                  ; vectors, one slot per col
(defstruct sums (n 0) (s 0) (s2 0) lo)
(defstruct col at txt num (goal 1) (all (sums)) top bins)
(defstruct node c b (match t) ys yes no)    ; ys: sums of y

; ------------------------------------------------------------------------
; sums: n, sum, sum of squares, lowest; add and subtract
(defun sums (&optional (n 0) (s 0) (s2 0)) (make-sums :n n :s s :s2 s2))

(defun sumsv (n) (coerce (loop :repeat n :collect (sums)) 'vector))

(defm add (sums v)
  (unless (eql v '?)
    (incf $n) (incf $s v) (incf $s2 (* v v)) (setf $lo (min v (or $lo v))))
  self)

(defun adds (vs &optional (s (sums))) (dolist (v vs s) (add s v)))

(defm mix (sums o &optional (k 1))
  (sums (+ $n (* k (sums-n o))) (+ $s (* k (sums-s o)))
        (+ $s2 (* k (sums-s2 o)))))

(defm mu  (sums) (/ $s (max 1 $n)))

(defm sse (sums) (if (plusp $n) (- $s2 (/ (* $s $s) $n)) 0))

(defm sd  (sums) (sqrt (/ (max 0 (sse self)) (max 1 (1- $n)))))

; ------------------------------------------------------------------------
; data: Upper case = num. Ends in + - ! = y; X = skip; else x
(defun row (cells)
  (make-row :cells cells
            :bins (make-array (length cells) :initial-element '?)))

(defun cell (r c) (aref (row-cells r) (col-at c)))

(defun bin# (r c) (aref (row-bins  r) (col-at c)))

(defun col (at txt rows &aux (q (? *k* bins)) h
                (c (make-col :at at :txt txt :bins (sumsv q)
                             :num (upper-case-p (charn txt 0))
                             :goal (if (eql #\- (charn txt)) 0 1))))
  "nums: sums of all values. syms: top = the q-1 commonest"
  (dolist (r rows)
    (let ((v (cell r c))) (if (col-num c) (add (col-all c) v)
                            (unless (eql v '?) (incf (has v h))))))
  (let ((vs (mapcar #'car (sort h #'> :key #'cdr))))
    (setf (col-top c) (subseq vs 0 (min (1- q) (length vs)))))
  c)

(defun tbl (lines &aux (tb (make-tbl :rows (mapcar #'row (cdr lines)))))
  "Name cols, summarize them, then bin every row once"
  (with-slots (rows x y) tb
    (loop :for txt :across (car lines) :for at :from 0
      :for e := (charn txt) :for c := (col at txt rows)
      :unless (eql e #\X)
      :do (if (find e "+-!") (push c y) (push c x)))
    (dolist (r rows tb)
      (dolist (c x)
        (let* ((v (cell r c)) (b (bin c v)))
          (setf (aref (row-bins r) (col-at c)) b)
          (if (and (col-num c) (numberp b))
            (add (aref (col-bins c) b) v)))))))

; ------------------------------------------------------------------------
; bins: 0..q-1 or ?. num: gaussian cdf in q slices; sym: rank in top
(defm norm (col v) "logistic of z ~ gaussian cdf"
  (let ((z (/ (- v (mu $all)) (+ (sd $all) +tiny+))))
    (/ 1 (+ 1 (exp (* -1.7 (max -3 (min 3 z))))))))

(defm bin (col v &aux (q (? *k* bins)))
  (cond ((eql v '?) v)
        ($num (min (1- q) (floor (* q (norm self v)))))
        (t (or (position v $top :test #'equal) (length $top)))))

(defm edge (col b) "num: lowest value above bin b; sym: bin b's value"
  (if $num (loop :for j :from (1+ b) :below (length $bins)
                 :thereis (sums-lo (aref $bins j)))
           (or (nth b $top) "other")))

(defun disty (tb r &aux (n 0) (d 0)) "Distance to heaven: 0 = best"
  (dolist (c (tbl-y tb) (sqrt (/ d (max 1 n))))
    (aif (and (numberp (cell r c)) (norm c (cell r c)))
      (progn (incf n) (incf d (expt (- it (col-goal c)) 2))))))

; ------------------------------------------------------------------------
; grow: cut (c b) = nums bin <= b, syms bin = b; ? always yes
; kid `yes` gets rows whose (yes? ...) eq `match` (t, except in FFTs)
(defun node (ys &optional c b yes no (match t))
  (make-node :ys ys :c c :b b :yes yes :no no :match match))

(defm mu   (node) (mu $ys))

(defm sse  (node) (sse $ys))

(defm size (node) (sums-n $ys))

(defun yes? (r c b &aux (w (bin# r c)))
  (or (eql w '?) (if (col-num c) (<= w b) (= w b))))

(defm kid (node r) (if (eq $match (yes? r $c $b)) $yes $no))

(defun leaf (tr r) (loop :while (node-c tr) :do (setf tr (kid tr r))) tr)

(defm leaves (node)
  (if $c (append (leaves $yes) (leaves $no)) (list self)))

(defun cuts (c rows ys best &aux (q (? *k* bins)) (bins (sumsv (1+ q))))
  "Offer best each (c b), scored by sse either side. ? = slot q"
  (loop :for r :in rows :for v :in ys :for w := (bin# r c)
    :do (add (aref bins (if (eql w '?) q w)) v))
  (loop :with all := (reduce #'mix bins) :and yes := (aref bins q)
    :for b :below q
    :do (setf yes (mix (if (col-num c) yes (aref bins q))
                       (aref bins b)))
    (let ((no (mix all yes -1)))
      (if (<= (? *k* leaf) (min (sums-n yes) (sums-n no)))
        (funcall best (list c b) (+ (sse yes) (sse no)))))))

(defun tree (rows y xs &optional (lvl 0)
                  &aux (ys (mapcar y rows)) (best (argmost #'<)))
  "Grow to *k* depth; each cut leaves least sse"
  (if (< lvl (? *k* depth)) (dolist (c xs) (cuts c rows ys best)))
  (aif (funcall best)
    (flet ((kid (pick)
             (tree (funcall pick (lambda (r) (apply #'yes? r it)) rows)
                   y xs (1+ lvl))))
      (node (adds ys) (car it) (cadr it)
            (kid #'remove-if-not) (kid #'remove-if)))
    (node (adds ys))))

(defm walk (node &optional (lvl 0) test)
  "Nodes, parents first: (lvl test mu n); test = (txt op raw-value)"
  (cons (list lvl test (mu self) (size self))
    (if $c
      (loop :for sub :in (list $yes $no)
        :for op :in (funcall (if $match #'identity #'reverse)
                             (if (col-num $c) '("<" ">=") '("==" "!=")))
        :append (walk sub (1+ lvl)
                      (list (col-txt $c) op (edge $c $b)))))))

; ------------------------------------------------------------------------
; squash: per level, one kid exits as a leaf; keep the best FFT
(defm ffts (node)
  (if (null $c) (list self)
    (loop :for (match out on) :in (list (list nil $no $yes)
                                        (list t   $yes $no))
      :nconc (loop :for rest :in (ffts on)
               :collect (node $ys $c $b (node (node-ys out))
                              rest match)))))

(defun best (tr) "leaf with least mean y"
  (car (stable-sort (leaves tr) #'< :key #'mu)))

(defun lucky (tr) "optimize: best leaf's mean" (mu (best tr)))

(defun mixed (tr &aux (ls (leaves tr))) "regress: leaf sse per row"
  (/ (reduce #'+ (mapcar #'sse ls)) (reduce #'+ (mapcar #'size ls))))

(defun fft (tr &optional (score #'lucky))
  (car (stable-sort (ffts tr) #'< :key score)))

; ------------------------------------------------------------------------
; egs: each (eg-NAME tb tr test y); tr = tree grown on the train half
(defun show (tr)
  (loop :for (lvl test mu n) :in (walk tr)
    :do (format t "~5,2f ~4d  ~{~a~}~:[all~;~:*~{~a ~a ~a~}~]~%"
          mu n (make-list lvl :initial-element "|  ") test)))

(defun found (tr rows y) "mean y of rows landing in tr's best leaf"
  (let ((ys (loop :for r :in rows :when (eq (leaf tr r) (best tr))
              :collect (funcall y r))))
    (format nil "~,2f (~a rows)" (mu (adds ys)) (length ys))))

(defun eg-cuts (tb tr test y) "the values each column may be cut on"
  (dolist (c (tbl-x tb))
    (format t "~10a~{ ~a~}~%" (col-txt c)
      (remove nil (remove-duplicates
                    (loop :for b :below (if (col-num c) (1- (? *k* bins))
                                          (length (col-top c)))
                      :collect (edge c b)))))))

(defun eg-tree (tb tr test y) "per node: mean y, n, then its cut"
  (show tr))

(defun eg-fan (tb tr test y) "every fft in that tree, best first"
  (dolist (f (stable-sort (ffts tr) #'< :key #'lucky))
    (format t "best leaf ~,2f (~a)~%" (lucky f) (size (best f)))))

(defun eg-fft (tb tr test y) "the fft with the best leaf"
  (show (fft tr)))

(defun eg-test (tb tr test y) "unseen rows: all, then what each finds"
  (format t "all  ~,2f (~a rows)~%tree ~a~%fft  ~a~%"
    (mu (adds (mapcar y test))) (length test)
    (found tr test y) (found (fft tr) test y)))

(defun eg-regress (tb tr test y) "unseen rows: mean abs error"
  (flet ((err (f) (mu (adds (loop :for r :in test :collect
                              (abs (- (funcall y r) (mu (leaf f r)))))))))
    (format t "mean ~,3f~%tree ~,3f~%fft, mixed ~,3f~%fft, lucky ~,3f~%"
      (err (node (node-ys tr)))       ; no cuts: guess train's mean
      (err tr) (err (fft tr #'mixed)) (err (fft tr)))))

; ------------------------------------------------------------------------
; main: --key=val sets *k*; NAME runs eg-NAME (none = all, in order)
(defparameter *egs* '("cuts" "tree" "fan" "fft" "test" "regress"))

(defun eg (e &aux (e (string-left-trim "-" e)))
  (find-symbol (string-upcase (format nil "eg-~a" e)) :bald))

(defun eg-h () "this help"
  (format t "sbcl --script aim.lisp [--key=val ...] [-h|NAME ...]~%~%")
  (dolist (s (sb-mop:class-slots (class-of *k*)))
    (let ((k (sb-mop:slot-definition-name s)))
      (format t "  --~(~a~)=~a~%" k (slot-value *k* k))))
  (dolist (e (cons "-h" *egs*))
    (format t "  ~8a ~a~%" e (documentation (eg e) 'function))))

(defun main (args)
  (dolist (a args)
    (aif (position #\= a)
      (setf (slot-value *k* (find-symbol (string-upcase (subseq a 2 it))
                                         :bald))
            (thing (subseq a (1+ it))))))
  (dolist (e (or (remove #\= args :test #'find) *egs*))
    (if (eq (eg e) 'eg-h) (return (eg-h)))
    (format t "~&~%# ~a: ~a~%" (string-left-trim "-" e)
      (documentation (eg e) 'function))
    (srand (? *k* seed))
    (let* ((tb (tbl (csv (? *k* file)))) 
           (rows (shuffle (tbl-rows tb)))
           (y (memo (lambda (r) (disty tb r)))))
      (funcall (eg e) tb
               (tree (loop :for r :in rows :by #'cddr :collect r)
                     y (tbl-x tb))
               (loop :for r :in (cdr rows) :by #'cddr :collect r) y))))

(unless (find-package :slynk) (main (cdr sb-ext:*posix-argv*)))
