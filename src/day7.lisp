(in-package #:aoc2026)

#+cli
(defparameter *lines* (read-lines-from-file "data/7.txt"))
#-cli
(defparameter *lines* (read-lines-from-string "A is at 10606,13707
B is +17,-161 from A
C is -91,+60 from D
E is at 10379,13888
G is +0,-0 from H
SHOVEL is between F and C
F is at 9960,13817
D is between E and B"))

(defparameter *data* nil)
(defparameter *answer* nil)

;; read data

(defparameter *data-orig*
  (let (results)
    (loop for line in *lines* do
      (let (match values)
	(cond
	  ((multiple-value-setq (match values) (ppcre:scan-to-strings "^(\\S+)\\s+is at\\s+(\\d+),(\\d+)$" line))
	   (push (list :absolute (elt values 0)
		       (parse-integer (elt values 1))
		       (parse-integer (elt values 2)))
		 results))
	  ((multiple-value-setq (match values) (ppcre:scan-to-strings "^(\\S+)\\s+is\\s+([+-]\\d+),([+-]\\d+)\\s+from\\s+(\\S+)$" line))
	   (push (list :relative (elt values 0)
		       (parse-integer (elt values 1))
		       (parse-integer (elt values 2))
		       (elt values 3))
		 results))
	  ((multiple-value-setq (match values) (ppcre:scan-to-strings "^(\\S+)\\s+is between\\s+(\\S+)\\s+and\\s+(\\S+)$" line))
	   (push (list :between (elt values 0)
		       (elt values 1)
		       (elt values 2))
		 results))
	  (t (error "unreachable")))))
    results))

(setf *data*
      (let (results)
	(loop for line in *lines* do
	  (let (match values)
	    (cond
	      ((multiple-value-setq (match values) (ppcre:scan-to-strings "^(\\S+)\\s+is at\\s+(\\d+),(\\d+)$" line))
	       (push (list :absolute (elt values 0)
			   (parse-integer (elt values 1))
			   (parse-integer (elt values 2)))
		     results))
	      ((multiple-value-setq (match values) (ppcre:scan-to-strings "^(\\S+)\\s+is\\s+([+-]\\d+),([+-]\\d+)\\s+from\\s+(\\S+)$" line))
	       (push (list :relative (elt values 0)
			   (parse-integer (elt values 1))
			   (parse-integer (elt values 2))
			   (elt values 3))
		     results)
	       (push (list :relative (elt values 3)
			   (- (parse-integer (elt values 1)))
			   (- (parse-integer (elt values 2)))
			   (elt values 0))
		     results))
	      ((multiple-value-setq (match values) (ppcre:scan-to-strings "^(\\S+)\\s+is between\\s+(\\S+)\\s+and\\s+(\\S+)$" line))
	       (push (list :between (elt values 0)
			   (elt values 1)
			   (elt values 2))
		     results)
	       (push (list :after (elt values 2)
			   (elt values 0)
			   (elt values 1))
		     results)
	       (push (list :before (elt values 1)
			   (elt values 0)
			   (elt values 2))
		     results))
	      (t (error "unreachable")))))
	results))

(defun all-variables ()
  (let (variables)
    (loop for rule in *data* do
      (ecase (car rule)
	(:absolute (pushnew (cadr rule) variables :test #'string=))
	(:relative
	 (pushnew (cadr rule) variables :test #'string=)
	 (pushnew (nth 4 rule) variables :test #'string=))
	(:between
	 (pushnew (cadr rule) variables :test #'string=)
	 (pushnew (nth 2 rule) variables :test #'string=)
	 (pushnew (nth 3 rule) variables :test #'string=))
	(:after nil)
	(:before nil)))
    variables))

(defmacro is-known (val)
  `(assoc ,val knowns :test #'string=))

(defmacro build-rule (check-list &body body)
  `(let ((existing (is-known (cadr rule))))
     (unless (or existing ,@(loop for c in check-list collect `(not (is-known (nth ,c rule)))))
       (setq progress t))
     (unless (or ,@(loop for c in check-list collect `(not (is-known (nth ,c rule)))))
       ,@body)))

(defmacro set-known (key pos)
  `(if (and existing (not (equal (cdr existing) ,pos)))
       (return-from solve :invalid)
       (push (cons ,key ,pos) knowns)))

(defun solve (rules)
  (let (knowns)
    (loop with progress = t while progress do
      (setq progress nil)
      (loop for rule in rules do
	(ecase (car rule)
	  (:absolute
	   (build-rule nil
	     (let ((key (cadr rule))
		   (pos (cddr rule)))
	       (set-known key pos))))
	  (:relative
	   (build-rule
	       (4)
	     (destructuring-bind (key dx dy other) (cdr rule)
	       (destructuring-bind (pos-x pos-y) (cdr (assoc other knowns :test #'string=))
		 (let* ((n-x (+ pos-x dx))
			(n-y (+ pos-y dy))
			(n-pos (list n-x n-y)))
		   (set-known key n-pos))))))
	  (:between
	   (build-rule (2 3)
	     (destructuring-bind (key o1 o2) (cdr rule)
	       (destructuring-bind (pos-x-1 pos-y-1) (cdr (assoc o1 knowns :test #'string=))
		 (destructuring-bind (pos-x-2 pos-y-2) (cdr (assoc o2 knowns :test #'string=))
		   (let* ((n-x (/ (+ pos-x-1 pos-x-2) 2))
			  (n-y (/ (+ pos-y-1 pos-y-2) 2))
			  (n-pos (list n-x n-y)))
		     (set-known key n-pos)))))))
	  (:after
	   (build-rule (2 3)
	     (destructuring-bind (key o1 o2) (cdr rule)
	       (destructuring-bind (pos-x-1 pos-y-1) (cdr (assoc o1 knowns :test #'string=))
		 (destructuring-bind (pos-x-2 pos-y-2) (cdr (assoc o2 knowns :test #'string=))
		   (let* ((n-x (- (* 2 pos-x-1) pos-x-2))
			  (n-y (- (* 2 pos-y-1) pos-y-2))
			  (n-pos (list n-x n-y)))
		     (set-known key n-pos)))))))
	  (:before
	   (build-rule (2 3)
	     (destructuring-bind (key o1 o2) (cdr rule)
	       (destructuring-bind (pos-x-1 pos-y-1) (cdr (assoc o1 knowns :test #'string=))
		 (destructuring-bind (pos-x-2 pos-y-2) (cdr (assoc o2 knowns :test #'string=))
		   (let* ((n-x (- (* 2 pos-x-1) pos-x-2))
			  (n-y (- (* 2 pos-y-1) pos-y-2))
			  (n-pos (list n-x n-y)))
		     (set-known key n-pos))))))))))
    (let ((unknowns
	    (loop with unknowns = (all-variables)
		  for k in knowns do
		    (setf unknowns (delete (car k) unknowns :test #'string=))
		  finally (return unknowns))))
      (values knowns unknowns))))

(setf *answer* (assoc "SHOVEL" (solve *data*) :test #'string=))

(format t "part1: ~A~%" *answer*)

;; part 2

(defun build-variables-all ()
  (loop with results for d in *data* do
    (ecase (car d)
      (:absolute (pushnew (nth 1 d) results :test #'string=))
      (:relative
       (pushnew (nth 1 d) results :test #'string=)
       (pushnew (nth 4 d) results :test #'string=))
      (:between (pushnew (nth 1 d) results :test #'string=)
       (pushnew (nth 2 d) results :test #'string=)
       (pushnew (nth 3 d) results :test #'string=))
      (:before nil)
      (:after nil))
	finally (return results)))

(defun zeros (n)
  (loop for x below n collect 0))

(defun build-axb (type)
    (let* ((variables (build-variables-all))
	   (m (length variables))
	   (rules (copy-list *data-orig*))
	   matrix
	   rhs)
      (flet ((v-idx (v)
	       (position v variables :test #'string=)))
	(loop for d in rules do
	  (ecase (car d)
	    (:absolute
	     (let ((pos (v-idx (nth 1 d))))
	       (when pos
		 ;; 2 for x, 3 for y
		 (let ((row (zeros m)))
		   (setf (nth pos row) 1)
		   (push (nth (ecase type (:x 2) (:y 3)) d) rhs)
		   (push row matrix)))))
	    (:relative
	     (let ((pos (v-idx (nth 1 d)))
		   (pos2 (v-idx (nth 4 d))))
	       (when (or pos pos2)
		 (assert (and pos pos2)))
	       (when (and pos pos2)
		 ;; 2 for x, 3 for y
		 (let ((row (zeros m)))
		   (setf (nth pos row) 1
			 (nth pos2 row) -1)
		   (push (nth (ecase type (:x 2) (:y 3)) d) rhs)
		   (push row matrix)))))
	    (:between
	     (let ((pos (v-idx (nth 1 d)))
		   (pos2 (v-idx (nth 2 d)))
		   (pos3 (v-idx (nth 3 d))))
	       (when (or pos pos2 pos3)
		 (assert (and pos pos2 pos3)))
	       (when (and pos pos2 pos3)
		 (let ((row (zeros m)))
		   (setf (nth pos row) 2
			 (nth pos2 row) -1
			 (nth pos3 row) -1)
		   (push 0 rhs)
		   (push row matrix))))))))
      (values matrix variables rhs)))

(defun fg-pseudoinverse (type)
  (multiple-value-bind (matrix variables rhs) (build-axb type)
    (let ((mat (make-array (list (length matrix) (length (car matrix)))
			   :initial-contents matrix)))
      (multiple-value-bind (f-mat g-mat) (fg-factor mat)
	(let ((f-pinv (mult-mat (inverse-mat (mult-mat (transpose-mat f-mat) f-mat)) (transpose-mat f-mat)))
	      (g-pinv (mult-mat (transpose-mat g-mat) (inverse-mat (mult-mat g-mat (transpose-mat g-mat))))))
	  (mult-mat g-pinv f-pinv))))))

(defparameter *a-x-pinv* (fg-pseudoinverse :x))
(defparameter *a-y-pinv* (fg-pseudoinverse :y))

(defun fg-solve (type inv)
  (multiple-value-bind (matrix variables rhs) (build-axb type)
  (let ((mat (make-array (list (length rhs) 1)
			 :initial-contents (loop for e in rhs collect (list e))))
	(x-pos (position "X" variables :test #'string=)))
    (aref (mult-mat inv mat) x-pos 0))))

(format t "part2: ~A,~A~%" (fg-solve :x *a-x-pinv*) (fg-solve :y *a-y-pinv*))
