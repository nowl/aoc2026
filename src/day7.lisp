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
		     results))
	      ((multiple-value-setq (match values) (ppcre:scan-to-strings "^(\\S+)\\s+is between\\s+(\\S+)\\s+and\\s+(\\S+)$" line))
	       (push (list :between (elt values 0)
			   (elt values 1)
			   (elt values 2))
		     results))
	      (t (error "unreachable")))))
	results))

;; part 1

 ; => ((:BETWEEN "D" "E" "B") (:ABSOLUTE "F" 9960 13817) (:BETWEEN "SHOVEL" "F" "C")
 ; (:RELATIVE "G" 0 0 "H") (:ABSOLUTE "E" 10379 13888) (:RELATIVE "C" -91 60 "D")
 ; (:RELATIVE "B" 17 -161 "A") (:ABSOLUTE "A" 10606 13707))

(defmacro is-known (val)
  `(assoc ,val knowns :test #'string=))

(defun solve (target)
  (let (knowns)
    (loop with progress = t while progress do
      (setq progress nil)
      (loop for rule in *data* do
	(ecase (car rule)
	  (:absolute
	   (unless (is-known (cadr rule))
	     (setq progress t)
	     (let ((key (cadr rule))
		   (pos (cddr rule)))
	       (when (string= key target)
		 (return-from solve (values pos knowns)))
	       (push (cons key pos) knowns))))
	  (:relative
	   (unless (or (is-known (cadr rule)) (not (is-known (nth 4 rule))))
	     (setq progress t)
	     (destructuring-bind (key dx dy other) (cdr rule)
	       (destructuring-bind (pos-x pos-y) (cdr (assoc other knowns :test #'string=))
		 (let* ((n-x (+ pos-x dx))
			(n-y (+ pos-y dy))
			(n-pos (list n-x n-y)))
		   (push (cons key n-pos) knowns)
		   (when (string= key target)
		     (return-from solve (values n-pos knowns))))))))
	  (:between (unless (or (is-known (cadr rule))
				(not (is-known (nth 2 rule)))
				(not (is-known (nth 3 rule))))
	     (setq progress t)
	     (destructuring-bind (key o1 o2) (cdr rule)
	       (destructuring-bind (pos-x-1 pos-y-1) (cdr (assoc o1 knowns :test #'string=))
		 (destructuring-bind (pos-x-2 pos-y-2) (cdr (assoc o2 knowns :test #'string=))
		   (let* ((n-x (/ (+ pos-x-1 pos-x-2) 2))
			  (n-y (/ (+ pos-y-1 pos-y-2) 2))
			  (n-pos (list n-x n-y)))
		     (push (cons key n-pos) knowns)
		     (when (string= key target)
		       (return-from solve (values n-pos knowns))))))))))))
    (values nil knowns)))

(setf *answer* (solve "SHOVEL"))

(format t "part1: ~A~%" *answer*)

;; part 2

(solve "X")

(format t "part2: ~A~%" *answer*)

