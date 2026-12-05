(in-package #:aoc2026)

#+cli
(defparameter *lines* (read-lines-from-file "data/4.txt"))
#-cli
(defparameter *lines* (read-lines-from-string "rgbrgbrgbr
?rv
o??v???y
??bg?v??
??b?????
???"))

(defparameter *data* nil)
(defparameter *answer* nil)

;; read data
(setf *data*
      (loop for line in *lines* collect (coerce line 'list)))

;; part 1
(defun match-equal (a-list b-list)
  (loop for a in a-list
	for b in b-list
	always
	(cond
	  ((eql a #\?) t)
	  ((eql b #\?) t)
	  (t (eql a b)))))

(defun chunk-list (list n)
  (let ((tmp (append list (loop for n in list collect #\?))))
    (loop for s upto (length list) by n
	  collect
	  (subseq tmp s (+ s n)))))

(defun check-all (lists)
  (maplist #'(lambda (sublists)
	       (let ((a (car sublists)))
		 (loop for b in (cdr sublists) do
		       (when (not (match-equal a b))
			 (return-from check-all nil)))))
	   lists)
  t)

(defun search-data (orig)
  (loop for n from 1 upto (length orig) do
    (let ((splits (chunk-list orig n)))
      (when (check-all splits)
	(return-from search-data n)))))

(setf *answer* (loop for d in *data*
		     summing
		     (search-data d)))

(format t "part1: ~A~%" *answer*)

;; part 2

(setf *data*
      (loop for d in (loop for line in *lines* collect (coerce line 'list))
	    appending d))

(setf *answer* (search-data *data*))

(format t "part2: ~A~%" *answer*)

