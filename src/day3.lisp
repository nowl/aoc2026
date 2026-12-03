(in-package #:aoc2026)

#+cli
(defparameter *lines* (read-lines-from-file "data/3.txt"))
#-cli
(defparameter *lines* (read-lines-from-string "#######
#######
#######
#######
#######
#######
#######"))

(defparameter *data* nil)
(defparameter *answer* nil)
 
;; read data
(let ((data (make-array `(,(length *lines*) ,(length (car *lines*))) :element-type 'fixnum :initial-element 0)))
  (loop for line in *lines* for row from 0 do
    (loop for col from 0 below (length line) do
      (let ((c (char line col)))
	(setf (aref data row col)
	      (ecase c
		(#\. 0)
		(#\# 1))))))
  (setf *data* data))

;; part 1
(defmacro %check-rect-aux (d-row d-col)
  `(and (>= (+ ,d-row upper-left-row) 0)
	(>= (+ ,d-col upper-left-col) 0)
	(< (+ ,d-row upper-left-row) (array-dimension data 0))
	(< (+ ,d-col upper-left-col) (array-dimension data 1))
	(eql 1 (aref data (+ ,d-row upper-left-row) (+ ,d-col upper-left-col)))))

(defun check-rect (data upper-left-row upper-left-col width)
  (let ((d (1- width)))
    (and (%check-rect-aux 0 0)
	 (%check-rect-aux d 0)
	 (%check-rect-aux 0 d)
	 (%check-rect-aux d d))))

(defun scan-data (data)
  (let ((size (array-dimension data 0)))
    (loop for row from 0 below size
	  summing
	  (loop for col from 0 below size
		summing
		(if (eql 1 (aref data row col))
		    (let ((max-width (- size (max row col))))
		      (loop for width from 2 upto max-width when (check-rect data row col width) summing 1))
		    0)))))

(setf *answer* (scan-data *data*))

(format t "part1: ~A~%" *answer*)

;; part 2

(defun check-rect-unaligned (data upper-left-row upper-left-col d-row d-col)
  (and (%check-rect-aux 0 0)
       (%check-rect-aux d-row d-col)
       (%check-rect-aux (- d-row d-col) (+ d-row d-col))
       (%check-rect-aux (- d-col) d-row)))

(defun scan-data (data)
  (let ((size (array-dimension data 0)))
    (loop for row from 0 below size
	  summing
	  (loop for col from 0 below size
		summing
		(loop for d-row from 1 upto (- size row)
		      summing
		      (loop for d-col from 0 upto (- size col)
			    summing
			    (if (check-rect-unaligned data row col d-row d-col)
				1
				0)))))))

(setf *answer* (scan-data *data*))

(format t "part2: ~A~%" *answer*)

