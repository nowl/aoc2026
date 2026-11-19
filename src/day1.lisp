(in-package #:aoc2026)

#+cli
(defparameter *lines* (read-lines-from-file "data/1.txt"))
#-cli
(defparameter *lines* (read-lines-from-string "57
57
55
57
76
78
57
45
43
78
43
76
43
78
57
45
57
76
43
43
76"))

(defparameter *data* nil)
(defparameter *answer* nil)

;; read data
(let* ((nums (loop with results for line in *lines* do
  (ppcre:do-register-groups (x) ("^(\\d+)$" line)
    (when x
      (push (parse-integer x) results)))
		   finally (return (nreverse results)))))
  (setf *data* nums))

;; validate
(assert (= (length *lines*) (length *data*)))

(defparameter *counts* (make-hash-table))

(loop for n in *data* do
  (let ((value (gethash n *counts*)))
    (setf (gethash n *counts*)
	  (if value
	      (1+ value)
	      1))))

(setf *answer*
      (let* ((sorted
	       (let (counts)
		 (maphash #'(lambda (key value) (push (cons key value) counts)) *counts*)
		 (sort counts #'> :key #'cdr)))
	     (top-3
	       (subseq sorted 0 3))
	     (total (loop with acc = 1 for n in top-3 do
	       (setf acc (* acc (car n)))
			  finally (return acc))))
	total))

(format t "part1: ~A~%" *answer*)

;; part 2
(setf *answer*
      (let* ((sorted
	       (let (counts)
		 (maphash #'(lambda (key value) (push (cons key value) counts)) *counts*)
		 (sort counts #'< :key #'cdr)))
	     (top-3
	       (subseq sorted 0 3))
	     (total (loop with acc = 1 for n in top-3 do
	       (setf acc (* acc (car n)))
			  finally (return acc))))
	total))

(format t "part2: ~A~%" *answer*)

