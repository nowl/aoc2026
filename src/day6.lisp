(in-package #:aoc2026)

#+cli
(defparameter *lines* (read-lines-from-file "data/6.txt"))
#-cli
(defparameter *lines* (read-lines-from-string "7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3"))

(defparameter *data* nil)
(defparameter *answer* nil)

;; read data

(setf *data*
      (let ((results (make-hash-table)))
	(loop for line in *lines* do
	  (multiple-value-bind (match values) (ppcre:scan-to-strings "(\\d+)-(.*)" line)
	    (declare (ignore match))
	    (let ((key (parse-integer (elt values 0))))
	      (setf (gethash key results) (mapcar #'parse-integer (ppcre:split "," (elt values 1)))))))

	;; fill all values
	(maphash
	 (lambda (key values)
	   (loop for v in values do
	     (let ((existing (gethash v results)))
	       (setf (gethash v results)
		     (if existing
			 (pushnew key existing)
			 (list key))))))
	 results)
	results))

;; part 1

(defun find-corners ()
  (loop for k being the hash-keys of *data* for values being the hash-values of *data*
	when (= 2 (length values))
	  collect k))

(defun adj-lookup (x)
  (mapcar (lambda (adj) (list adj 1)) (gethash x *data*)))

;;(defun interior-iterator (receiver)
;;  (loop for k being the hash-keys of *data* for values being the hash-values of *data*
;;	when (= 4 (length values))
;;	  do (funcall receiver k)))

(defun find-cross-section-points ()
  (let (results
	(corners (find-corners)))
    (labels ((process (paths)
	       (loop for path in paths do
		 (loop for k in path do
		   (when (= (length (gethash k *data*)) 4)
		     (pushnew k results))))))
      (macrolet ((aux (x y)
		   `(process (extract-paths-to (dijkstra #'adj-lookup ,x) ,y))))
	(assert (= 4 (length corners)))
	(destructuring-bind (a b c d) corners
	  (aux a b)
	  (aux a c)
	  (aux a d)
	  (aux b a)
	  (aux b c)
	  (aux b d)
	  (aux c a)
	  (aux c b)
	  (aux c d)
	  (aux d a)
	  (aux d b)
	  (aux d c))))
    results))

(defun cross-iterator (receiver)
  (let ((options (find-cross-section-points)))
    (loop for k in options
	  do (funcall receiver k))))

(defun evaluate (pos corners)
  (let ((dmap (dijkstra #'adj-lookup pos)))
    (loop for c in corners collect
			   (length (car (extract-paths-to dmap c))))))

(defun find-mid ()
  (let ((corners (find-corners)))
    (cross-iterator
     (lambda (p)
       (let ((distances
	       (evaluate p corners)))
	 (when (every (lambda (x)
			(eql x (car distances)))
		      distances)
	   (return-from find-mid p)))))))

(setf *answer* (find-mid))

(format t "part1: ~A~%" *answer*)

;; part 2

(defun points-at-radius (point radius)
  (destructuring-bind (x y) point
    (append (list (list x (+ y radius)))
	    (list (list x (- y radius)))
	    (list (list (+ x radius) y))
	    (list (list (- x radius) y))
	    (loop for n from 1 below radius
		  appending
		  (list (list (+ x (- radius n)) (+ y n))
			(list (- x (- radius n)) (+ y n))
			(list (+ x (- radius n)) (- y n))
			(list (- x (- radius n)) (- y n)))))))

(defun find-coord (pos1 pos2 pos3 target-id)
  (let ((d1 (let ((dmap (dijkstra #'adj-lookup 1)))
	      (1- (length (car (extract-paths-to dmap target-id))))))
	(d2 (let ((dmap (dijkstra #'adj-lookup 2)))
	      (1- (length (car (extract-paths-to dmap target-id))))))
	(d3 (let ((dmap (dijkstra #'adj-lookup 3)))
	      (1- (length (car (extract-paths-to dmap target-id)))))))
    (let ((p1 (points-at-radius pos1 d1))
	  (p2 (points-at-radius pos2 d2))
	  (p3 (points-at-radius pos3 d3)))
      (intersection (intersection p1 p2 :test #'equal) p3 :test #'equal))))

(setf *answer* (find-coord (list 47 30) (list 29 59) (list 56 35) 2026))

(format t "part2: ~A~%" *answer*)

