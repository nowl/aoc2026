(in-package #:aoc2026)

#+cli
(defparameter *lines* (read-lines-from-file "data/12.txt"))
#-cli
(defparameter *lines* (read-lines-from-string "Room \"T\":

92tt9
2929t
TTt2T
ttt29
99t9t

##.##
##..#
..#..
#...#
##.##


Room \"t\":

t9tt9
9t2tt
t9t9t
tt22t
9tt29

##.##
##..#
..#..
#..##
##.##


Room \"9\":

92229
ttt9t
t2ttt
t9t29
9tt9t

##.##
###.#
..#..
#.###
##.##


Room \"2\":

92299
222t2
222t2
9t222
29229

##.##
#..##
..#..
##..#
##.##"))

(defparameter *data* nil)
(defparameter *answer* nil)

;; read data

(defun parse-room (n)
  (assert (string= (nth (1+ n) *lines*) ""))
  (let ((map-size (length (nth (+ n 2) *lines*))))
    (assert (string= (nth (+ 1 n 1 map-size) *lines*) ""))
    (let ((recursive-map (make-array (list map-size map-size) :element-type 'character))
	  (mundane-map (make-array (list map-size map-size) :element-type 'symbol :initial-element :wall)))
      (loop for row below map-size
	    for line = (nth (+ 2 row n) *lines*) do
	      (loop for c across line for col from 0 do
		(setf (aref recursive-map row col) c)))
      (loop for row below map-size
	    for line = (nth (+ 2 row n 1 map-size) *lines*) do
	      (loop for c across line for col from 0 do
		(ecase c
		  (#\# nil ;; wall is default
		   )
		  (#\.
		   (setf (aref mundane-map row col) :path)))))
      (list recursive-map mundane-map))))

(setf *data*
      (loop with results
	    finally (return (nreverse results))
	    for n from 0
	    for line in *lines* do
	      (multiple-value-bind (match values) (ppcre:scan-to-strings "^Room\\s+\"(.)\":$" line)
		(when match
		  (push (cons (char (elt values 0) 0) (parse-room n)) results)))))

(defparameter *size* (array-dimension (cadr (car *data*)) 0))

;; part 1

(defun %get-map-tile (map-id row col type)
  (let ((map (nth type (assoc map-id *data*))))
    (aref map row col)))

(defun get-rec-map-tile (map-id row col)
  (%get-map-tile map-id row col 1))

(defun get-mun-map-tile (map-id row col)
  (%get-map-tile map-id row col 2))

(defun recursive-lookup (map-id positions)
  (cond
    ((= 1 (length positions))
     (destructuring-bind (row col) (car positions)
       (get-mun-map-tile map-id row col)))
    (t
     (destructuring-bind (row col) (car positions)
       (let ((new-map-id
	       (get-rec-map-tile map-id row col)))
	 (recursive-lookup new-map-id (cdr positions)))))))

(defmacro adj-builder (positions condition1 result1 condition2 result2 result3)
  (let ((rec (gensym))
	(rev-positions (gensym)))
    `(labels ((,rec (,rev-positions)
		(destructuring-bind (row col) (car ,rev-positions)
		  (cond
		    ((= 1 (length ,rev-positions))
		     (when ,condition1
		       ,result1))
		    (t
		     (if ,condition2
			 (let ((next (,rec (cdr ,rev-positions))))
			   (when next
			     (cons ,result2 next)))
			 (cons ,result3 (cdr ,rev-positions))))))))
       (nreverse (,rec (reverse ,positions))))))

(defun adj-left (positions size)
  (adj-builder positions
	       (> col 0)
	       `((,row ,(1- col)))
	       (= 0 col)
	       `(,row ,(1- size))
	       `(,row ,(1- col))))

(defun adj-up (positions size)
  (adj-builder positions
	       (> row 0)
	       `((,(1- row) ,col))
	       (= 0 row)
	       `(,(1- size) ,col)
	       `(,(1- row) ,col)))

(defun adj-right (positions size)
  (adj-builder positions
	       (< col (1- size))
	       `((,row ,(1+ col)))
	       (= (1- size) col)
	       `(,row 0)
	       `(,row ,(1+ col))))

(defun adj-down (positions size)
  (adj-builder positions
	       (< row (1- size))
	       `((,(1+ row) ,col))
	       (= row (1- size))
	       `(0 ,col)
	       `(,(1+ row) ,col)))


(defun test ()
  (assert (equal (adj-left '((3 2) (0 1) (2 2)) 5) '((3 2) (0 1) (2 1))))
  (assert (equal (adj-left '((3 2) (0 1) (2 1)) 5) '((3 2) (0 1) (2 0))))
  (assert (equal (adj-left '((3 2) (0 1) (2 0)) 5) '((3 2) (0 0) (2 4))))
  (assert (equal (adj-left '((3 2) (0 0) (2 0)) 5) '((3 1) (0 4) (2 4))))
  (assert (equal (adj-right '((3 2) (0 0) (2 0)) 5) '((3 2) (0 0) (2 1))))
  (assert (equal (adj-right '((3 2) (0 0) (2 4)) 5) '((3 2) (0 1) (2 0))))
  (assert (equal (adj-up '((3 2) (0 0) (2 0)) 5) '((3 2) (0 0) (1 0))))
  (assert (equal (adj-up '((3 2) (0 0) (0 0)) 5) '((2 2) (4 0) (4 0))))
  (assert (equal (adj-down '((3 2) (0 0) (2 0)) 5) '((3 2) (0 0) (3 0))))
  (assert (equal (adj-down '((3 2) (3 0) (4 4)) 5) '((3 2) (4 0) (0 4)))))

;; (test)

(defun make-adj-func (type)
  (let ((size (array-dimension (cadar *data*) 0)))
    (lambda (pos)
      (let ((p1 (adj-down pos size))
	    (p2 (adj-up pos size))
	    (p3 (adj-right pos size))
	    (p4 (adj-left pos size)))
	(loop for p in (list p1 p2 p3 p4)
	      with results
	      finally (return results) do
		(let ((map-entry (and p (recursive-lookup type p))))
		  (when (and map-entry (eq map-entry :path))
		    (push (list p 1) results))))))))

(defun count-mundane-level-0 (size &key (map-id #\T) (start-dir :left) (end-dir :right))
  (flet ((match-dir (dir a b)
	   (ecase dir
	     (:left (list (list a 0)))
	     (:right (list (list a b)))
	     (:up (list (list 0 a)))
	     (:down (list (list b a))))))
    (let* ((a (floor (/ size 2)))
	   (b (1- size))
	   (start (match-dir start-dir a b))
	   (goal (match-dir end-dir a b))
	   (paths (dijkstra (make-adj-func map-id) start :test #'equal :goal goal)))
      (1- (length (car (extract-paths-to paths goal :test #'equal)))))))

(defun walk-path (size &key (map-id #\T) (start-dir :left) (end-dir :right))
  (flet ((match-dir (dir a b)
	   (ecase dir
	     (:left (list (list a 0) (list a 0)))
	     (:right (list (list a b) (list a b)))
	     (:up (list (list 0 a) (list 0 a)))
	     (:down (list (list b a) (list b a))))))
    (let* ((a (floor (/ size 2)))
	   (b (1- size))
	   (start (match-dir start-dir a b))
	   (goal (match-dir end-dir a b))
	   (paths (dijkstra (make-adj-func map-id) start :test #'equal :goal goal)))
      (car (extract-paths-to paths goal :test #'equal)))))

(defun extract-movements (paths map-id size init-start-dir)
  (let* ((a (floor (/ size 2)))
	 (b (1- size))
	 (left (list a 0))
	 (right (list a b))
	 (up (list 0 a))
	 (down (list b a))
	 (movements
	   (reduce
	    (lambda (acc x)
	      (destructuring-bind ((l2r l2c) l1-pos) x
		(let* ((this-dir
			 (cond ((equal left l1-pos) :left)
			       ((equal right l1-pos) :right)
			       ((equal up l1-pos) :up)
			       ((equal down l1-pos) :down)))
		       (map-id (get-rec-map-tile map-id l2r l2c)))
		  (destructuring-bind (prev count dir lst) acc
		    (cond ((null prev) (list map-id 1 dir lst))
			  ;; not on an edge
			  ((and (equal prev map-id) (null this-dir))
			   (list map-id (1+ count) dir lst))
			  ((eql this-dir :right)
			   (list nil 0 :left (cons (list map-id dir :right count) lst)))
			  ((eql this-dir :up)
			   (list nil 0 :down (cons (list map-id dir :up count) lst)))
			  ((eql this-dir :left)
			   (list nil 0 :right (cons (list map-id dir :left count) lst)))
			  ((eql this-dir :down)
			   (list nil 0 :up (cons (list map-id dir :down count) lst)))
			  (t acc))))))
	    paths
	    :initial-value (list nil 0 init-start-dir nil))))
      (nreverse (nth 3 movements))))

(defparameter *memoized-paths* (make-hash-table :test #'equal))
(defparameter *memoized-levels* (make-hash-table :test #'equal))

(defun walk-single (map-id in-dir out-dir &key (size *size*))
  (let* ((key (list map-id in-dir out-dir))
	 (cached (gethash key *memoized-paths*)))
    (or cached
	(let ((result
		(extract-movements (walk-path size :map-id map-id :start-dir in-dir :end-dir out-dir) map-id size in-dir)))
	  (setf (gethash key *memoized-paths*) result)
	  result))))

(defun walk-at-level (level map-id in-dir out-dir &key (size *size*))
  (let* ((key (list level map-id in-dir out-dir))
	 (cached (gethash key *memoized-levels*)))
    (or cached
	(let ((result
		(let ((path (walk-single map-id in-dir out-dir :size size)))
		  (cond
		    ((= 0 level)
		     (count-mundane-level-0 size :map-id map-id :start-dir in-dir :end-dir out-dir))
		    (t (+ (1- (length path))
			  (loop for p in path
				summing
				(destructuring-bind (this-map-id this-in this-out count) p
				  (declare (ignore count))
				  (walk-at-level (1- level) this-map-id this-in this-out :size size)))))))))
	  (setf (gethash key *memoized-levels*) result)
	  result))))

(setf *answer* (walk-at-level 9 #\T :left :right))

(format t "part 1: ~A~%" *answer*)
