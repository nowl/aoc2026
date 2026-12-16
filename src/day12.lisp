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


(recursive-lookup #\T '((3 2) (0 1) (2 2)))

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

#+disable
(defun count-step-level-2 (size)
  (let* ((a (floor (/ size 2)))
	 (b (1- size))
	 (start `((,a 0) (,a 0)))
	 (goal `((,a ,b) (,a ,b)))
	 (paths (dijkstra (make-adj-func #\T) start :test #'equal :goal goal)))
    (let ((counts
	    (reduce
	     (lambda (acc x)
	       (let ((level-2 (car x)))
		 (destructuring-bind (prev count lst) acc
		   (cond ((null prev) (list level-2 1 lst))
			 ((equal prev level-2) (list level-2 (1+ count) lst))
			 (t (list level-2 1 (cons count lst)))))))
	     (car (extract-paths-to paths goal :test #'equal))
	     :initial-value (list nil 0 nil))))
      (nreverse (cons (second counts) (third counts))))))

(defun count-step-level-2 (size)
  (let* ((a (floor (/ size 2)))
	 (b (1- size))
	 (start `((18 9) (18 9)))
	 (goal `((9 18) (9 18)))
	 (paths (dijkstra (make-adj-func #\K) start :test #'equal :goal goal)))
    (let ((counts
	    (reduce
	     (lambda (acc x)
	       (let ((level-2 (car x)))
		 (destructuring-bind (prev count lst) acc
		   (cond ((null prev) (list level-2 1 lst))
			 ((equal prev level-2) (list level-2 (1+ count) lst))
			 (t (list level-2 1 (cons count lst)))))))
	     (car (extract-paths-to paths goal :test #'equal))
	     :initial-value (list nil 0 nil))))
      (nreverse (cons (second counts) (third counts))))))

;;(count-step-level-2 5)
(let ((result (count-step-level-2 19)))
  (format t "~A~%" result)
  (format t "~A~%" (1- (apply #'+ result))))
 ; => (31 31 35 35 31 31 31 35 31 31 31 31 31 27 31 31 27 43 31 27 31 35 31 27 35 31
 ; 27 31 31 35 27 31 31 31 27 31 35 31 31 35 31) -1 = 1286
; 898, 972

;; type map-id, entrance N,S,E,W and exit N,S,E,W and level 0 = mundane, 1 = recursive, 2 = recusive level 2, etc.
;; memoize


;; ;; 5 for test, 19 for input
;; (let* ((size 5)
;;        (a (floor (/ size 2)))
;;        (b (1- size))
;;        (start `((,a 0) (,a 0)))
;;        (goal `((,a ,b) (,a ,b)))
;;        (paths (dijkstra (make-adj-func #\T) start :test #'equal :goal goal)))
;;   (1- (length (car (extract-paths-to paths goal :test #'equal)))))
;; 
(let* ((size 19)
       (a (floor (/ size 2)))
       (b (1- size))
       (start `((,a 0) (,a 0)))
       (goal `((,a ,b) (,a ,b)))
       (paths (dijkstra (make-adj-func #\T) start :test #'equal :goal goal)))
  (loop for n from 1
	for p in (car (extract-paths-to paths goal :test #'equal)) do
	  (format t "~A: ~A~%" n p)))
;; 
;; (format t "part 1: ~A~%" *answer*)
;; 1 1 1 1 1 1 1                 - 1 = 6
;; 7 7 5 5 5 5 7                 - 1 = 40
;; 41 41 25 25 25 25 41          - 1 = 222
;; 223 223 125 125 125 125 223   - 1 = 1168
