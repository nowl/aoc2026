(in-package #:cl-user)

(defpackage #:aoc/utils
  (:use #:cl)
  (:export #:priority-queue
	   #:make-priority-queue
	   #:priority-queue-push
	   #:priority-queue-pop
	   #:priority-queue-find-if
	   #:priority-queue-length
	   #:priority-queue-remove-if

	   #:dbgm
	   #:dbg
	   
	   #:dijkstra
	   #:dijkstra-pq
	   #:count-paths-to
	   #:extract-assoc-list
	   #:extract-paths-to

	   #:read-lines-from-file
	   #:read-lines-from-string

	   #:fg-factor
	   #:inverse-mat
	   #:transpose-mat
	   #:mult-mat
	   #:copy-array
	   #:print-array
	   #:safe-aref
	   ))

(in-package #:aoc/utils)

(defmacro dbgm (fmt &rest args)
  #+debug
  `(format *trace-output* (concatenate 'string "[DEBUG] " ,fmt "~%") ,@args)
  #-debug
  (declare (ignore fmt args))
  #-debug
  nil)

(defmacro dbg (obj)
  #+debug
  `(format *trace-output* (concatenate 'string "[DEBUG] (~A) ~A~%") ',obj ,obj)
  #-debug
  (declare (ignore obj))
  #-debug
  nil)

(defstruct priority-queue
  (queue (make-array 8 :fill-pointer 0 :adjustable t) :type (vector t))
  (test #'<= :type (function (t t) t))
  (key #'identity :type (function (t) t)))

(defmacro array-swap (array p1 p2)
  (let ((tmp (gensym)))
    `(let ((,tmp (aref ,array ,p1)))
       (setf (aref ,array ,p1) (aref ,array ,p2)
	     (aref ,array ,p2) ,tmp))))

(defun bubble-up (queue pos)
  (unless (zerop pos)
    (let* ((q (priority-queue-queue queue))
	   (value (aref q pos))
	   (parent-pos (floor (/ (1- pos) 2)))
	   (parent-val (aref q parent-pos))
	   (key (priority-queue-key queue)))
      (when (funcall (priority-queue-test queue)
		     (funcall key value)
		     (funcall key parent-val))
	(array-swap q parent-pos pos)
	(bubble-up queue parent-pos)))))

(defun priority-queue-push (value queue)
  (declare (priority-queue queue))
  (let ((q (priority-queue-queue queue)))
    (let ((pos (vector-push-extend value q)))
      (bubble-up queue pos))))

(defun determine-swap (queue c1v c1p c2v c2p value)
  ;; determines if we should swap with either c1 or c2 or none
  ;; returns position or nil
  (cadr (reduce #'(lambda (a b)
		    (cond
		      ((null (car a)) b)
		      ((null (car b)) a)
		      (t (let ((key (priority-queue-key queue)))
			   (if (funcall (priority-queue-test queue)
					(funcall key (car a))
					(funcall key (car b)))
			       a
			       b)))))
		`((,c1v ,c1p) (,c2v ,c2p) (,value ,nil)))))

(defun bubble-down (queue pos value)
  ;; current position (starting at zero), value we're bubbling down
  (let* ((q (priority-queue-queue queue))
	 (ql (length q)))
    (unless (>= pos ql)
      (let* ((c1-pos (+ 1 (* pos 2)))
	     (c2-pos (+ 2 (* pos 2)))
	     (c1-val (and (< c1-pos ql) (aref q c1-pos)))
	     (c2-val (and (< c2-pos ql) (aref q c2-pos)))
	     (best-swap-pos (determine-swap queue
			     c1-val c1-pos c2-val c2-pos value)))		     
	(when best-swap-pos
	  (array-swap q best-swap-pos pos)
	  (bubble-down queue best-swap-pos value))))))

(defun priority-queue-pop (queue)
  (declare (priority-queue queue))
  (let ((q (priority-queue-queue queue)))
    (unless (zerop (length q))
      (let ((result (aref q 0))
	    (value (vector-pop q)))
	(setf (aref q 0) value)
	(bubble-down queue 0 value)
	result))))

(defun priority-queue-length (queue)
  (declare (priority-queue queue))
  (length (priority-queue-queue queue)))

(defun priority-queue-find-if (queue predicate)
  (declare (priority-queue queue)
	   ((function (t) boolean) predicate))
  (find-if predicate 
	   (priority-queue-queue queue)))

(defun priority-queue-remove-if (queue predicate)
  (declare (priority-queue queue)
	   ((function (t) boolean) predicate))
  (let ((q (priority-queue-queue queue)))
    (let ((pos (position-if predicate q)))
      (when pos
	(let ((result (aref q pos))
	      (tmp (vector-pop q)))
	  (setf (aref q pos) tmp)
	  (bubble-down queue pos tmp)
	  result)))))

(defun validate-queue (queue)
  (dbg (priority-queue-queue queue))
  (loop for n from 0 for v across (priority-queue-queue queue) do
    (let ((pqk (priority-queue-key queue))
	  (q (priority-queue-queue queue))
	  (pql (priority-queue-length queue))
	  (pqt (priority-queue-test queue)))
      (let ((c1 (+ 1 (* n 2)))
	    (c2 (+ 2 (* n 2)))
	    (pv (funcall pqk (aref q n))))
	(or (and (< c1 pql)
		 (assert (funcall pqt pv (funcall pqk (aref q c1)))))
	    (and (< c2 pql)
		 (assert (funcall pqt pv (funcall pqk (aref q c2))))))))))

;; (defparameter *test* (make-priority-queue :key #'cadr))
;; (validate-queue *test*)
;;
;; (format t "~A~%" (priority-queue-queue *test*))
;;  
;; (loop for n below 10 do
;;   (priority-queue-push (list (random 8) (random 100)) *test*)
;;   (validate-queue *test*))
;; 
;; (loop for n below 5 do
;;   (priority-queue-pop *test*)
;;   (validate-queue *test*))
;; 
;; (priority-queue-length *test*)
;; (priority-queue-find-if *test* #'(lambda (x) (eql (cadr x) 34)))
;; (priority-queue-remove-if *test* #'(lambda (x) (eql (cadr x) 19)))

;; (defun dijkstra (adj-f start &key (test #'eql))
;;   (let (;; label cost prev
;;  	(visited (make-hash-table :test test))
;;  	;; label cost prev
;;  	unvisited)
;;     (push (list start 0 nil) unvisited)
;;     (loop while (plusp (length unvisited)) do
;;       (let* ((min-cost (loop with best = nil for n in unvisited
;;  			     finally (return best)
;;  			     do (when (or (null best) (< (cadr n) best))
;;  				  (setf best (cadr n)))))
;;  	     (best-unvisited (find min-cost unvisited :key #'cadr)))
;;  	(setf unvisited (delete (car best-unvisited) unvisited :test test :key #'car))
;;  	(destructuring-bind (current current-cost prev) best-unvisited
;;  	  (dbgm "examining: ~A" current)
;;  	  (setf (gethash current visited)
;;  		(cons current-cost
;;  		      (list prev)))
;;  	  (loop for adjacency in (funcall adj-f current) do
;;  	    (destructuring-bind (adj adj-cost) adjacency
;;  	      ;; skip if visited
;;  	      (unless (gethash adj visited)
;;  		(let ((cand-cost (+ current-cost adj-cost)))
;;  		  ;;(dbg (priority-queue-queue unvisited))
;;  		  (push (list adj cand-cost current) unvisited)
;;  		  ;;(dbg (priority-queue-queue unvisited))
;;  		  (dbg adj))))))))
;;      visited))

(defun dijkstra (adj-f start &key (test #'eql) goal astar-h)
  (let (;; label cost prev
 	(visited (make-hash-table :test test))
 	;; label cost prev
 	unvisited)
    (push (list start nil 0 0) unvisited)
    (loop while (plusp (length unvisited)) do
      (let* ((min-cost (loop with best = nil for n in unvisited
 			     finally (return best)
 			     do (when (or (null best) (< (nth 3 n) best))
 				  (setf best (nth 3 n)))))
 	     (best-unvisited (find min-cost unvisited
				   :key (lambda (x) (nth 3 x)))))
 	(setf unvisited (delete (car best-unvisited) unvisited
				:test test :key #'car))
	;;(format t "visited length: ~A~%unvisited length: ~A~%" (hash-table-size visited) (length unvisited))
 	(destructuring-bind (current prev current-cost heuristic-cost) best-unvisited
	  (declare (ignore heuristic-cost))
 	  ;;(format t "examining: ~A~%" best-unvisited)
 	  (setf (gethash current visited)
 		(cons current-cost
 		      (list prev)))
	  (when (and goal (funcall test goal current))
	    (return-from dijkstra visited))
 	  (loop for adjacency in (funcall adj-f current) do
 	    (destructuring-bind (adj adj-cost) adjacency
 	      ;; skip if visited
 	      (unless (gethash adj visited)
 		(let* ((cand-cost (+ current-cost adj-cost))
		       (estimated-cost (+ cand-cost
					  (or (and goal astar-h
						   (funcall astar-h adj))
					      0))))
		  ;;(when (and max-cost))
 		  (push (list adj current cand-cost estimated-cost) unvisited)
 		  (dbg adj))))))))
    visited))

(defun dijkstra-pq (adj-f start &key (test #'eql))
  (let (;; label cost prev
	(visited (make-hash-table :test test))
	;; label cost prev
	(unvisited (make-priority-queue :key #'second)))
    (priority-queue-push (list start 0 nil) unvisited)
    (loop while (plusp (priority-queue-length unvisited)) do
      (dbgm "visited length: ~A" (hash-table-size visited))
      (dbgm "unvisited length: ~A" (priority-queue-length unvisited))
      (destructuring-bind (current current-cost prev) (priority-queue-pop unvisited)
	(dbgm "examining: ~A" current)
	(priority-queue-remove-if unvisited (lambda (val)
					      (funcall test (car val) current)))
	(let ((existing-visited (gethash current visited)))
	  (unless (and existing-visited (> current-cost (car existing-visited)))
	    (setf (gethash current visited)
		  (cons current-cost
			(if existing-visited
			    (let ((prevs (cdr existing-visited)))
			      (adjoin prev prevs :test test))
			    (list prev))))
	    (loop for adjacency in (funcall adj-f current) do
	      (destructuring-bind (adj adj-cost) adjacency
		;; skip if visited
		(unless (gethash adj visited)
		  (let ((cand-cost (+ current-cost adj-cost)))
		    ;;(dbg (priority-queue-queue unvisited))
		    (priority-queue-push (list adj cand-cost current) unvisited)
		    ;;(dbg (priority-queue-queue unvisited))
		    (dbg adj)
		    ))))))))
    visited))

(defun extract-assoc-list (dijkstra-ht)
  (declare (hash-table dijkstra-ht))
  (loop for key being each hash-key of dijkstra-ht
	for value being each hash-value of dijkstra-ht
	collect (cons key value)))

(defun extract-paths-to (dijkstra-ht dest &key (test #'eql))
  (let ((prevs (cdr (gethash dest dijkstra-ht))))
    (if (null prevs)
	(list dest)
	(loop for prev in prevs
	      appending
	      (loop for path in (extract-paths-to dijkstra-ht prev :test test)
		    collect
		    (append path (list dest)))))))

(defun count-paths-to (dijkstra-ht dest &key (test #'eql))
  (let ((prevs (cdr (gethash dest dijkstra-ht))))
    (if (null prevs)
	1
	(loop for prev in prevs
	      summing
	      (count-paths-to dijkstra-ht prev :test test)))))

;; (extract-paths-to
;;  (dijkstra #'(lambda (x)
;; 	       (let ((adj (assoc x *test-mult2* :test #'string=)))
;; 		 (cdr adj)))
;; 	   "A"
;; 	   :test #'equal)
;;  "E"
;;  :test #'equal)
;; 
;; (count-paths-to
;;  (dijkstra #'(lambda (x)
;; 	       (let ((adj (assoc x *test-mult2* :test #'string=)))
;; 		 (cdr adj)))
;; 	   "A"
;; 	   :test #'equal)
;;  "E"
;;  :test #'equal)
;; 
;; (defparameter *test-mult*
;;   '(("A" ("B" 1) ("C" 1))
;;     ("B" ("D" 1))
;;     ("C" ("D" 1))))
;; 
;; (defparameter *test-mult2*
;;   '(("A" ("B" 1) ("C" 1) ("D" 1))
;;     ("B" ("E" 1))
;;     ("C" ("E" 1))
;;     ("D" ("E" 1))))
;; 
;; (defparameter *test1* 
;;   '(("A" ("B" 4) ("C" 2))
;;     ("B" ("C" 5) ("D" 10))
;;     ("C" ("F" 15) ("E" 3))
;;     ("E" ("D" 4) ("F" 8))
;;     ("D" ("F" 11))))
;; 
;; (defparameter *test2*
;;   '(("A" ("B" 4) ("C" 2) ("D" 10))
;;     ("C" ("B" 2) ("E" 8))
;;     ("B" ("E" 5) ("F" 12))
;;     ("E" ("D" 1) ("F" 3))
;;     ("D" ("F" 2))
;;     ("F")
;;     ("G" ("A" 1))))
;; 
;; (defparameter *test3*
;;   '(("A" ("A" 0) ("B" 0) ("C" 6) ("F" 10))
;;     ("B" ("D" 0))
;;     ("D" ("E" 3))
;;     ("E" ("G" 0))
;;     ("G" ("F" 1))
;;     ("C" ("F" 5))
;;     ("F")))
;; 
;; (defparameter *test4*
;;   '(("A" ("B" 0.1) ("E" 1.0))
;;     ("B" ("C" 0.2) ("E" 0.95))
;;     ("C" ("D" 0.3) ("F" 1.25))
;;     ("D" ("E" 0.4))
;;     ("E" ("F" 0.7))
;;     ("F")))
;; 
;; (defparameter *test5*
;;   '(("A" ("B" 7) ("C" 3) ("D" 12))
;;     ("C" ("B" 2) ("E" 6))
;;     ("B" ("E" 1) ("F" 9))
;;     ("E" ("D" 2) ("G" 7) ("H" 11))
;;     ("D" ("G" 4))
;;     ("F" ("I" 3))
;;     ("G" ("H" 3) ("J" 8))
;;     ("H" ("I" 2) ("K" 6))
;;     ("I" ("L" 5))
;;     ("J" ("K" 1))
;;     ("K" ("L" 2))
;;     ("L")))
;; 
;; (defun run-test (input)
;;   (extract-assoc-list
;;    (dijkstra #'(lambda (x)
;; 		 (let ((adj (assoc x input :test #'string=)))
;; 		   (cdr adj)))
;; 	     "A"
;; 	     :test #'equal)))
;; 
;; (run-test *test-mult*)
;;  ; => (("A" 0 NIL) ("C" 1 "A") ("B" 1 "A") ("D" 2 "C" "B"))
;; (run-test *test1*)
;;  ; => (("F" 13 "E") ("D" 9 "E") ("E" 5 "C") ("B" 4 "A") ("C" 2 "A") ("A" 0 NIL))
;; (run-test *test2*)
;;  ; => (("A" 0 NIL) ("C" 2 "A") ("B" 4 "A" "C") ("E" 9 "B") ("D" 10 "A" "E")
;;  ; ("F" 12 "E" "D"))
;; (run-test *test3*)
;;  ; => (("C" 6 "A") ("F" 4 "G") ("G" 3 "E") ("E" 3 "D") ("D" 0 "B") ("B" 0 "A")
;;  ; ("A" 0 NIL))
;; (run-test *test4*)
;;  ; => (("A" 0 NIL) ("B" 0.1 "A") ("C" 0.3 "B") ("D" 0.6 "C") ("E" 1.0 "A" "D")
;;  ; ("F" 1.55 "C"))
;; (run-test *test5*)
;;  ; => (("A" 0 NIL) ("C" 3 "A") ("B" 5 "C") ("E" 6 "B") ("D" 8 "E") ("G" 12 "D")
;;  ; ("F" 14 "B") ("H" 15 "G") ("I" 17 "F" "H") ("J" 20 "G") ("K" 21 "H" "J")
;;  ; ("L" 22 "I"))

(defun read-lines-from-file (file)
  (let ((input (uiop:read-file-string file)))
    (ppcre:split "\\r?\\n" input)))

(defun read-lines-from-string (input)
  (ppcre:split "\\r?\\n" input))

(defun copy-array (array)
  (let* ((copy (make-array (array-dimensions array)
                           :element-type (array-element-type array)))
         (size (array-total-size array)))
    (dotimes (i size copy)
      (setf (row-major-aref copy i)
            (row-major-aref array i)))))

(defun print-array (array &key (print-func #'identity))
  (loop for row below (array-dimension array 0) do
	(loop for col below (array-dimension array 1) do
	      (format t "~A" (funcall print-func (aref array row col))))
	(format t "~%")))

(defun swap-rows (m a b)
  (loop for c below (array-dimension m 1) do
    (let ((tmp (aref m a c)))
      (setf (aref m a c) (aref m b c)
	    (aref m b c) tmp))))

(defun extract-first-n-rows (matrix n)
  (let ((result (make-array (list n (array-dimension matrix 1))
			    :element-type (array-element-type matrix))))
    (loop for row below n do
      (loop for col below (array-dimension matrix 1) do
	(setf (aref result row col)
	      (aref matrix row col))))
    result))

(defun extract-cols (matrix cols)
  (let ((result (make-array (list (array-dimension matrix 0) (length cols))
			    :element-type (array-element-type matrix))))
    (loop for row below (array-dimension matrix 0) do
      (loop for col in cols for c from 0 do
	(setf (aref result row c)
	      (aref matrix row col))))
    result))

(defun append-identity (matrix)
  (let ((result (make-array (list (array-dimension matrix 0) (* 2 (array-dimension matrix 1)))
			    :element-type (array-element-type matrix))))
    (loop for row below (array-dimension matrix 0) do
      (loop for col below (array-dimension matrix 1) do
	(setf (aref result row col) (aref matrix row col)
	      (aref result row (+ col (array-dimension matrix 1))) (if (= row col) 1 0))))
    result))

(defun extract-post-identity (matrix)
  (let ((result (make-array (list (array-dimension matrix 0) (array-dimension matrix 0))
			    :element-type (array-element-type matrix))))
    (loop for row below (array-dimension matrix 0) do
      (loop for col below (array-dimension matrix 0) do
	(setf (aref result row col) (aref matrix row (+ col (array-dimension matrix 0))))))
    result))

(defun pivot-cols (matrix &optional (tol 1e-6))
  ;;(format t "----~%")
  (destructuring-bind (m n) (array-dimensions matrix)
    (loop with mat = (copy-array matrix)
	  with pivot-cols
	  with pivot-row = 0
	  for col below n
	  finally (return (values (reverse pivot-cols)
				  (extract-first-n-rows mat (length pivot-cols))))
	  do
	     ;;(format t "examining col: ~A~%" col)
	     ;;(format t "initial: ~A~%" mat)
	     ;; determine best row
	     (let ((best-row
		     (loop with best-row = pivot-row for row from (1+ pivot-row) below m do
		       (when (> (abs (aref mat row col)) (abs (aref mat best-row col)))
			 (setf best-row row))
			   finally (return best-row))))
	       (unless (< (abs (aref mat best-row col)) tol)
		 ;;(format t "best row: ~A~%" best-row)
		 (when (/= pivot-row best-row)
		   (swap-rows mat pivot-row best-row)
		   ;;(format t "after swap: ~A~%" mat)
		   )
		 (let ((pivot (aref mat pivot-row col)))
		   (push col pivot-cols)
		   ;;(format t "pivot col: ~A~%" col)

		   ;; reduce rows
		   (loop for row from 0 below m when (/= row pivot-row) do
		     (let ((factor (/ (aref mat row col) pivot)))
		       (loop for j from col below n do
			 (setf (aref mat row j)
			       (- (aref mat row j)
				  (* factor (aref mat pivot-row j)))))))

		   (let ((factor (aref mat pivot-row col)))
		     (loop for j from col below n do
		       (setf (aref mat pivot-row j)
			     (/ (aref mat pivot-row j) factor))))
		   
		   ;;(format t "after reduce: ~A~%" mat)

		   (incf pivot-row)))))))

(defun inverse-mat (matrix &optional (tol 1e-6))
  ;;(format t "----~%")
  (assert (= (array-dimension matrix 0) (array-dimension matrix 1)))
  (let ((mat (append-identity matrix)))
    (destructuring-bind (m n) (array-dimensions mat)
      (loop with pivot-row = 0
	    for col below (array-dimension matrix 1)
	    finally (return (extract-post-identity mat))
	    do
	       ;;(format t "examining col: ~A~%" col)
	       ;;(format t "initial: ~A~%" mat)
	       ;; determine best row
	       (let ((best-row
		       (loop with best-row = pivot-row for row from (1+ pivot-row) below m do
			 (when (> (abs (aref mat row col)) (abs (aref mat best-row col)))
			   (setf best-row row))
			     finally (return best-row))))
		 (unless (< (abs (aref mat best-row col)) tol)
		   ;;(format t "best row: ~A~%" best-row)
		   (when (/= pivot-row best-row)
		     (swap-rows mat pivot-row best-row)
		     ;;(format t "after swap: ~A~%" mat)
		     )
		   (let ((pivot (aref mat pivot-row col)))
		     
		     ;; reduce rows
		     (loop for row from 0 below m when (/= row pivot-row) do
		       (let ((factor (/ (aref mat row col) pivot)))
			 (loop for j from col below n do
			   (setf (aref mat row j)
				 (- (aref mat row j)
				    (* factor (aref mat pivot-row j)))))))
		     
		     (let ((factor (aref mat pivot-row col)))
		       (loop for j from col below n do
			 (setf (aref mat pivot-row j)
			       (/ (aref mat pivot-row j) factor))))
		     
		     ;;(format t "after reduce: ~A~%" mat)
		     
		     (incf pivot-row))))))))

;;(defparameter *test* (make-array '(3 4) :initial-contents '((1 2 0 1) (2 4 1 4) (3 6 1 5))))

(defun fg-factor (matrix)
  (multiple-value-bind (pivot-cols g-mat) (pivot-cols matrix)
    (let ((f-mat (extract-cols matrix pivot-cols)))
      (values f-mat g-mat))))

;;(fg-factor *test*)

;;(defparameter *test* (make-array '(2 2) :initial-contents '((1 2) (4 5))))
;;(inverse-mat *test*)

;;(format t "~A~%" *test*)

(defun transpose-mat (matrix)
  (destructuring-bind (m n) (array-dimensions matrix)
    (let ((new (make-array (list n m) :element-type (array-element-type matrix))))
      (loop for row below m do
	(loop for col below n do
	  (setf (aref new col row) (aref matrix row col))))
      new)))

(defun mult-mat (mat1 mat2)
  (destructuring-bind (m1 n1) (array-dimensions mat1)
    (destructuring-bind (m2 n2) (array-dimensions mat2)
      (assert (= m2 n1))
      (let ((new (make-array (list m1 n2) :element-type (array-element-type mat1))))
	(loop for row below m1 do
	  (loop for col below n2 do
	    (setf (aref new row col)
		  (loop for r below m2
			summing
			(* (aref mat1 row r)
			   (aref mat2 r col))))))
	new))))


;;(mult-mat (inverse-mat *test*) *test*)

(defun safe-aref (array row col)
  (destructuring-bind (rows cols) (array-dimensions array)
    (unless (or (< row 0) (< col 0)
		(>= row rows) (>= col cols))
      (aref array row col))))
