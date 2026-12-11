(in-package #:aoc2026)

#+cli
(defparameter *lines* (read-lines-from-file "data/9.txt"))
#-cli
(defparameter *lines* (read-lines-from-string "...#..
......
F...F.
L..7..
......
...#.."))
#-cli
(setf *lines* (read-lines-from-string "..........
.|.F..|...
..|....-..
...L.F-..J
L...#...-.
.....-...|
..7#L..|..
|.........
..||..-.-.
.........."))

(defparameter *data* nil)
(defparameter *answer* nil)

;; read data

(defun parse-char (c)
  (ecase c
    (#\. :unknown)
    (#\# :blocked)
    (#\F :below-right)
    (#\7 :below-left)
    (#\L :above-right)
    (#\J :above-left)
    (#\| :above-below)
    (#\- :left-right)))

(defun sym-to-string (sym)
  (ecase sym
    (:unknown ".")
    (:blocked "#")
    (:below-right "F")
    (:below-left "7")
    (:above-right "L")
    (:above-left "J")
    (:above-below "|")
    (:left-right "-")))

(setf *data*
      (let ((results (make-array (list (length *lines*) (length (car *lines*))))))
	(loop for line in *lines* for row from 0 do
	  (loop for c across line for col from 0 do
	    (setf (aref results row col) (parse-char c))))
	results))

;; part 1

;;(print-array *data* :print-func #'sym-to-string)

(defun count-connections (array row col)
  (destructuring-bind (rows cols) (array-dimensions array)
    (let (;;(this-pos (aref array row col))
	  (blocked 0)
	  compatible)
      (loop for d-row in '(-1 1 0 0)
	    for d-col in '(0 0 -1 1) do
	      (let ((n-row (+ row d-row))
		    (n-col (+ col d-col)))
		(if (or (< n-col 0) (< n-row 0)
			(>= n-col cols) (>= n-row rows))
		    (incf blocked)
		    (let ((new-pos (aref array n-row n-col)))
		      (cond
			((and (= d-row -1) (= d-col 0))
			 ;; above
			 (ecase new-pos
			   (:blocked (incf blocked))
			   (:unknown (pushnew :unknown-above compatible))
			   (:below-right (pushnew :in-above compatible))
			   (:below-left (pushnew :in-above compatible))
			   (:above-right (incf blocked))
			   (:above-left (incf blocked))
			   (:above-below (pushnew :in-above compatible))
			   (:left-right (incf blocked))))
			((and (= d-row 1) (= d-col 0))
			 ;; below
			 (ecase new-pos
			   (:blocked (incf blocked))
			   (:unknown (pushnew :unknown-below compatible))
			   (:below-right (incf blocked))
			   (:below-left (incf blocked))
			   (:above-right (pushnew :in-below compatible))
			   (:above-left (pushnew :in-below compatible))
			   (:above-below (pushnew :in-below compatible))
			   (:left-right (incf blocked))))
			((and (= d-row 0) (= d-col -1))
			 ;; left			 
			 (ecase new-pos
			   (:blocked (incf blocked))
			   (:unknown (pushnew :unknown-left compatible))
			   (:below-right (pushnew :in-left compatible))
			   (:below-left (incf blocked))
			   (:above-right (pushnew :in-left compatible))
			   (:above-left (incf blocked))
			   (:above-below (incf blocked))
			   (:left-right (pushnew :in-left compatible))))
			((and (= d-row 0) (= d-col 1))
			 ;; right
			 (ecase new-pos
			   (:blocked (incf blocked))
			   (:unknown (pushnew :unknown-right compatible))
			   (:below-right (incf blocked))
			   (:below-left (pushnew :in-right compatible))
			   (:above-right (incf blocked))
			   (:above-left (pushnew :in-right compatible))
			   (:above-below (incf blocked))
			   (:left-right (pushnew :in-right compatible)))))))))
      (values blocked compatible))))

(defun find-compatible (v)
  ;; assumes there is a single valid combo
  (cond
    ((and (member :in-left v) (member :in-right v)) :left-right)
    ((and (member :in-above v) (member :in-below v)) :above-below)
    ((and (member :in-left v) (member :in-above v)) :above-left)
    ((and (member :in-right v) (member :in-above v)) :above-right)
    ((and (member :in-below v) (member :in-right v)) :below-right)
    ((and (member :in-below v) (member :in-left v)) :below-left)
    ;; 1 unknown
    ((and (member :in-left v) (member :unknown-right v)) :left-right)
    ((and (member :in-left v) (member :unknown-above v)) :above-left)
    ((and (member :in-left v) (member :unknown-below v)) :below-left)
    ((and (member :in-right v) (member :unknown-left v)) :left-right)
    ((and (member :in-right v) (member :unknown-above v)) :above-right)
    ((and (member :in-right v) (member :unknown-below v)) :below-right)
    ((and (member :in-below v) (member :unknown-left v)) :below-left)
    ((and (member :in-below v) (member :unknown-right v)) :below-right)
    ((and (member :in-below v) (member :unknown-above v)) :above-below)
    ((and (member :in-above v) (member :unknown-left v)) :above-left)
    ((and (member :in-above v) (member :unknown-right v)) :above-right)
    ((and (member :in-above v) (member :unknown-below v)) :above-below)
    ;; 2 unknowns
    ((and (member :unknown-left v) (member :unknown-right v)) :left-right)
    ((and (member :unknown-left v) (member :unknown-above v)) :above-left)
    ((and (member :unknown-left v) (member :unknown-below v)) :below-left)
    ((and (member :unknown-right v) (member :unknown-left v)) :left-right)
    ((and (member :unknown-right v) (member :unknown-above v)) :above-right)
    ((and (member :unknown-right v) (member :unknown-below v)) :below-right)
    ((and (member :unknown-below v) (member :unknown-left v)) :below-left)
    ((and (member :unknown-below v) (member :unknown-right v)) :below-right)
    ((and (member :unknown-below v) (member :unknown-above v)) :above-below)
    ((and (member :unknown-above v) (member :unknown-left v)) :above-left)
    ((and (member :unknown-above v) (member :unknown-right v)) :above-right)
    ((and (member :unknown-above v) (member :unknown-below v)) :above-below)    
    (t (error "unreachable"))))

(defun scan-array (array &optional part2)
  (let (progress-made
	(copy (copy-array array)))
    (destructuring-bind (rows cols) (array-dimensions copy)
      (loop for row below rows do
	(loop for col below cols do
	  (when (eq :unknown (aref copy row col))
	    (multiple-value-bind (blocked-count compatible) (count-connections copy row col)
	      (when (or (= 2 blocked-count)
			(= 2 (loop for c in compatible when (member c '(:in-above :in-below :in-left :in-right)) summing 1)))
		(setf (aref copy row col) (find-compatible compatible)
		      progress-made t))))))
      (when (and part2 (null progress-made))
	(loop for row below rows do
	  (loop for col below cols do
	    (when (eq :unknown (aref copy row col))
	      (multiple-value-bind (blocked-count compatible) (count-connections copy row col)
		(when (and (= 1 (loop for c in compatible when (member c '(:in-above :in-below :in-left :in-right)) summing 1))
			   (= 2 (loop for c in compatible when (member c '(:unknown-above :unknown-below :unknown-left :unknown-right)) summing 1)))
		  (let ((type (loop-deduce copy row col compatible)))
		    (when type
		      (setf (aref copy row col) type
			    progress-made t))))))))))
    (values copy progress-made)))


(defun full-scan (array &optional part2)
  (loop with progress-made = t with copy = array while progress-made finally (return copy) do
    (multiple-value-setq (copy progress-made) (scan-array copy part2))))

(defun scoring (array)
  (destructuring-bind (rows cols) (array-dimensions array)
    (loop for r below rows for r-factor from 1 summing
	  (loop for c below cols for c-factor from 0 by 1000
		summing
		(* (+ r-factor c-factor)
		   (case (aref array r c)
		     (:above-below 2)
		     (:left-right 3)
		     (:below-right 5)
		     (:below-left 7)
		     (:above-right 11)
		     (:above-left 13)
		     (t 0)))))))

;;(print-array *data* :print-func #'sym-to-string)
;;(print-array (full-scan *data*) :print-func #'sym-to-string)

(setf *answer* (scoring (full-scan *data*)))

(format t "part1: ~A~%" *answer*)

;;; part 2

(defun trace-loop (array row col in-direction)
  (loop while (or (< row 0) (< col 0)
		  (>= row (array-dimension array 0))		  
		  (>= col (array-dimension array 1))		  
		  (not (eq :unknown (aref array row col))))
	finally (return (values in-direction row col)) do
	  (let ((val (aref array row col)))
	    (cond
	      ;; in-right
	      ((and (eq :below-right val)
		    (eq :in-right in-direction))
	       (incf row)
	       (setf in-direction :in-above))
	      ((and (eq :left-right val)
		    (eq :in-right in-direction))
	       (decf col)
	       (setf in-direction :in-right))
	      ((and (eq :above-right val)
		    (eq :in-right in-direction))
	       (decf row)
	       (setf in-direction :in-below))
	      ;; in-left
	      ((and (eq :below-left val)
		    (eq :in-left in-direction))
	       (incf row)
	       (setf in-direction :in-above))
	      ((and (eq :left-right val)
		    (eq :in-left in-direction))
	       (incf col)
	       (setf in-direction :in-left))
	      ((and (eq :above-left val)
		    (eq :in-left in-direction))
	       (decf row)
	       (setf in-direction :in-below))
	      ;; in-above
	      ((and (eq :above-left val)
		    (eq :in-above in-direction))
	       (decf col)
	       (setf in-direction :in-right))
	      ((and (eq :above-below val)
		    (eq :in-above in-direction))
	       (incf row)
	       (setf in-direction :in-above))
	      ((and (eq :above-right val)
		    (eq :in-above in-direction))
	       (incf col)
	       (setf in-direction :in-left))
	      ;; in-below
	      ((and (eq :below-left val)
		    (eq :in-below in-direction))
	       (decf col)
	       (setf in-direction :in-right))
	      ((and (eq :above-below val)
		    (eq :in-below in-direction))
	       (decf row)
	       (setf in-direction :in-below))
	      ((and (eq :below-right val)
		    (eq :in-below in-direction))
	       (incf col)
	       (setf in-direction :in-left))		  
	      (t (error "unreachable"))))))

(defun safe-aref (array row col)
  (destructuring-bind (rows cols) (array-dimensions array)
    (unless (or (< row 0) (< col 0)
		(>= row rows) (>= col cols))
      (aref array row col))))

(defun loop-deduce (array row col comp)
  ;; comp will have 2 unknowns and 1 known
  ;;(format t "examining ~A,~A with ~A~%" row col comp)
  (let ((known (find-if (lambda (c) (member c '(:in-above :in-below :in-left :in-right))) comp)))
    (case known
      (:in-left
       (multiple-value-bind (in-dir new-row new-col) (trace-loop array row (1- col) :in-right)
	 ;;(format t "found output at ~A,~A,~A~%" in-dir new-row new-col)
	 (cond ((and (= new-row row)
		     (= new-col (1+ col)))
		(cond
		  ((eq :unknown (safe-aref array (1- row) col)) :above-left)
		  ((eq :unknown (safe-aref array (1+ row) col)) :below-left)))
	       ((and (= new-row (1- row))
		     (= new-col col))
		(cond
		  ((eq :unknown (safe-aref array row (1+ col))) :left-right)
		  ((eq :unknown (safe-aref array (1+ row) col)) :below-left)))
	       ((and (= new-row (1+ row))
		     (= new-col col))
		(cond
		  ((eq :unknown (safe-aref array row (1+ col))) :left-right)
		  ((eq :unknown (safe-aref array (1- row) col)) :above-left))))))
      (:in-right
       (multiple-value-bind (in-dir new-row new-col) (trace-loop array row (1+ col) :in-left)
	 ;;(format t "found output at ~A,~A,~A~%" in-dir new-row new-col)
	 (cond ((and (= new-row (1- row))
		     (= new-col col))
		(cond
		  ((eq :unknown (safe-aref array row (1- col))) :left-right)
		  ((eq :unknown (safe-aref array (1+ row) col)) :below-right)))
	       ((and (= new-row (1+ row))
		     (= new-col col))
		(cond
		  ((eq :unknown (safe-aref array row (1- col))) :left-right)
		  ((eq :unknown (safe-aref array (1- row) col)) :above-right)))
	       ((and (= new-row row)
		     (= new-col (1- col)))
		(cond
		  ((eq :unknown (safe-aref array (1+ row) col)) :below-right)
		  ((eq :unknown (safe-aref array (1- row) col)) :above-right))))))
      (:in-above
       ;;(format t "examining ~A,~A~%" row col)
       ;;(print-array array :print-func #'sym-to-string)
       (multiple-value-bind (in-dir new-row new-col) (trace-loop array (1- row) col :in-below)	 
	 ;;(format t "found output at ~A,~A,~A~%" in-dir new-row new-col)
	 (cond ((and (= new-row row)
		     (= new-col (1+ col)))
		(cond
		  ((eq :unknown (safe-aref array (1+ row) col)) :above-below)
		  ((eq :unknown (safe-aref array row (1- col))) :above-left)))
	       ((and (= new-row row)
		     (= new-col (1- col)))
		(cond
		  ((eq :unknown (safe-aref array row (1+ col))) :above-right)
		  ((eq :unknown (safe-aref array (1+ row) col)) :above-below)))
	       ((and (= new-row (1+ row))
		     (= new-col col))
		(cond
		  ((eq :unknown (safe-aref array row (1+ col))) :above-right)
		  ((eq :unknown (safe-aref array row (1- col))) :above-left))))))
      (:in-below
       ;;(format t "examining ~A,~A~%" row col)
       ;;(print-array array :print-func #'sym-to-string)
       (multiple-value-bind (in-dir new-row new-col) (trace-loop array (1+ row) col :in-above)
	 ;;(format t "found output at ~A,~A,~A~%" in-dir new-row new-col)
	 (cond ((and (= new-row row)
		     (= new-col (1+ col)))
		(cond
		  ((eq :unknown (safe-aref array (1- row) col)) :above-below)
		  ((eq :unknown (safe-aref array row (1- col))) :below-left)))
	       ((and (= new-row row)
		     (= new-col (1- col)))
		(cond
		  ((eq :unknown (safe-aref array row (1+ col))) :below-right)
		  ((eq :unknown (safe-aref array (1- row) col)) :above-below)))
	       ((and (= new-row (1- row))
		     (= new-col col))
		(cond
		  ((eq :unknown (safe-aref array row (1+ col))) :below-right)
		  ((eq :unknown (safe-aref array row (1- col))) :below-left)))))))))

(setf *answer* (scoring (full-scan *data* t)))

(format t "part 2: ~A~%" *answer*)

;; (print-array (full-scan *data* t) :print-func #'sym-to-string)
