(in-package #:aoc2026)

#+cli
(defparameter *lines* (read-lines-from-file "data/10.txt"))
#-cli
(defparameter *lines* (read-lines-from-string "###################
#@#...#@....#@....#
#.#.#.#.###.#.#####
#...#.#.#.#.#.#...#
#.#####.#.#.#.#.#.#
#....S#...#S#...#S#
###################

#########################
#@..#.#@....#@..#.#@....#
#.###.#.#####.#.#.#####.#
#.....#.#...#.#.#.#.#...#
#####.#.#.###.###.#.#.###
#....S#....S#....S#....S#
#########################

#########################
#@..#...#@....#.#@......#
#.#.#.#.#.#####.#.#.#####
#.#...#.#.#.....#.#.....#
#.#######.#.###.#.#####.#
#...#...#.#...#.#.#...#.#
#.#.#.###.###.#.#.###.#.#
#.#....S#.....#S#...#..S#
#########################"))

(defparameter *data* nil)
(defparameter *answer* nil)

;; read data

(defun parse-map (lines)
  (let (robots
	shelters
	(map (make-array (list (length lines) (length (car lines))))))
    (loop for line in lines for row from 0 do
	  (loop for c across line for col from 0 do
		(cond
		  ((eq c #\@)
		   (push (list row col) robots)
		   (setf (aref map row col) :path))
		  ((eq c #\S)
		   (push (list row col) shelters)
		   (setf (aref map row col) :path))
		  ((eq c #\.)
		   (setf (aref map row col) :path))
		  ((eq c #\#)
		   (setf (aref map row col) :crystal)))))
    (list robots shelters map)))

(setf *data*
      (let (results)
	(loop with map for line in *lines*
	      finally (push (nreverse map) results) do
	  (cond
	    ((string= "" line)
	     (push (nreverse map) results)
	     (setf map nil))
	    (t (push line map))))
	(loop for map in (nreverse results) collect
					    (parse-map map))))
;; part 1

(defun map-adj (map)
  (lambda (pos)
    (destructuring-bind (row col) pos
      (loop with results
	    finally (return results)
	    for dr in '(-1 1 0 0) for dc in '(0 0 -1 1) do
	      (let ((n-r (+ row dr))
		    (n-c (+ col dc)))
		(let ((adj (aref map n-r n-c)))
		  (when (eq adj :path)
		    (push (list (list n-r n-c) 1) results))))))))

(defun eval-paths (map-num)
  (let (path-lengths)
    (destructuring-bind (robots shelters map) (nth map-num *data*)
      (loop for start-pos in robots do
	(let ((dmap (dijkstra (map-adj map) start-pos :test #'equal)))
	  (loop for shelter in shelters do
	    (let ((path (extract-paths-to dmap shelter :test #'equal)))
	      (loop for p in path do
		(when (> (1- (length p)) 1)
		  (push (1- (length p)) path-lengths))))))))
    (apply #'+ path-lengths)))

(setf *answer*
      (apply #'*
	     (loop for n below (length *data*)
		   collect (eval-paths n))))

(format t "part 1: ~A~%" *answer*)

;; part 2

(defun map-adj-2 (map)
  (lambda (positions)
    (let (results)
      (loop for dr in '(-1 1 0 0) for dc in '(0 0 -1 1) do	
	(loop for pos in (reverse positions) with result
	      finally (push (list result 1) results) do
		(destructuring-bind (row col) pos
		  (declare (fixnum row col))
		  (let ((n-r (+ row dr))
			(n-c (+ col dc)))
		    (let ((adj (aref map n-r n-c)))
		      (push (if (eq adj :path)
				(list n-r n-c)
				(list row col))
			    result)))))) 
      (let ((orig-positions positions))
	(setf results (remove-if (lambda (x) (equal (car x) orig-positions)) results)))
      ;;(format t "adjacencies to: ~A found to be ~A~%" positions results)
      results)))

(defun dist-func-manhattan (state goal)
  (let ((result
	  (loop for s in state for g in goal
		maximizing
		(destructuring-bind (sr sc) s
		  (destructuring-bind (gr gc) g
		    (+ (abs (- sr gr)) (abs (- sc gc))))))))
    ;;(format t "comparing~% ~A~% ~A~% ~A~%" state goal result)
    result
    ))

(defun dist-func-flood-fill (map goals)
  (let ((flood-map (make-array (array-dimensions map) :initial-element nil)))
    (loop for g in goals do
      (destructuring-bind (r c) g
	(setf (aref flood-map r c) 0)))
    (loop with progress = t while progress do
	  (setf progress nil)
	  (loop for r below (array-dimension flood-map 0) do
		(loop for c below (array-dimension flood-map 1) do
		  (when (and (null (aref flood-map r c))
			     (eq (aref map r c) :path))
		    (loop for dr in '(-1 1 0 0) for dc in '(0 0 -1 1) do
		      (let ((adj-val (safe-aref flood-map (+ r dr) (+ c dc))))
			(when adj-val
			  (setf progress t
				(aref flood-map r c) (1+ adj-val)))))))))
    (lambda (positions)
      (loop for pos in positions
	    maximizing
	    (destructuring-bind (r c) pos
	      (aref flood-map r c))))))

(defun eval-paths-2 (map-num)
  (let (path-lengths)
    (destructuring-bind (robots shelters map) (nth map-num *data*)
      (let ((dmap (dijkstra (map-adj-2 map)
			    robots
			    :test #'equal
			    :goal shelters
			    :astar-h (dist-func-flood-fill map shelters))))
	(let ((path (extract-paths-to dmap shelters :test #'equal)))
	  (loop for p in path do
	    (when (> (1- (length p)) 1)
	      (push (1- (length p)) path-lengths))))))
    (apply #'+ path-lengths)))

(setf *answer*
      (apply #'*
	     (loop for n below (length *data*)
		   collect
		   (let ((score (eval-paths-2 n)))
		     (format t "score for ~A is ~A~%" n score)
		     score))))

(format t "part 2: ~A~%" *answer*)
