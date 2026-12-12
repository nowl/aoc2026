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

(defun map-adj (map)
  (lambda (positions)
    (let (results)
      (loop for dr in '(-1 1 0 0) for dc in '(0 0 -1 1) do	
	(loop for pos in (reverse positions) with result finally (push (list result 1) results) do
	  (destructuring-bind (row col) pos
	    (let ((n-r (+ row dr))
		  (n-c (+ col dc)))
	      (let ((adj (aref map n-r n-c)))
		(push (if (eq adj :path)
			  (list n-r n-c)
			  (list row col))
		      result)))))) 
      (let ((orig-positions positions))
	(setf results (remove (list orig-positions 1) results :test #'equal)))     
      ;;(format t "adjacencies to: ~A found to be ~A~%" positions results)
      results)))

(defun eval-paths (map-num)
  (let (path-lengths)
    (destructuring-bind (robots shelters map) (nth map-num *data*)
      (let ((dmap (dijkstra-pq (map-adj map) robots :test #'equal)))
	(let ((path (extract-paths-to dmap shelters :test #'equal)))
	  (loop for p in path do
	    (when (> (1- (length p)) 1)
	      (push (1- (length p)) path-lengths))))))
    (apply #'+ path-lengths)))

(setf *answer*
      (apply #'*
	     (loop for n below (length *data*)
		   collect (eval-paths n))))

(format t "part 2: ~A~%" *answer*)
