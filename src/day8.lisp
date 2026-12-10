(in-package #:aoc2026)

#+cli
(defparameter *lines* (read-lines-from-file "data/8.txt"))
#-cli
(defparameter *lines* (read-lines-from-string "Seed: abcde
Password start: 60
Password length: 8"))

(defparameter *data* nil)
(defparameter *answer* nil)

;; read data

(setf *data*
      (let (results)
	(loop for line in *lines* do
	  (multiple-value-bind (match values) (ppcre:scan-to-strings "^Seed:\\s+(\\S+)$" line)
	    (when match
	      (push (list :seed (elt values 0)) results)))
	  (multiple-value-bind (match values) (ppcre:scan-to-strings "^Password start:\\s+(\\d+)$" line)
	    (when match
	      (push (list :start (parse-integer (elt values 0))) results)))
	  (multiple-value-bind (match values) (ppcre:scan-to-strings "^Password length:\\s+(\\d+)$" line)
	    (when match
	      (push (list :length (parse-integer (elt values 0))) results))))
	results))

;; part 1

(defparameter *seed* (cadr (assoc :seed *data*)))

(defun extend (step)
  (if (= step 0) *seed*
      (let* ((prev (extend (1- step)))
	     (seq (subseq prev (1- step) (+ (1- step) step))))
	(concatenate 'string prev (nreverse seq)))))

(setf *answer*
      (let ((start (1- (cadr (assoc :start *data*))))
	    (length (cadr (assoc :length *data*))))
	(subseq (extend 100) start (+ start length))))

(format t "part1: ~A~%" *answer*)

;; part 2

(defun extend-to (len)
  (declare (fixnum len))
  (let ((seq (make-array 0 :element-type 'character :adjustable t :fill-pointer 0)))
    (loop for c across *seed* do (vector-push-extend c seq))
    (loop for step from 1 while (< (length seq) len) do
      (let* ((new (subseq seq (1- step) (+ (1- step) step))))
	(loop for c across (nreverse new) do (vector-push-extend c seq))))
    (coerce seq 'string)))

(let ((extended (extend-to 30000000))
      (start (cadr (assoc :start *data*)))
      (length (cadr (assoc :length *data*))))
  (let* ((n 14142136)
	 (base-index (+ (length *seed*) 1 (/ (* n (- n 1)) 2)))
	 (idx (- (+ 100000000000000 start) base-index))
	 (seq (subseq extended (1- n) (+ (1- n) n))))
    (format t "~A~%" (subseq (nreverse seq) idx (+ idx length)))))

;;(let* ((length 60)
;;       (c (- 6 (+ length 100000000000000)))
;;       (a 1/2)
;;       (b -1/2))
;;  (let ((n (+ (- b) (sqrt (* 4 a c)))))
;;    (1+ (ceiling (sqrt (+ (expt (realpart n) 2)
;;			  (expt (imagpart n) 2)))))))
;;
;;(let ((n 14142136))
;;  (/ (* n (- n 1)) 2))
