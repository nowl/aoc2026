(in-package #:aoc2026)

#+cli
(defparameter *lines* (read-lines-from-file "data/2.txt"))
#-cli
(defparameter *lines* (read-lines-from-string "vvvvvv"))

(defparameter *data* nil)
(defparameter *answer* nil)

;; read data
(setf *data* (cons #\r (loop for val across (car *lines*) collect val)))

(defun cost-val (n)
  (ecase n
    (#\r 0)
    (#\o 1)
    (#\y 2)
    (#\g 3)
    (#\b 4)
    (#\v 5)))

(defun cost (a b)
  (let ((ca (cost-val a))
	(cb (cost-val b)))
    (let ((v (- cb ca)))
      (if (<= v 0)
	  (+ v 6)
	  v))))

;; init

(defparameter *costs* (make-hash-table :test #'equal))

(loop for a in (list #\r #\o #\y #\g #\b #\v) do
  (loop for b in (list #\r #\o #\y #\g #\b #\v) do
      (setf (gethash (list a b) *costs*) (cost a b))))

;; part 1
(defun solve (list)
  (let ((cached (gethash list *costs*)))
    (when cached
      (dbgm "~a was cached as ~a" list cached)
      (return-from solve cached)))
  (let ((mid (ceiling (/ (length list) 2))))
    (let ((result
	    (+ (solve (subseq list 0 mid))
	       (solve (subseq list (1- mid))))))
      (setf (gethash list *costs*) result)
      result)))

(setf *answer* (solve *data*))

(format t "part 1: ~A~%" *answer*)

