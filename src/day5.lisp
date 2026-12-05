(in-package #:aoc2026)

#+cli
(defparameter *lines* (read-lines-from-file "data/5.txt"))
#-cli
(defparameter *lines* (read-lines-from-string "[9] [*9] [/2] [1->9] [oct] [bksp]"))

(defparameter *data* nil)
(defparameter *answer* nil)

;; read data
(defun parse (op)
  (macrolet ((regex (reg)
	       `(multiple-value-setq (match groups)
		  (ppcre:scan-to-strings ,reg op))))
    (let (match groups)
      (cond
	((regex "^\\d$") (list :append (parse-integer op)))
	((regex "^\\*(\\d+)$") (list :multiply (parse-integer (elt groups 0))))
	((regex "^/(\\d+)$") (list :divide (parse-integer (elt groups 0))))
	((regex "^(\\d)->(\\d)$") (list :convert
					(parse-integer (elt groups 0))
					(parse-integer (elt groups 1))))
	((regex "^oct$") (list :octal))
	((regex "^bksp$") (list :backspace))
	(t (error "unreachable"))))))

(setf *data*
      (let (results)
	(ppcre:do-register-groups (x) ("\\[(.*?)\\]" (car *lines*))
	  (push (parse x) results))
	(nreverse results)))

;; part 1
(defun pairs (items)
  (loop for i below (length items)
	append
	(loop for j below (length items)
	      collect (list (nth i items)
			      (nth j items)))))

(defun triplets (items)
  (loop for i below (length items)
	append
	(loop for j below (length items)
		append
		(loop for k below (length items)
			collect (list (nth i items)
				      (nth j items)
				      (nth k items))))))

(defun run-instr (instr state)
  (let ((new-state
	  (ecase (car instr)
	    (:append
	     (let ((s (coerce (write-to-string state) 'list))
		   (n (coerce (write-to-string (cadr instr)) 'list)))
	       (parse-integer (coerce (append s n) 'string))))
	    (:multiply (* state (cadr instr)))
	    (:divide (floor (/ state (cadr instr))))
	    (:convert
	     (let ((s (write-to-string state))
		   (a (car (coerce (write-to-string (cadr instr)) 'list)))
		   (b (car (coerce (write-to-string (caddr instr)) 'list))))
	       (parse-integer (coerce (loop for x across s collect
							   (if (eql x a)
							       b
							       x))
				      'string))))
	    (:octal (parse-integer (format nil "~8R" state)))
	    (:backspace (let ((new (coerce
				    (butlast (coerce (write-to-string state) 'list))
				    'string)))
			  (if (string= "" new)
			      0
			      (parse-integer new)))))))
    (if (> new-state 9999)
	state
	new-state)))

(defun run-seq (instructions)
  (let ((state 0))
    (loop for inst in instructions do
      (setf state (run-instr inst state)))
    state))

(let (numbers)
  (loop for n in *data* do
	(pushnew (run-instr n 0) numbers))
  (loop for instrs in (pairs *data*) do
	(pushnew (run-seq instrs) numbers))
  (loop for instrs in (triplets *data*) do
	(pushnew (run-seq instrs) numbers))
  (setf *answer* (apply #'+ numbers)))

(format t "part1: ~A~%" *answer*)

;; part 2

(defun invalid-inst (inst state prev-states)
  (cond
    ((= state 0)
     (cond
       ((eql (car inst) :divide) t)
       ((eql (car inst) :multiply) t)
       ((eql (car inst) :octal) t)
       ((eql (car inst) :backspace) t)
       ((and (eql (car inst) :convert) (> (cadr inst) 0)) t)))
    ((eql (car inst) :convert)
     (let ((digits (coerce (write-to-string state) 'list))
	   (a (car (coerce (write-to-string (cadr inst)) 'list))))
       (not (member a digits))))))

(defun accum-seq (seq max receiver prev-states check-better-path)
  (unless (> (length seq) max)
    (let ((cur-state (run-seq seq)))
      (funcall receiver cur-state (length seq))
      (unless (or (funcall check-better-path cur-state (length seq))
		  (member cur-state prev-states))
	(loop for inst in *data* do
	  (unless (invalid-inst inst cur-state prev-states)
	    (let ((new-seq (append seq (list inst))))
	      (accum-seq new-seq max receiver (cons cur-state prev-states) check-better-path))))))))

(let ((numbers (make-hash-table)))
  (accum-seq nil 3 #'(lambda (n len)
		       (let ((existing (gethash n numbers)))
			 (when (or (null existing) (> existing len))
			   (setf (gethash n numbers) len))))
	     nil
	     (lambda (n len)
	       (let ((existing (gethash n numbers)))
		 (and existing (< existing len)))))
  (setf *answer* (loop for n being the hash-keys of numbers summing n)))

(format t "part2: ~A~%" *answer*)

(let ((numbers (make-hash-table)))
  (accum-seq nil 25 #'(lambda (n len)
		       (let ((existing (gethash n numbers)))
			 (when (or (null existing) (> existing len))
			   (setf (gethash n numbers) len))))
	     nil
	     (lambda (n len)
	       (let ((existing (gethash n numbers)))
		 (and existing (< existing len)))))
  (setf *answer* (loop for n being the hash-keys of numbers summing n)))

(format t "part2: ~A~%" *answer*)

