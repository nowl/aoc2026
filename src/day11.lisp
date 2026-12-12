(in-package #:aoc2026)

#+cli
(defparameter *lines* (read-lines-from-file "data/11.txt"))
#-cli
(defparameter *lines* (read-lines-from-string "acc = acc + 48 if acc < 460
acc = 1538 - acc
acc = 2109 - acc if acc > 1055
acc = acc + 513
acc = acc + -8 if acc > 1554
acc = 3937 - acc
acc = 4773 - acc if acc > 2385
acc = acc + 1 if acc > 2380
acc = 4765 - acc if acc < 2382
acc = acc + -1 if acc < 2384
acc = 4769 - acc if acc < 2385
acc = acc + -359"))

(defparameter *data* nil)
(defparameter *answer* nil)

;; read data

(setf *data*
      (loop with map for line in *lines*
	    collect
	    (block block-result
	      (multiple-value-bind (match values) (ppcre:scan-to-strings "^acc\\s+=\\s+acc\\s+\\+\\s+(\\S+)$" line)
		(when match
		  (return-from block-result `(:always :add ,(parse-integer (elt values 0))))))
	      (multiple-value-bind (match values) (ppcre:scan-to-strings "^acc\\s+=\\s+acc\\s+\\+\\s+(\\S+)\\s+if\\s+acc\\s+<\\s(\\S+)$" line)
		(when match
		  (return-from block-result `(:less-than ,(parse-integer (elt values 1)) :add ,(parse-integer (elt values 0))))))
	      (multiple-value-bind (match values) (ppcre:scan-to-strings "^acc\\s+=\\s+acc\\s+\\+\\s+(\\S+)\\s+if\\s+acc\\s+>\\s(\\S+)$" line)
		(when match
		  (return-from block-result `(:greater-than ,(parse-integer (elt values 1)) :add ,(parse-integer (elt values 0))))))
	      (multiple-value-bind (match values) (ppcre:scan-to-strings "^acc\\s+=\\s+(\\S+)\\s+\\-\\s+acc$" line)
		(when match
		  (return-from block-result `(:always :sub ,(parse-integer (elt values 0))))))
	      (multiple-value-bind (match values) (ppcre:scan-to-strings "^acc\\s+=\\s+(\\S+)\\s+\\-\\s+acc\\s+if\\s+acc\\s+<\\s(\\S+)$" line)
		(when match
		  (return-from block-result `(:less-than ,(parse-integer (elt values 1)) :sub ,(parse-integer (elt values 0))))))
	      (multiple-value-bind (match values) (ppcre:scan-to-strings "^acc\\s+=\\s+(\\S+)\\s+\\-\\s+acc\\s+if\\s+acc\\s+>\\s(\\S+)$" line)
		(when match
		  (return-from block-result `(:greater-than ,(parse-integer (elt values 1)) :sub ,(parse-integer (elt values 0))))))
	      )))
;; part 1

(defun run-instruction (inst acc)
  (let ((op (car inst))
	(val (nth 1 inst)))
    (ecase op
      (:add (+ val acc))
      (:sub (- val acc)))))

(defun run-gated-instrucion (inst acc)
  (let ((condition (car inst))
	(condition-val (nth 1 inst)))
    (ecase condition
      (:always (run-instruction (cdr inst) acc))
      (:greater-than
       (if (> acc condition-val)
	   (run-instruction (cddr inst) acc)
	   acc))
      (:less-than
       (if (< acc condition-val)
	   (run-instruction (cddr inst) acc)
	   acc)))))

(defun run-program (program acc-value)
  (loop with acc = acc-value
	for instruction in program
	finally (return acc) do
	  ;;(format t "instruction ~A~%  acc before: ~A~%" instruction acc)
	  (setf acc (run-gated-instrucion instruction acc))
	  ;;(format t "  acc after: ~A~%" acc)
	))

(setf *answer* (run-program *data* 2026))

(format t "part 1: ~A~%" *answer*)

;; part 2

(defun run-instruction-on-range (inst range)
  (let ((op (car inst))
	(val (nth 1 inst)))
    (ecase op
      (:add (cons (+ val (car range)) (+ val (cdr range))))
      (:sub (cons (- val (car range)) (- val (cdr range)))))))

(defun reverse-inst (inst)
  (let ((op (car inst)))
    (ecase op
      (:add `(:add ,(- (cadr inst))))
      (:sub `(:sub ,(cadr inst))))))

(defun reverse-outer-inst (inst)
  (let ((condition (car inst)))
    (ecase condition
      (:always `(:always ,@(reverse-inst (cdr inst))))
      (:greater-than
       `(:when-output-greater-than ,(nth 1 inst) ,@(reverse-inst (cddr inst))))
      (:less-than
       `(:when-output-less-than ,(nth 1 inst) ,@(reverse-inst (cddr inst)))))))
 
(defun reverse-program (program)
  (loop with results
 	finally (return results)
 	for p in program do
	  (push (reverse-outer-inst p) results)))

(defun run-reverse-instruction (inst range)
  (let ((condition (car inst))
	(condition-val (nth 1 inst))
	results)
    (destructuring-bind (r-begin . r-end) range
      (ecase condition
	(:always (pushnew (run-instruction-on-range (cdr inst) range) results))
	(:when-output-greater-than
	 (destructuring-bind (range-begin . range-end) (run-instruction-on-range (cddr inst) range)
	   (cond ((> range-begin condition-val) (pushnew (cons range-begin range-end) results))
		 ((and (> range-end condition-val) (<= range-begin condition-val)) (pushnew (cons (1+ condition-val) range-end) results)))
	   (cond ((<= r-end condition-val) (pushnew (cons r-begin r-end) results))
		 ((and (> r-end condition-val) (<= r-begin condition-val)) (pushnew (cons r-begin condition-val) results)))))
	(:when-output-less-than
	 (destructuring-bind (range-begin . range-end) (run-instruction-on-range (cddr inst) range)
	   (cond ((< range-end condition-val) (pushnew (cons range-begin range-end) results))
		 ((and (< range-begin condition-val) (>= range-end condition-val)) (pushnew (cons range-begin (1- condition-val)) results)))
	   (cond ((>= r-begin condition-val) (pushnew (cons r-begin r-end) results))
		 ((and (< r-begin condition-val) (>= r-end condition-val)) (pushnew (cons condition-val r-end) results)))))))
    results))

(defun run-reverse-instructions (inst ranges)
  (loop with results
	finally (return results)
	for range in ranges do
	  (let ((result (run-reverse-instruction inst range)))
	    (loop for r in result do
	      (pushnew r results)))))

(defun order-ranges (ranges)
  (loop for range in ranges collect
	(destructuring-bind (s . e) range
	  (cons (min s e) (max s e)))))

(defun merge-ranges (ranges)
  (loop with results
	for range in (sort (order-ranges ranges) #'< :key #'car)
	finally (return results) do
	  (if (null results)
	      (push range results)
	      (destructuring-bind (ps . pe) (car results)
		(destructuring-bind (rs . re) range
		  (cond
		    ((> rs (1+ pe)) (push range results))
		    ((<= re pe) nil)		    
		    (t (pop results)
		       (push (cons ps re) results))))))))

(defun run-reverse-prog (program acc)
  (let ((results (list (cons acc acc))))
    (loop for inst in program do
      (format t "inst: ~A~%" inst)
      ;;(format t "  input: ~A~%" results)
      (setf results (merge-ranges (run-reverse-instructions inst results)))
      ;;(format t "  output: ~A~%" results)
	  )
    results))

(defun count-ranges (ranges)
  (loop for r in ranges summing
	(destructuring-bind (s . e) r
	  (1+ (- e s)))))

(setf *answer* (count-ranges (run-reverse-prog (reverse-program *data*) 2026)))

(format t "part 2: ~A~%" *answer*)
