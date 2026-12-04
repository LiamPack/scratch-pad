(defpackage :d1
  (:use :cl)
  (:export :d1))

(in-package :d1)

(defun get-input ()
  (with-open-file
      (stream "input.txt")
    (loop for line = (read-line stream nil)
	  while line
	  collect (parse-integer line))))

(defun d1 (input)
  (let ((input (get-input))
	(h (make-hash-table))
	(numbers '())
	(p1 nil)
	(p2 nil))
    (dolist (i input)
      (incf (gethash i h 0)))
    (maphash (lambda (k v) (push (list k v) numbers)) h)
    (setf numbers (sort numbers #'> :key #'second))

    (setf p1 (reduce #'* (subseq numbers 0 (min 3 (length numbers)))
		     :key #'first :initial-value 1))
    (setf p2 (reduce #'* (last numbers 3)
		     :key #'first :initial-value 1))
    (list p1 p2)))
;; (d1 (get-input))
;; contraptions, gizmos, apparatuses.
