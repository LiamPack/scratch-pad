(defpackage :d2
  (:use :cl)
  (:export :d2))

(in-package :d2)

(defun get-input ()
  (with-open-file (stream "input.txt")
    (read-line stream)))


(defun color-pos (c)
  (position c "roygbv"))

(defun color-> (c1 c2)
  (cond
    ((eq c2 #\r) nil)
    ((eq c1 #\r) t)
    (t (> (color-pos c1) (color-pos c2))))
  )

(defun d2 ()
  (let ((input (get-input)))  
    (print (traverse input #\r 0 0))
    (print (traverse (sort input #'color->)
		     #\r 0 0))))

(defun traverse (input c d i)
  (if (< i (length input))
      (let* ((current-color (aref input i))
	     (dist (mod (- 
			   (color-pos current-color) (color-pos c))
			(length "roygbv")))
	     )
	(when (= dist 0) (setf dist (length "roygbv")))
	(traverse input current-color (+ dist d) (+ i 1)))
      d
      ))

;; convert colors to indicies. starting at red = 0. blue = 4.

;; example: goobb, starting at red. we traverse roygbvroygbv ...
;;          g = 3, so we travel 3.                 ^
;;          o = 1, which is 2 behind g, so another  4  ^
;; if we’re at color k, and the next input is color j, we travel:
;;                   j-k mod 6
