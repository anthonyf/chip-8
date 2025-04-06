(uiop:define-package #:chip-8/display
  (:use #:cl)
  (:local-nicknames (#:s #:sdl2))
  (:export
   #:pixels
   #:draw-pixel
   #:clear-display
   #:print-display))

(in-package #:chip-8/display)

(defgeneric pixels (display x y))
(defgeneric (setf pixels)(value display x y))

(defun clear-display (display)
  (loop for x from 0 below 64
	do (loop for y from 0 below 32
		 do (setf (pixels display x y) 0))))

(defun print-display (display)
  (loop for y from 0 below 32
	do (progn
	     (loop for x from 0 below 64
		   if (= 1 (pixels display x y))
		     do (princ "#")
		   else
		     do (princ "_")
		   end)
	     (terpri))))

(defun draw-pixel (display x y pixel)
  (logior pixel (if (and (>= x 0)
			 (>= y 0)
			 (< x 64)
			 (< y 32))
		    (with-slots (pixels) display
		      (let ((bit (logxor pixel (aref pixels x y))))
			(setf (aref pixels x y) bit)
			bit))
		    0)))
