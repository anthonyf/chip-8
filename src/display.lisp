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

(defun draw-pixel (display x y)
  (with-slots (pixels) display
    (let ((bit (logxor 1 (aref pixels x y))))
      (setf (aref pixels x y) bit)
      )))

(defun clear-display (display)
  (loop for x from 0 to 64
	do (loop for y from 0 to 32
		 do (setf (pixels display x y) 0))))

(defun print-display (display)
  (loop for y from 0 to 32
	do (progn
	     (loop for x from 0 to 64
		   if (= 1 (pixels display x y))
		     do (princ "#")
		   else
		     do (princ " ")
		   end)
	     (terpri))))
