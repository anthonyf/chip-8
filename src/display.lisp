(uiop:define-package #:chip-8/display
  (:use #:cl)
  (:local-nicknames (#:s #:sdl2))
  (:export
   #:run-with-sdl-display
   #:draw-pixel
   #:clear-display
   #:exit
   #:*display*))

(in-package #:chip-8/display)

(defvar *display*)
(defvar *window*)
(defvar *renderer*)

(defclass sdl-display ()
  ((window :initarg :window)
   (renderer :initarg :renderer)
   (scale :initarg :scale)
   (pixels :initform (make-array '(64 32) :element-type 'bit))))

(defmethod draw-pixel ((display sdl-display) x y)
  (with-slots (scale renderer pixels) display
    (let ((bit (logxor 1 (aref pixels x y))))
      (setf (aref pixels x y) bit)
      (if (= 1 bit)
	  (s:set-render-draw-color renderer 255 255 255 255)
	  (s:set-render-draw-color renderer 0 0 0 255))
      (s:render-fill-rect renderer (s:make-rect (* x scale) (* y scale) scale scale)))))

(defmethod pixels ((display sdl-display) x y)
  (with-slots (pixels) display
    (aref pixels x y)))

(defmethod (setf pixels) (b (display sdl-display) x y)
  (with-slots (pixels) display
    (setf (aref pixels x y) b)))

(defun clear-display (display)
  (loop for x from 0 to 64
	do (loop for y from 0 to 32
		 do (setf (pixels display x y) 0))))

(defun exit ()
  (sdl2:push-event :quit))

(defun run-with-sdl-display (idle-fun &key (title "chip-8") (scale 10))
  (s:with-init (:everything)
    (s:with-window (*window* :title title :flags '(:shown) :w (* 64 scale) :h (* 32 scale))
      (s:with-renderer (*renderer* *window* :flags '(:accelerated))
	(let ((*display* (make-instance 'sdl-display :scale scale :window *window* :renderer *renderer*)))
	  (s:with-event-loop (:method :poll)
	    (:keyup
	     (:keysym keysym)
	     (when (sdl2:scancode= (sdl2:scancode-value keysym) :scancode-escape)
	       (sdl2:push-event :quit)))
	    (:idle ()
		   (sdl2:set-render-draw-color *renderer* 255 255 255 255)
		   (sdl2:render-clear *renderer*)
		   (funcall idle-fun)
		   (sdl2:render-present *renderer*))
	    (:quit () t)))))
    (princ "Window Closed")
    (terpri)))

