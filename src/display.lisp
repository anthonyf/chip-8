(uiop:define-package #:chip-8/display
  (:use #:cl)
  (:local-nicknames (#:s #:sdl2))
  (:export
   #:run-with-sdl-display
   #:draw-pixel))

(in-package #:chip-8/display)

(defvar *display*)

(defclass sdl-display ()
  ((window :initarg :window)
   (renderer :initarg :renderer)
   (scale :initarg :scale)
   (bits :initform (make-array '(64 32) :element-type 'bit))))

(defmethod draw-pixel ((display sdl-display) x y)
  (with-slots (scale renderer bits) display
    (let ((bit (logxor 1 (aref bits x y))))
      (setf (aref bits x y) bit)
      (if (= 1 bit)
	  (s:set-render-draw-color renderer 255 255 255 255)
	  (s:set-render-draw-color renderer 0 0 0 255))
      (s:render-fill-rect renderer (s:make-rect (* x scale) (* y scale) scale scale)))))

(defun run-with-sdl-display (idle-fun &key (title "chip-8") (scale 10))
  (s:with-init (:everything)
    (s:with-window (win :title title :flags '(:shown) :w (* 64 scale) :h (* 32 scale))
      (s:with-renderer (renderer win :flags '(:accelerated))
	(let ((*display* (make-instance 'sdl-display :scale scale :window win :renderer renderer)))
	  (s:with-event-loop (:method :poll)
	    (:keyup
	     (:keysym keysym)
	     (when (sdl2:scancode= (sdl2:scancode-value keysym) :scancode-escape)
	       (sdl2:push-event :quit)))
	    (:idle ()	 
		   (let ((*window* win)
			 (*renderer* renderer))
		     (funcall idle-fun)))
	    (:quit () t)))))))

