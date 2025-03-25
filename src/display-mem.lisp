(uiop:define-package #:chip-8/display-mem
  (:use #:cl)
  (:mix #:chip-8/display)
  (:export
   #:display-mem))

(in-package #:chip-8/display-mem)

(defclass display-mem ()
  ((pixels :initform (make-array '(64 32) :element-type 'bit))))

(defmethod pixels ((display display-mem) x y)
  (with-slots (pixels) display
    (aref pixels x y)))

(defmethod (setf pixels) (b (display display-mem) x y)
  (with-slots (pixels) display
    (setf (aref pixels x y) b)))

(defmethod draw-pixel ((display display-mem) x y)
  (with-slots (pixels) display
    (let ((bit (logxor 1 (aref pixels x y))))
      (setf (aref pixels x y) bit)
      )))
