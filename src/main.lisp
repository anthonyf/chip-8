(uiop:define-package #:chip-8
  (:use #:cl)
  (:mix #:chip-8/utils
	#:chip-8/display)
  (:export #:chip-8
	   #:init-memory
	   #:load-rom))

(uiop:define-package #:chip-8-user
  (:use #:cl)
  (:mix #:chip-8))

(in-package #:chip-8)



(defun main ()
  ())
