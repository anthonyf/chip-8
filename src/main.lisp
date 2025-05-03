(uiop:define-package #:chip-8
  (:use #:cl)
  (:shadowing-import-from #:chip-8/core #:step)
  (:mix-reexport #:chip-8/utils
		 #:chip-8/core)
  (:export ))

(uiop:define-package #:chip-8-user
  (:use #:cl)
  (:shadow #:step)
  (:mix #:chip-8))

(in-package #:chip-8)

(defun main ()
  )

