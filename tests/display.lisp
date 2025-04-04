(uiop:define-package #:chip-8/tests/display
  (:use #:cl)
  (:mix #:rove
	#:chip-8/display
	#:chip-8/sdl-display))

(in-package #:chip-8/tests/display)

(deftest display
  )
