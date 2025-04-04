(uiop:define-package #:chip-8/tests/sdl-display
  (:use #:cl)
  (:mix #:rove
	#:chip-8/display
	#:chip-8/sdl-display))

(in-package #:chip-8/tests/sdl-display)

(deftest display
  (testing "run-with-sdl-display"
    (ng (signals (run-with-sdl-display
		  (lambda ()
		    (draw-pixel *display* 0 0)
		    (draw-pixel *display* 1 1)
		    (draw-pixel *display* 1 1)
		    (draw-pixel *display* 62 30)
		    (draw-pixel *display* 63 31)
		    (exit)
		    ))))))
