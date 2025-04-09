(uiop:define-package #:chip-8/ncurses/display
  (:use #:cl)
  (:shadowing-import-from #:chip-8 #:step)
  (:mix #:chip-8
	#:charms)
  (:export #:run-with-ncurses
	   #:ncurses-display))

(in-package #:chip-8/ncurses/display)

(defclass ncurses-display ()
  ())

(defun run-with-ncurses (rom-file)
  (let* ((display (make-instance 'ncurses-display))
	 (chip-8 (make-instance 'chip-8 :display display)))
    (with-curses ()
      (disable-echoing)
      (enable-raw-input :interpret-control-characters t)
      (enable-non-blocking-mode *standard-window*)
      (step-program rom-file :chip-8 chip-8)
      (loop :named driver-loop
	    :for c := (get-char *standard-window*
				:ignore-error t)
	    :do (progn
		  (case c
                    ((nil) nil)
                    ((#\q #\Q) (return-from driver-loop)))
		  (step chip-8)
		  (draw-screen display chip-8)
		  (refresh-window *standard-window*)
		  )))))

(defmethod draw-screen ((display ncurses-display) chip-8)
  (loop for y from 0 below 32
	do (loop for x from 0 below 64
		 do (progn
		      (move-cursor *standard-window* x y)
		      (with-restored-cursor *standard-window*
			;;(format t "x:~d y:~d pixel: ~s~%" x y(pixels display x y))
			(write-char-at-cursor *standard-window*
					      (if (= 1 (pixels chip-8 x y))
						  #\*
						  #\_)))))))
