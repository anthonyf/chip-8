(uiop:define-package #:chip-8/ncurses/display
  (:use #:cl)
  (:shadowing-import-from #:chip-8 #:step)
  (:mix #:chip-8
	#:charms)
  (:local-nicknames (#:ll #:charms/ll))
  (:export #:run-with-ncurses
	   #:ncurses-display))

(in-package #:chip-8/ncurses/display)

(defparameter +min-width+ 64)
(defparameter +min-height+ 32)

(defclass ncurses-display ()
  ())

(defun check-terminal-size ()
  "Check if terminal is at least 64x32. Returns T if OK, NIL if too small."
  (let ((width (ll:getmaxx ll:*stdscr*))
        (height (ll:getmaxy ll:*stdscr*)))
    (if (and (>= width +min-width+)
             (>= height +min-height+))
        t
        (progn
          (clear-window *standard-window*)
          (move-cursor *standard-window* 0 0)
          (write-string-at-cursor *standard-window*
                                  (format nil "Terminal too small: ~dx~d (need ~dx~d). Press any key to exit."
                                          width height +min-width+ +min-height+))
          (refresh-window *standard-window*)
          (disable-non-blocking-mode *standard-window*)
          (get-char *standard-window*)
          nil))))

(defun run-with-ncurses (rom-file)
  (let* ((display (make-instance 'ncurses-display))
	 (chip-8 (make-instance 'chip-8 :display display)))
    (with-curses ()
      (disable-echoing)
      (enable-raw-input :interpret-control-characters t)
      (unless (check-terminal-size)
        (return-from run-with-ncurses))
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
