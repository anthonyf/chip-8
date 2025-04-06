(uiop:define-package #:chip-8/ncurses/display
  (:use #:cl)
  (:shadowing-import-from #:chip-8 #:step)
  (:mix #:chip-8
	#:chip-8/display-mem
	#:charms))

(in-package #:chip-8/ncurses/display)

(defclass ncurses-display (display-mem)
  ())

(defun run-with-ncurses (rom-file)
  (with-curses ()
    (cl-charms:disable-echoing)))

#+nil(defmethod (setf pixels) (b (display ncurses-display) x y)
  (call-next-method)
  (with-slots (pixels) display
    (move-cursor *standard-window* x y)
    (with-restored-cursor *standard-window*
      (write-char-at-cursor *standard-window*
			    (if (aref pixels x y)
	   )))
    )
  b)
