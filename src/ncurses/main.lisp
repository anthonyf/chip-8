(uiop:define-package #:chip-8/ncurses
  (:use #:cl)
  (:shadowing-import-from #:chip-8 #:step)
  (:mix #:chip-8
	#:chip-8/ncurses/display)
  (:export #:main))

(in-package #:chip-8/ncurses)

(defun main ()
  (let* ((rom-file #P"~/git/chip-8/ROMs/IBM Logo.ch8")
	 (display (make-instance 'ncurses-display))
	 (chip-8 (make-instance 'chip-8 :display display)))
    (run-program rom-file :chip-8 chip-8 )))
