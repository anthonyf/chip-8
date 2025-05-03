;; rlwrap sbcl --load ncurses-dev.lisp

(load "dev.lisp")

(defvar *console-io* *terminal-io*) ; we will need it later
(ql:quickload :slynk)
(slynk:create-server :port 4005 :dont-close t)

(asdf:load-system "chip-8/ncurses")

(format t "Sleeping...~%")
(loop (sleep 1))
