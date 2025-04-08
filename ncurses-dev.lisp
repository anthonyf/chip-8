;; rlwrap sbcl --load ncurses-dev.lisp

(require :asdf)

(defvar *console-io* *terminal-io*) ; we will need it later
(asdf:load-system "slynk")
(slynk:create-server :port 4005 :dont-close t)

(asdf:load-system "chip-8/ncurses")

(loop (sleep 1))
