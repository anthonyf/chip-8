(uiop:define-package #:chip-8/clog
  (:use #:cl)
  (:mix #:clog)
  (:export #:main))

(in-package #:chip-8/clog)

;; Define our CLOG application
(defun on-new-window (body)           ; Define the function called on-new-window
  "On-new-window handler."            ; Optional docstring to describe function

  (let* ((hello-element                ; hello-element is a local variable that
                                      ; will be bound to our new CLOG-Element

      ;; This application simply creates a CLOG-Element as a child to the
      ;; CLOG-body object in the browser window.

      ;; A CLOG-Element represents a block of HTML (we will later see ways to
      ;; directly create buttons and all sorts of HTML elements in more
      ;; lisp-like ways with no knowledge of HTML or JavaScript.
	   (create-child body "<h1>Hello World! (click me!)</h1>"))
	 (timer-element (create-child body "<h1>Timer</h1>"))
	 (timer-count 0)
	 (canvas (create-canvas body :width (* 64 16) :height (* 32 16) ))
	 (ctx (create-context2d canvas))
	 (click-count 0))
    

    (set-on-click hello-element      ; Now we set a function to handle clicks
          (lambda (obj)              ; In this case we use an anonymous function
            (setf (color hello-element) "green")
	    (setf (inner-html obj) (format nil "Hello World! ~d (click me!)" (incf click-count)))
	    (setf (stroke-style ctx) "red")
	    (move-to ctx 10 10)
	    (line-to ctx 100 100)
	    (path-stroke ctx)))
    (loop while t
	  do (setf (inner-html timer-element) (format nil "Timer Count: ~d" (incf timer-count)))
	  do (sleep 1))))

;; To see all the events one can set and the many properties and styles that
;; exist, refer to the CLOG manual or the file clog-element.lisp


(defun main ()   ; Define the function called start-main
  "Start main."        ; Optional docstring to describe function

  ;; Initialize the CLOG system
  (initialize 'on-new-window )
  ;; Set the function on-new-window to execute
  ;; every time a browser connection to our app.
  ;; #' tells Common Lisp to pass the function
  ;; to intialize and not to execute it.


  ;; Open a browser to http://12.0.0.1:8080 - the default for CLOG apps
  (open-browser))
