;;;; Whole programs: Snake, every mistake in one go, and a program as a file
;;;; in the editor.
(in-package #:xo-lisp/tests)

(tests-of "programs")

;;; --- A whole program ----------------------------------------------------

(defun example-with (name &rest more)
  "The forms of the example called NAME, and those written in MORE after."
  (append (xo-lisp:read-program
           (asdf:system-relative-pathname "chip8" (format nil "examples/~A.lisp" name)))
          (let ((*package* (find-package '#:xo-lisp-user)))
            (mapcar #'read-from-string more))))

(define-test "Snake compiles"
  (plusp (length (xo-lisp:compiled-bytes (compile-test (example-with "snake"))))))

(define-test "Snake is played for sixty turns, and all of it is still on the screen"
  (multiple-value-bind (value machine compiled)
      (run-program
       (example-with
        "snake"
        "(defun count-segments ()
           (let ((n 0)) (dolist (each *snake*) (incf n)) n))"
        ;; With no key down it goes to the right for ever, round the screen,
        ;; and eats whatever food is in its row.
        "(defun test-main ()
           (start)
           (dotimes (i 60) (turn))
           (if *alive* (- (count-segments) *score*) 99))")
       :main "TEST-MAIN")
    ;; The snake is in the first plane, in the field, and the food in the
    ;; second.
    (let* ((rows (chip8:screen-rows machine))
           (lit (loop for row in rows sum (count #\# row :end 96)))
           (food (loop for row in rows sum (count #\o row)))
           (segments (+ value (aref (chip8:machine-memory machine)
                                    (variable-address compiled "*SCORE*")))))
      ;; Each segment is a square of 9 pixels, and the food is 5.
      (values (and (eql value 3) (= lit (* 9 segments)) (= food 5))
              (format nil "~S segments more than the score, ~D segments, ~D pixels of it lit and ~D of the food."
                      value segments lit food)))))

(define-test "Snake eats what is ahead of it, counts it beside the field, and is one longer"
  (multiple-value-bind (value machine)
      (run-program
       (example-with
        "snake"
        ;; The food is put two squares ahead of the head, by hand.
        "(defun test-main ()
           (start)
           (draw-food)
           (setq *food-x* 8 *food-y* 8)
           (draw-food)
           (turn) (turn)
           (let ((n 0)) (dolist (each *snake*) (incf n)) (+ (* 10 *score*) n)))")
       :main "TEST-MAIN")
    (let* ((rows (chip8:screen-rows machine))
           (lit (loop for row in rows sum (count #\# row :end 96)))
           (food (loop for row in rows sum (count #\o row)))
           (panel (loop for row in rows sum (count #\# row :start 98))))
      ;; One eaten and four segments, the food put elsewhere, and a score
      ;; drawn.
      (values (and (eql value 14) (= lit 36) (= food 5) (plusp panel))
              (format nil "It gives ~S, with ~D pixels of the snake, ~D of the food and ~D of the score."
                      value lit food panel)))))

(define-test "Snake doesn't turn straight back the way it came, and dies of running into itself"
  (flet ((played (main name)
           (let ((*test* name))
             (run-program (example-with "snake" main) :main "TEST-MAIN"))))
    (let ((back (played "(defun test-main () (start) (turn-to 3) (turn) (if *alive* *direction* 99))"
                        "Snake, turned straight back"))
          (up (played "(defun test-main () (start) (turn-to 0) (turn) (if *alive* *direction* 99))"
                      "Snake, turned up"))
          ;; Five long, it goes up, back, down and into its own side.
          (round (played "(defun test-main ()
                            (start)
                            (push (make-segment :x 7 :y 8) *snake*)
                            (draw-square 7 8)
                            (push (make-segment :x 8 :y 8) *snake*)
                            (draw-square 8 8)
                            (turn-to 0) (turn)
                            (turn-to 3) (turn)
                            (let ((before *alive*))
                              (turn-to 2) (turn)
                              (if (and before (not *alive*)) 1 0)))"
                         "Snake, run into itself")))
      (values (and (eql back 1) (eql up 0) (eql round 1))
              (format nil "Turned back it goes ~S, turned up ~S, and run into itself gives ~S."
                      back up round)))))

(define-test "Snake turns only once between two moves, and not back into itself by two turns"
  (multiple-value-bind (value)
      (run-program
       (example-with
        "snake"
        ;; Up, and then left before it has moved: left is straight back
        ;; the way it last moved, so it goes up.
        "(defun test-main ()
           (start)
           (turn-to 0) (turn-to 3)
           (turn)
           (if *alive* *direction* 99))")
       :main "TEST-MAIN")
    (values (eql value 0) (format nil "It goes ~S." value))))

(define-test "Snake shows its name before the first game"
  (multiple-value-bind (value machine)
      (run-program
       (example-with "snake" "(defun test-main () (show-title) 1)")
       :main "TEST-MAIN")
    (declare (ignore value))
    ;; The five letters and a snake of six pieces in the first plane, and
    ;; its food in the second.
    (let ((first (loop for row in (chip8:screen-rows machine) sum (count #\# row)))
          (second (loop for row in (chip8:screen-rows machine) sum (count #\o row))))
      (values (and (= first (+ 15 18 18 14 18 (* 6 9))) (= second 5))
              (format nil "~D pixels are lit in the first plane, and ~D in the second."
                      first second)))))

(define-test "Snake sounds a low note for a turn, and one that rises for a meal"
  (flet ((heard (main name)
           (let ((*test* name))
             (multiple-value-bind (value machine)
                 (run-program (example-with "snake" main) :main "TEST-MAIN")
               (declare (ignore value))
               (list (coerce (chip8:machine-pattern machine) 'list)
                     (chip8:machine-pitch machine))))))
    (let ((note '(255 0 255 0 255 0 255 0 255 0 255 0 255 0 255 0))
          (heard (list (heard "(defun test-main () (start) (turn-to 0) 1)"
                              "Snake, turning")
                       (heard "(defun test-main () (start) (sound-meal) 1)"
                              "Snake, eating")
                       (heard "(defun test-main () (start) (sound-meal) (rise) 1)"
                              "Snake, a move after eating")
                       ;; A turn is not heard over the note of a meal.
                       (heard "(defun test-main () (start) (sound-meal) (rise) (rise) (turn-to 0) 1)"
                              "Snake, turning as a meal's note ends")
                       (heard "(defun test-main () (start) (sound-end) 1)"
                              "Snake, at the end"))))
      (values (and (every (lambda (one) (equal (first one) note)) heard)
                   (equal (mapcar #'second heard) '(70 100 130 70 30)))
              (format nil "The pitches are ~S." (mapcar #'second heard))))))

(define-test "Swarm compiles"
  (plusp (length (xo-lisp:compiled-bytes (compile-test (example-with "swarm"))))))

(define-test "Text compiles"
  (plusp (length (xo-lisp:compiled-bytes
                  (compile-test (example-with "text"))))))

(define-test "Text draws a line in its font, and a number digit by digit"
  (let* ((machine (nth-value 1 (run-program
                                (example-with
                                 "text"
                                 "(defun test-main ()
                                    (show \"XO\" 0)
                                    (show-number 907 20 9))")
                                :main "TEST-MAIN")))
         (rows (chip8:screen-rows machine))
         (wanted '("........................"
                   "........................"
                   "..#.#..#................"
                   "..#.#.#.#..............."
                   "...#..#.#..............."
                   "..#.#.#.#..............."
                   "..#.#..#................"
                   "........................"
                   "........................"
                   "............###.###.###."
                   "............#.#.#.#...#."
                   "............###.#.#..#.."
                   "..............#.#.#..#.."
                   "............##..###..#.."
                   "........................")))
    (values (and (loop for row in wanted
                       for shown in rows
                       always (string= row shown :end2 (length row)))
                 (= (lit wanted) (lit rows)))
            (format nil "The screen shows~%~{       ~A~%~}"
                    (mapcar (lambda (row) (subseq row 0 24))
                            (subseq rows 0 15))))))

(define-test "Swarm is played for six games, and takes no more of the heap than one game needs"
  (multiple-value-bind (value machine compiled)
      (run-program
       (example-with
        "swarm"
        ;; With no key down the ship stays where it is and fires to the
        ;; right, until a bug reaches it. Where the bugs come from is by
        ;; chance, so how long a game lasts is too.
        "(defun test-main ()
           (let ((turns 0))
             (declare (type (unsigned-byte 16) turns))
             (dotimes (game 6)
               (start)
               (dotimes (i 250) (when *alive* (turn) (incf turns))))
             turns))")
       :main "TEST-MAIN")
    (let ((used (heap-used compiled machine)))
      ;; The first bug comes on the thirty-second turn, so no game is
      ;; shorter than that. In 250 turns sixteen bugs come at the most, of six bytes each with the cell of the list, and a shot of
      ;; seven bytes is fired every eight turns and is gone within
      ;; thirty-two: what is freed is used again, or the heap would be
      ;; many times this.
      (values (and (>= value 192) (<= used 200))
              (format nil "~S turns were played, and ~D bytes of the heap were taken."
                      value used)))))

(defun swarm-score-panel (main)
  "What MAIN, written after Swarm, gives, and what is drawn to the right of
the field when it is done."
  (multiple-value-bind (value machine)
      (run-program (example-with "swarm" main) :main "TEST-MAIN")
    (values value
            (mapcar (lambda (row) (subseq row 98)) (chip8:screen-rows machine)))))

(define-test "Swarm counts the bugs shot beside the field, and no further than 99"
  (multiple-value-bind (counted panel)
      (swarm-score-panel
       "(defun test-main () (start) (dotimes (i 120) (count-bug)) *score*)")
    (multiple-value-bind (written wanted)
        ;; The noughts that START drew are taken off, and 99 drawn. It is
        ;; a second program, and is recorded under a name of its own.
        (let ((*test* "Swarm with 99 drawn as its score"))
          (swarm-score-panel
           "(defun test-main () (start) (draw-score) (setq *score* 99) (draw-score) *score*)"))
      (values (and (eql counted 99) (eql written 99) (equal panel wanted)
                   (some (lambda (row) (find #\# row)) panel))
              (format nil "The score is ~S, and it is drawn as ~S." counted panel)))))

(define-test "Swarm shows its name before the first game"
  (multiple-value-bind (value machine)
      (run-program
       (example-with "swarm" "(defun test-main () (show-title) 1)")
       :main "TEST-MAIN")
    (declare (ignore value))
    ;; The five letters and the ship in the first plane, and three bugs of
    ;; thirteen pixels in the second.
    (let ((first (loop for row in (chip8:screen-rows machine) sum (count #\# row)))
          (second (loop for row in (chip8:screen-rows machine) sum (count #\o row))))
      (values (and (= first (+ 15 18 18 18 18 13)) (= second (* 3 13)))
              (format nil "~D pixels are lit in the first plane, and ~D in the second."
                      first second)))))

(define-test "Swarm sounds a low note for a shot, and one that falls for a bug"
  (flet ((heard (main name)
           (let ((*test* name))
             (multiple-value-bind (value machine)
                 (run-program (example-with "swarm" main) :main "TEST-MAIN")
               (declare (ignore value))
               (list (coerce (chip8:machine-pattern machine) 'list)
                     (chip8:machine-pitch machine))))))
    (let ((note '(255 0 255 0 255 0 255 0 255 0 255 0 255 0 255 0))
          (heard (list (heard "(defun test-main () (start) (fire) 1)"
                              "Swarm, firing a shot")
                       (heard "(defun test-main () (start) (sound-bug) 1)"
                              "Swarm, shooting a bug")
                       (heard "(defun test-main () (start) (sound-bug) (fall) (fall) 1)"
                              "Swarm, two turns after a bug is shot")
                       ;; A shot is not heard over the note of a bug.
                       (heard "(defun test-main () (start) (sound-bug) (fall) (fire) 1)"
                              "Swarm, firing as a bug's note falls")
                       (heard "(defun test-main () (start) (sound-bug) (dotimes (i 5) (fall)) (fire) 1)"
                              "Swarm, firing when a bug's note is over"))))
      (values (and (every (lambda (one) (equal (first one) note)) heard)
                   (equal (mapcar #'second heard) '(80 140 100 120 80)))
              (format nil "The pitches are ~S." (mapcar #'second heard))))))

;;; --- Every mistake in one go, and the editor ----------------------------

(defun read-bytes (path)
  (with-open-file (stream path :element-type '(unsigned-byte 8))
    (let ((bytes (make-array (file-length stream) :element-type '(unsigned-byte 8))))
      (read-sequence bytes stream)
      bytes)))

(defun call-with-scratch-directory (function)
  "Call FUNCTION with a directory that is this run's alone, and is gone
afterwards: two runs at once don't write over each other's files."
  (let ((directory (uiop:ensure-directory-pathname
                    (merge-pathnames
                     (format nil "xo-lisp-test-~36R-~36R"
                             (get-universal-time)
                             (random (expt 36 8) (make-random-state t)))
                     (uiop:temporary-directory)))))
    (ensure-directories-exist directory)
    (unwind-protect (funcall function directory)
      (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore))))

(defun text-file (directory name &rest lines)
  (let ((path (merge-pathnames name directory)))
    (with-open-file (stream path :direction :output :if-exists :supersede)
      (format stream "~{~A~%~}" lines))
    path))

(defun compile-quietly (path)
  "Compile the file at PATH. Gives back what the compiler said, and whether
it failed."
  (let* ((failed nil)
         (said (with-output-to-string (*error-output*)
                 (let ((*standard-output* *error-output*))
                   (setf failed (nth-value 2 (compile-file path)))))))
    (values said failed)))

(define-checks "every mistake in one go, and the editor"
   (check "the mistakes of two definitions are both found"
     (let ((refusals (check-main
                      '((defun good () 1)
                        (defun one () (+ x 1))
                        (defun two () (let ((xs (list 1))) (cdr xs)))
                        (defun main () (good))))))
       (and (= 2 (length refusals))
            (typep (first refusals) 'xo-lisp:unknown-name)
            (eq 'one (xo-lisp:refusal-definition (first refusals)))
            (typep (second refusals) 'xo-lisp:borrow-outlives)
            (eq 'two (xo-lisp:refusal-definition (second refusals))))))
   (check "a program with no mistakes is compiled by the same"
     (multiple-value-bind (refusals compiled)
         (check-main '((defun main () 1)))
       (when compiled
         (note-bytes "what check-program compiles" (xo-lisp:compiled-bytes compiled)))
       (and (null refusals) (plusp (length (xo-lisp:compiled-bytes compiled))))))
   (call-with-scratch-directory
    (lambda (directory)
       (let ((bad (text-file directory "xo-lisp-test-bad.lisp"
                             "(in-package #:xo-lisp-user)"
                             "(defprogram bad)"
                             "(defun good () 1)"
                             ";; KEEP is not defined yet, which is no mistake yet."
                             "(defun bad (xs) (declare (owned xs)) (keep (move xs)) (car xs))"
                             "(defun wrong () (+ nothing 1))"
                             "(defun keep (xs) (declare (owned xs)) (car xs))"
                             "(defun loops (n) (if (= n 0) 0 (+ 1 (loops (- n 1)))))"
                             "(defun main () (good))"
                             "(build-rom \"xo-lisp-test-bad.ch8\")")))
         (multiple-value-bind (said failed) (compile-quietly bad)
           (check "a file with mistakes fails to compile" failed)
           (check "a mistake is reported at its definition"
             (search "There is no variable NOTHING" said))
           (check "a definition that waited for another is looked at again"
             (search "XS was moved" said))
           (check "recursion is found among the definitions so far"
             (search "LOOPS would be entered again" said))
           (check "and the definitions after a mistake are still taken"
             (= 6 (length xo-lisp::*editing*)))
           (check "no ROM is made of a program with mistakes"
             (search "no ROM was made" said))))
       (let* ((good (text-file directory "xo-lisp-test-good.lisp"
                               "(in-package #:xo-lisp-user)"
                               "(defprogram good)"
                               "(defvar *total* 0)"
                               "(defun add (n) (setq *total* (+ *total* n)))"
                               "(defun main () (add 40) (add 2) *total*)"
                               "(build-rom \"xo-lisp-test-good.ch8\")"))
              (rom (merge-pathnames "xo-lisp-test-good.ch8" directory)))
         (multiple-value-bind (said failed) (compile-quietly good)
           (declare (ignore said))
           (check "a file with no mistakes compiles" (not failed)))
         (check "loading it writes the ROM"
           (progn (when (probe-file rom) (delete-file rom))
                  (let ((*standard-output* (make-broadcast-stream)))
                    (load (compile-file-pathname good)))
                  (probe-file rom)))
         (check "and the ROM runs"
           (let ((machine (chip8:make-machine :platform :xo-chip))
                 (bytes (read-bytes rom)))
             (note-bytes "the ROM a file writes when it is loaded" bytes)
             (chip8:load-rom machine bytes)
             (loop repeat 10000 until (chip8:machine-fault machine)
                   do (chip8:step-machine machine))
             (= 42 (aref (chip8:machine-v machine) 0))))
         (xo-lisp::start-program))
       ;; A form that defines nothing is no macro of the compiler's: the
       ;; Lisp that compiles the file does it, and it is not in the ROM.
       ;; That is said where the ROM is made.
       (let ((file (text-file directory "xo-lisp-test-forms.lisp"
                              "(in-package #:xo-lisp-user)"
                              "(defprogram forms)"
                              "(defvar *total* 40)"
                              "(setf *total* 3)"
                              "(progn (defun helper () 2))"
                              "(defun main () *total*)"
                              "(build-rom \"xo-lisp-test-forms.ch8\")")))
         (multiple-value-bind (said failed) (compile-quietly file)
           (declare (ignore failed))
           (check "a form outside a function, in a file that Lisp compiles, is said to be left out"
             (and (search "1 form of this file" said)
                  (search "not in the ROM" said)
                  (search "(SETF *TOTAL* 3)" said))))
         (check "a definition compiled again alone is not held to where it was written"
           (progn
             (xo-lisp::start-program)
             (dolist (form '((xo-lisp-user::defvar *x* 1)
                             (xo-lisp-user::defun main () *x*)
                             (xo-lisp-user::defvar *speed* 3)
                             (xo-lisp-user::defvar *x* (* 2 *speed*))))
               (xo-lisp::note-definition form))
             (and (null (xo-lisp::check-editing :partial t))
                  (typep (first (xo-lisp::check-editing :main "MAIN")) 'xo-lisp:unknown-name))))
         (xo-lisp::start-program)))))

;;; --- A program is what is written outside its functions -------------------
;;;
;;; Nothing is called that the program does not call: MAIN is a function
;;; like any other, and a program that wants it done writes the call.

(defun global-after (forms name)
  "What the global variable called NAME holds, a byte, once the program
of FORMS has ended. Nothing is named for it to call last."
  (multiple-value-bind (value machine compiled) (run-program forms :main nil)
    (declare (ignore value))
    (aref (chip8:machine-memory machine) (variable-address compiled name))))

(define-test "a program does what it calls, and MAIN is called because it says so"
  (eql 7 (global-after '((defvar *a* 1)
                         (defun main () (setf *a* 7))
                         (main))
                       "*A*")))

(define-test "a function called MAIN that the program does not call is not done"
  (eql 2 (global-after '((defvar *a* 1)
                         (defun main () (setf *a* 7))
                         (setf *a* 2))
                       "*A*")))

(define-test "what is written after the call of MAIN is done after it"
  (eql 8 (global-after '((defvar *a* 1)
                         (defun main () (setf *a* 7))
                         (main)
                         (incf *a*))
                       "*A*")))

(define-test "a program may begin in a function of any name"
  (eql 5 (global-after '((defvar *a* 1)
                         (defun play () (setf *a* 5))
                         (play))
                       "*A*")))

(define-test "a program of definitions alone is refused, and told to call MAIN"
  (multiple-value-bind (ok said)
      (refused '((defvar *a* 1) (defun main () *a*)) 'xo-lisp:malformed-form
               :says "This program does nothing" :main nil)
    (values (and ok
                 (refused '((defun main () 1)) 'xo-lisp:malformed-form
                          :says "(main) at the end" :main nil)
                 ;; With no MAIN there is none to tell it to call.
                 (not (refused '((defun play () 1)) 'xo-lisp:malformed-form
                               :says "(main)" :main nil)))
            said)))

(define-test "a program that is not all written is not refused for doing nothing"
  (null (xo-lisp:check-program '((defvar *a* 1) (defun main () *a*)) :partial t)))

(define-test "BUILD-ROM, in a program read as text, is the call of MAIN where it is written"
  (and (eql 7 (global-after '((defvar *a* 1)
                              (defun main () (setf *a* 7))
                              (xo-lisp:build-rom "a.ch8"))
                            "*A*"))
       (refused '((defvar *a* 1) (xo-lisp:build-rom "a.ch8")) 'xo-lisp:unknown-name
                :says "for BUILD-ROM to call" :main nil)))

(define-test "BUILD-ROM, in a program read as text, calls the function it names"
  (and (eql 5 (global-after '((defvar *a* 1)
                              (defun play () (setf *a* 5))
                              (defun main () (setf *a* 7))
                              (xo-lisp:build-rom "a.ch8" "PLAY"))
                            "*A*"))))

(define-test "the text of a program with no call is refused, and a call makes it a ROM"
  (multiple-value-bind (problems compiled) (xo-lisp:check-text "(defun main () 1)")
    (multiple-value-bind (none rom) (xo-lisp:check-text "(defun main () 1)
(main)")
      (when rom (note-rom rom))
      (values (and (null compiled) (= 1 (length problems))
                   (search "This program does nothing"
                           (xo-lisp:problem-message (first problems)))
                   (null none) rom t)
              (format nil "It has ~S and ~S." problems none)))))

(define-test "BUILD-ROM, read as text, takes the name quoted, and in small letters"
  (and (eql 5 (global-after '((defvar *a* 1)
                              (defun play () (setf *a* 5))
                              (xo-lisp:build-rom "a.ch8" 'play))
                            "*A*"))
       (let ((*test* nil))
         (eql 5 (global-after '((defvar *a* 1)
                                (defun play () (setf *a* 5))
                                (xo-lisp:build-rom "a.ch8" "play"))
                              "*A*")))
       (refused '((defvar *a* 1) (defun play () 1) (xo-lisp:build-rom "a.ch8" (car x)))
                'xo-lisp:malformed-form :says "as a string or a quoted name" :main nil)
       ;; A name that is not quoted is a variable to Lisp.
       (refused '((defvar *a* 1) (defun play () 1) (xo-lisp:build-rom "a.ch8" play))
                'xo-lisp:malformed-form :says "as a string or a quoted name" :main nil)
       (refused '((defvar *a* 1) (defun play () 1) (xo-lisp:build-rom "a.ch8" "PLAY" 3))
                'xo-lisp:malformed-form :says "and is given 3 things" :main nil)
       ;; It is looked at as much where the function to call is named
       ;; by whoever compiles the program.
       (refused '((defvar *a* 1) (defun play () 1) (xo-lisp:build-rom "a.ch8" (car x)))
                'xo-lisp:malformed-form :says "as a string or a quoted name" :main "PLAY")))

(define-checks "BUILD-ROM takes the name quoted in a file that Lisp compiles too"
  (call-with-scratch-directory
   (lambda (directory)
     (unwind-protect
         (let* ((file (text-file directory "xo-lisp-test-named.lisp"
                                 "(in-package #:xo-lisp-user)"
                                 "(defprogram named)"
                                 ";; MAIN is a function like any other."
                                 "(defun main (n) (+ n 2))"
                                 "(defun play () (main 40))"
                                 "(build-rom \"xo-lisp-test-named.ch8\" 'play)"))
                (rom (merge-pathnames "xo-lisp-test-named.ch8" directory))
                (bare (text-file directory "xo-lisp-test-bare.lisp"
                                 "(in-package #:xo-lisp-user)"
                                 "(defprogram bare)"
                                 "(defun play () 42)"
                                 "(build-rom \"xo-lisp-test-bare.ch8\" play)")))
           (multiple-value-bind (said failed) (compile-quietly file)
             (declare (ignore said))
             (check "the file compiles" (not failed)))
           (check "loading it writes a ROM that calls the function named"
             (progn
               (let ((*standard-output* (make-broadcast-stream)))
                 (load (compile-file-pathname file)))
               (and (probe-file rom)
                    (let ((machine (chip8:make-machine :platform :xo-chip)))
                      (chip8:load-rom machine (read-bytes rom))
                      (loop repeat 10000 until (chip8:machine-fault machine)
                            do (chip8:step-machine machine))
                      (= 42 (aref (chip8:machine-v machine) 0))))))
           (multiple-value-bind (said failed) (compile-quietly bare)
             (check "a name that is not quoted is refused, as it is read as text"
               (and failed (search "as a string or a quoted name" said))))
           (multiple-value-bind (said failed)
               (compile-quietly
                (text-file directory "xo-lisp-test-put.lisp"
                           "(in-package #:xo-lisp-user)"
                           "(defprogram put)"
                           "(defun play () 42)"
                           "(list 1 2)"
                           "(build-rom \"xo-lisp-test-put.ch8\" 'play)"))
             (declare (ignore failed))
             (check "a form left out is to be put in the function that is named"
               (search "in PLAY, or compile the file" said)))
           ;; What is found only where code is made is found at the
           ;; definition, in what MAIN reaches, before BUILD-ROM is come to.
           (multiple-value-bind (said failed)
               (compile-quietly
                (text-file directory "xo-lisp-test-late.lisp"
                           "(in-package #:xo-lisp-user)"
                           "(defprogram late)"
                           "(defvar *k* 1)"
                           "(defun main () (ash 1 *k*))"
                           "(defvar *z* 0)"))
             (check "what making the code finds is said at the definition"
               (and failed (search "ASH shifts by a number" said))))
           ;; A function whose name is MAIN in other letters is not taken
           ;; for the one called last while the program is being written.
           (multiple-value-bind (said failed)
               (compile-quietly
                (text-file directory "xo-lisp-test-other.lisp"
                           "(in-package #:xo-lisp-user)"
                           "(defprogram other)"
                           "(defun main () 1)"
                           "(defun |Main| (x) x)"
                           "(defun main (&key x &rest y) 2)"
                           "(defvar *q* 1)"))
             (check "no other function is taken for a MAIN that is refused"
               (and failed
                    (search "&REST" said)
                    (not (search "is the function to call last" said)))))
           (check "what is no name is said in one line, wherever it is printed"
             (let ((said (handler-case
                             (macroexpand-1 '(xo-lisp:build-rom "x" (1 2 3 4 5 6 7)))
                           (error (c) (princ-to-string c)))))
               (and (stringp said)
                    (search "(1 2 3 4 ...) is neither" said)
                    (not (find #\Newline said))))))
       (xo-lisp::start-program)))))

(define-test "a function of the program's called BUILD-ROM is called like any other"
  (eql 9 (global-after '((defvar *a* 1)
                         (defun xo-lisp:build-rom (n) (setf *a* n))
                         (xo-lisp:build-rom 9))
                       "*A*")))

(define-test "a program with nothing in it is told so, and what is no form is not told it does nothing"
  (flet ((messages (text)
           (mapcar #'xo-lisp:problem-message (xo-lisp:check-text text))))
    (let ((empty (messages ""))
          (stray (messages "5"))
          (begun (messages "(defun f () 1)
(1 2)")))
      (values (and (= 1 (length empty))
                   ;; A macro that is refused was still written to do something.
                   (equal '(t) (mapcar (lambda (message)
                                         (and (search "The macro M can't take this" message) t))
                                       (messages "(defmacro m (a) a)
(m)")))
                   ;; (main) is said only where there is a MAIN for it to call.
                   (search "(main)" (first (messages "(defun main () 1)")))
                   (let ((said (first (messages "(defun |main| () 1)"))))
                     (and (search "This program does nothing" said)
                          (not (search "(main)" said))))
                   (search "There is nothing in this program" (first empty))
                   (= 1 (length stray))
                   (search "This is not a definition" (first stray))
                   (= 1 (length begun))
                   (search "This is not a definition" (first begun)))
              (format nil "They say ~S, ~S and ~S." empty stray begun)))))

(define-test "a function named to be called last, that takes arguments, is shown where it is"
  (let ((problems (xo-lisp:check-text "(defvar *a* 1)
(defun play (n) n)" :main "PLAY")))
    (values (and (= 1 (length problems))
                 (eql 2 (xo-lisp:problem-start-line (first problems)))
                 (search "PLAY is the function to call last, with no arguments"
                         (xo-lisp:problem-message (first problems))))
            (format nil "It has ~S." problems))))

(define-test "a function called last that is written in place of its call gives what it gives"
  (eql 300 (run-program '((declaim (inline main)) (defun main () 300)))))

(define-test "and so does one of another name, that gives a number below nought"
  (eql -3 (run-program '((declaim (inline play)) (defun play () -3)) :main "PLAY")))

(define-test "a LAMBDA is called where it is written outside a function"
  (and (eql 5 (global-after '((defvar *a* 1) ((lambda (x) (setf *a* x)) 5)) "*A*"))
       (refused '((defvar *a* 1) ((car x) 5))
                'xo-lisp:malformed-form :says "is not a function" :main nil)
       (refused '((defvar *a* 1) (1 2))
                'xo-lisp:malformed-form :says "This is not a definition" :main nil)))

(define-test "a BUILD-ROM read as text before the function it calls is said to come too soon"
  (let ((messages (mapcar #'xo-lisp:problem-message
                          (xo-lisp:check-text "(build-rom \"x.ch8\")
(defun main () 1)"))))
    (values (and (= 1 (length messages))
                 (search "MAIN is defined further on" (first messages)))
            (format nil "It says ~S." messages))))

(define-test "a macro that comes to no form, outside a function, is said to be that"
  (let ((messages (mapcar #'xo-lisp:problem-message
                          (xo-lisp:check-text "(defmacro m () nil)
(m)"))))
    (values (equal messages
                   '("The macro M comes to NIL here, which is no form that does anything outside a function."))
            (format nil "It says ~S." messages))))

(define-test "a list that does not end, outside a function, is said to be that"
  (and (refused '((defvar *a* 1) (setf *a* . 5))
                'xo-lisp:malformed-form :says "A form has to be a list that ends" :main nil)
       (equal '("A form has to be a list that ends.")
              (mapcar #'xo-lisp:problem-message
                      (xo-lisp:check-text "(defun f () 1)
(f . 5)")))))

(define-test "a form too deep to follow is called a form, and a definition a definition"
  (flet ((deep () (let ((form 1)) (dotimes (i 3000 form) (setf form (list '+ 1 form)))))
         (said (forms)
           (handler-case (progn (xo-lisp:compile-program forms) "")
             (xo-lisp:xo-lisp-error (c) (princ-to-string c)))))
    (let ((form (said `((defvar *a* 1) (setf *a* ,(deep)))))
          (definition (said `((defvar *a* ,(deep)) (setf *a* 1)))))
      (values (and (search "The form that begins (SETF " form)
                   (not (search "In *A*" form))
                   (search "The definition that begins (DEFVAR " definition)
                   (search "In *A*" definition))
              (format nil "They say ~S and ~S." form definition)))))

(define-test "a function named to be called last may have arguments it need not be given"
  (eql 7 (run-program '((defun play (&optional (n 7)) n)) :main "PLAY")))
