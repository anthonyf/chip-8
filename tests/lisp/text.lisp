;;;; A program as text: what is wrong with it, and where in the text.
(in-package #:xo-lisp/tests)

(tests-of "text")

(defun problems-of (text)
  "What CHECK-TEXT finds wrong with TEXT, each as (start-line start-column
end-line end-column message), and whether a ROM came of it."
  (multiple-value-bind (problems compiled) (xo-lisp:check-text text :main "MAIN")
    (values (loop for problem in problems
                  collect (list (xo-lisp:problem-start-line problem)
                                (xo-lisp:problem-start-column problem)
                                (xo-lisp:problem-end-line problem)
                                (xo-lisp:problem-end-column problem)
                                (xo-lisp:problem-message problem)))
            (and compiled t))))

(defmacro define-text-tests (&body tests)
  "Each of TESTS is (name text problem ...): the program in TEXT, lines and
all, has just those problems, in that order. A problem is (start-line
start-column end-line end-column says), where SAYS is part of its message,
or (nil says) for one that has no place. With no problems the text is to
compile."
  `(progn
     ,@(loop for (name text . wanted) in tests
             collect
             `(define-test ,name
                (multiple-value-bind (found compiled) (problems-of ,text)
                  (values
                   (and (eq compiled ,(null wanted))
                        (= (length found) ,(length wanted))
                        (every (lambda (found wanted)
                                 (let ((says (first (last wanted)))
                                       (place (butlast wanted)))
                                   (and (search says (fifth found))
                                        (equal (subseq found 0 4)
                                               (if (first place)
                                                   place
                                                   '(nil nil nil nil))))))
                               found ',wanted))
                   (format nil "It has ~S~:[~;, and compiles~]." found compiled)))))))

(define-text-tests
  ("text with nothing wrong in it compiles"
   "(defun main () 1)")
  ("a call of a function that isn't there is shown where the call is"
   "(defun main ()
  (let ((l (list 1 2)))
    (frob l)
    (first l)))"
   (3 4 3 12 "There is no function FROB"))
  ("a name that isn't there is shown where it is written, if that is once"
   "(defun helper (a) (+ a nope))
(defun main () (helper 1))"
   (1 23 1 27 "There is no variable NOPE"))
  ("a name written more than once in its definition is shown in the form it is refused in, if it is there once"
   "(defun main ()
  (let ((l (list 1 2)))
    (let ((m (move l)))
      (+ (first l) (first m)))))"
   (4 16 4 17 "L was moved"))
  ("each definition's problem is shown, in the order they are written"
   ";; Two mistakes.
(defun one () (zip))

(defun main () (one) (zap))"
   (2 14 2 19 "There is no function ZIP")
   (4 21 4 26 "There is no function ZAP"))
  ("a wrong type is shown at the form that has it"
   "(defun main () (car 5))"
   (1 15 1 22 "is wanted"))
  ("what a macro of the program's was given is shown where it was written"
   "(defmacro twice (x) `(progn ,x ,x))
(defun main () (twice (zap 1)))"
   (2 22 2 29 "There is no function ZAP"))
  ("a bracket left open is shown at the definition it is missing from"
   "(defun fine () 1)
(defun main () (list 1 2)
(defun other () 3)"
   (2 0 2 1 "is left open"))
  ("a bracket too many is shown where it is"
   "(defun main () 1))"
   (1 17 1 18 "This can't be read"))
  ("a package that isn't there is shown at the end of the name"
   "(defun main () foo:bar)"
   (1 21 1 22 "This can't be read"))
  ("what is read when the program is can't be written"
   "(defun main () #.(+ 1 2))"
   (1 23 1 24 "This can't be read"))
  ("a form that is no list is shown where it is, after a comment"
   "; A stray word.
  main
(defun main () 1)"
   (2 2 2 6 "This is not a definition"))
  ("the same word twice outside a definition is shown at each"
   "foo
bar
foo
(defun main () 1)"
   (1 0 1 3 "This is not a definition")
   (2 0 2 3 "This is not a definition")
   (3 0 3 3 "This is not a definition"))
  ("a form that is no list is shown after a long comment, and not with it"
   "#| A long #| comment |# here. |# foo
(defun main () 1)"
   (1 33 1 36 "This is not a definition"))
  ("an empty list outside a definition is shown, and doesn't give the want of MAIN its place"
   "() (defun other () 1)"
   (1 0 1 2 "This is not a definition")
   (nil "There is no function MAIN"))
  ("NIL and a word outside a definition, twice each, are each shown where they are"
   "nil foo nil foo (defun main () 1)"
   (1 0 1 3 "This is not a definition")
   (1 4 1 7 "This is not a definition")
   (1 8 1 11 "This is not a definition")
   (1 12 1 15 "This is not a definition"))
  ("a name written twice, after a name between bars that holds a bar, is not shown at the first"
   "(defun main () (list nope '|a\\|b| nope))"
   (1 15 1 39 "There is no variable NOPE"))
  ("what a global begins with is shown where it is, and not at another form of its name"
   "(progn (defvar *a* nope))
(defun *a* () 1)
(defun main () *a*)"
   (1 19 1 23 "There is no variable NOPE"))
  ("a word that ends in an escaped backslash is shown without the blank after it"
   "foo\\\\ 
(defun main () 1)"
   (1 0 1 5 "This is not a definition"))
  ("a word that ends in an escaped blank is shown with it"
   "foo\\  
(defun main () 1)"
   (1 0 1 5 "This is not a definition"))
  ("what is refused of a form outside a function is shown where the form is"
   "(defun main () 1)
  '(a b)"
   (2 2 2 8 "B can't be in a quoted list"))
  ("a name that is not there, in a form outside a function, is shown where it is"
   "(defvar *a* 1)
(setf *a* nope)
(defun main () *a*)"
   (2 10 2 14 "There is no variable NOPE"))
  ("what borrows for too long, in a form outside a function, is shown at that form"
   "(defvar *xs* (list 1 2 3))
(defvar *ys* nil)
(setf *ys* (cdr *xs*))
(defun main () 1)"
   (3 11 3 21 "This is borrowed from *XS*"))
  ("a form outside a function that is refused, in a program with nothing else"
   "(foo)"
   (1 0 1 5 "There is no function FOO")
   (nil "There is no function MAIN"))
  ("what a global begins as is refused, in a program with nothing else"
   "(defvar *a* zz)"
   (1 12 1 14 "There is no variable ZZ")
   (nil "There is no function MAIN"))
  ("a form outside a function is checked though there is no MAIN yet"
   "(defvar *a* 1)
(setf *a* nope)"
   (2 10 2 14 "There is no variable NOPE")
   (nil "There is no function MAIN"))
  ("what is found of a form outside a function when code is made is shown at the form"
   "(defvar *n* 0)
(defvar *k* 1)
(setf *n* (ash 1 *k*))
(defun main () *n*)"
   (3 17 3 20 "ASH shifts by a number that is known"))
  ("a global moved outside a function, that MAIN reads, is shown at MAIN"
   "(defvar *xs* (list 1 2))
(defvar *ys* nil)
(setf *ys* (move *xs*))
(defun main () (car *xs*))"
   (4 0 4 26 "*XS* holds nothing where MAIN is called"))
  ("a list that begins with no name, outside a function, is shown where it is"
   "(1 2)
(defun main () 1)"
   (1 0 1 5 "This is not a definition, nor a form"))
  ("a global used before it is defined is shown where it is used"
   "(setf *a* 2)
(defvar *a* 1)
(defun main () *a*)"
   (1 0 1 12 "*A* has no value yet"))
  ("a name is not looked for in a comment"
   "(defun main () ; nope is not there
  #| nor is nope |#
  (list 1 nope))"
   (3 10 3 14 "There is no variable NOPE"))
  ("a keyword is not taken for the variable of its name"
   "(defun main () (let ((x 1)) (+ :x x)))"
   (1 31 1 33 "keyword"))
  ("a name between bars is not taken for the one without"
   "(defun main () (let ((foo 1)) (+ foo |foo|)))"
   (1 30 1 43 "There is no variable"))
  ("a name written with its package is shown, and one that is quoted too is not told from it"
   "(defun main () (let ((a 1)) (+ a xo-lisp-user::nope)))"
   (1 33 1 51 "There is no variable NOPE"))
  ("a name alone as what a global begins with is shown as its definition"
   "(defvar *a* nope)
(defun main () *a*)"
   (1 12 1 16 "There is no variable NOPE"))
  ("a string left open is shown where it begins"
   "(defun main () 1)
\"abc
(defun other () 2)"
   (2 0 2 1 "is left open"))
  ("a long comment left open is shown where it begins"
   "(defun main () 1)
  #| abc
more"
   (2 2 2 3 "is left open"))
  ("a message shows the program's names as the program writes them"
   "(defun main ()
  (let ((l (list 1 2)))
    (let ((m (move l)))
      (+ (first l) (first m)))))"
   (4 16 4 17 "(MOVE L)"))
  ("a program with no MAIN has that as a problem with no place"
   "(defun other () 1)"
   (nil "There is no function MAIN"))
  ("nothing at all has no MAIN"
   ""
   (nil "There is no function MAIN")))

(define-test "the text of each example compiles to what the file does"
  (let ((differ
          (loop for name in '("snake" "swarm" "text")
                for path = (asdf:system-relative-pathname
                            "chip8" (format nil "examples/~A.lisp" name))
                for text = (with-open-file (stream path)
                             (let ((text (make-string (file-length stream))))
                               (subseq text 0 (read-sequence text stream))))
                unless (multiple-value-bind (problems compiled)
                           (xo-lisp:check-text text)
                         (and (null problems)
                              (equalp (xo-lisp:compiled-bytes compiled)
                                      (xo-lisp:compiled-bytes
                                       (xo-lisp:compile-program
                                        (xo-lisp:read-program path))))))
                  collect name)))
    (values (null differ) (format nil "Not so of ~{~A~^, ~}." differ))))

(define-test "a stray NIL doesn't give its place to what is wrong with the name to call last"
  (multiple-value-bind (problems compiled)
      (xo-lisp:check-text "(defun main () 1) nil" :main 5)
    (values (and (null compiled)
                 (= 1 (length problems))
                 (null (xo-lisp:problem-start-line (first problems))))
            (format nil "It has ~S." problems))))

;;; --- Where the code was made from ---------------------------------------

(defparameter *stepped*
  "(defvar *x* 3)
(defmacro twice (form) `(progn ,form ,form))
(defun bump (n)
  (setf *x* (+ *x* n)))
(defun main ()
  (twice (bump 2))
  (dolist (each (list 1 2))
    (bump each))
  (when (> *x* 5)
    (bump 1)))
(main)
"
  "A program to step through: forms outside a function, a macro of its own
and one of the language's, and a function that is called.")

(defun step-words (text step)
  "What is written in TEXT where STEP, one of what CHECK-TEXT gives third,
says its code was made from: the first line of it, or NIL for code that
is of nothing in the text."
  (destructuring-bind (address line column end-line end-column) step
    (declare (ignore address))
    (and line
         (let ((written (nth (1- line) (uiop:split-string text :separator '(#\Newline)))))
           (subseq written column (if (= line end-line) end-column nil))))))

(defun words-at (text steps address)
  "What is written where the code at ADDRESS was made from."
  (step-words text (find address steps :key #'first :test #'>= :from-end t)))

(define-test "the code of a program is said to be of the forms it was made from"
  (multiple-value-bind (problems compiled steps) (xo-lisp:check-text *stepped*)
    (let ((words (mapcar (lambda (step) (step-words *stepped* step)) steps)))
      (values (and (null problems) compiled
                   ;; From where the program starts, in order, and no two
                   ;; one after the other the same.
                   (= chip8:+program-start+ (first (first steps)))
                   (apply #'< (mapcar #'first steps))
                   (loop for (a b) on words always (or (null b) (not (equal a b))))
                   ;; What is outside a function is of its own form.
                   (equal "(defvar *x* 3)" (first words))
                   (equal "(main)" (second words))
                   ;; What a macro made is of the form it made it of, and
                   ;; what was written in that form is of itself.
                   (member "(bump 2)" words :test #'equal)
                   (member "(dolist (each (list 1 2))" words :test #'equal)
                   (member "(bump each)" words :test #'equal)
                   (member "(+ *x* n)" words :test #'equal)
                   ;; The routines that come after the functions are of
                   ;; nothing that was written.
                   (null (first (last words))))
              (format nil "They are ~S." words)))))

(define-test "a program that is stepped through goes by the forms in the order they are done"
  (multiple-value-bind (problems compiled steps) (xo-lisp:check-text *stepped*)
    (declare (ignore problems))
    (let ((machine (chip8:make-machine :platform :xo-chip))
          (seen '()))
      (chip8:load-rom machine (xo-lisp:compiled-bytes compiled))
      (loop repeat 20000 until (chip8:machine-fault machine)
            do (let ((words (words-at *stepped* steps (chip8:machine-pc machine))))
                 (when (and words (not (equal words (first seen))))
                   (push words seen)))
               (chip8:step-machine machine))
      (setf seen (nreverse seen))
      (values (and (equal '("(defvar *x* 3)" "(main)" "(bump 2)" "(+ *x* n)")
                          (subseq seen 0 (min 4 (length seen))))
                   ;; BUMP is gone into five times.
                   (= 5 (count "(+ *x* n)" seen :test #'equal))
                   (= 2 (count "(bump each)" seen :test #'equal))
                   (member "(bump 1)" seen :test #'equal))
              (format nil "It went by ~S." seen)))))

(define-test "text with problems has no steps, and a function put in place is of the form that calls it"
  (multiple-value-bind (problems compiled steps)
      (xo-lisp:check-text "(defvar *xs* (list 1 2 3))
(defvar *n* (length *xs*))
(setf *n* (+ *n* 1))
")
    (multiple-value-bind (bad none no-steps) (xo-lisp:check-text "(frob)")
      (values (and (null problems) compiled
                   ;; LENGTH is a function of the language's, put in place
                   ;; where it is called: its code is of that call.
                   (member '(2 12 2 25) steps :key #'rest :test #'equal)
                   bad (null none) (null no-steps))
              (format nil "They are ~S and ~S." steps no-steps)))))

(defun steps-of (text)
  "What is written where each part of the code of the program in TEXT was
made from, in the order of the addresses: its first line, or NIL."
  (multiple-value-bind (problems compiled steps) (xo-lisp:check-text text)
    (declare (ignore compiled))
    (if problems
        (list :problems (mapcar #'xo-lisp:problem-message problems))
        (mapcar (lambda (step) (step-words text step)) steps))))

(define-test "what is written in ASM is of the form that it is, at the start of a program too"
  (let ((words (steps-of "(high-resolution)
(defvar *a* 1)
(defun main ()
  (setf *a* 2)
  (clear-screen)
  (asm (ld v0 6) (ld v1 7))
  (wait 2)
  (setf *a* 3))
(main)")))
    (values (equal words '("(high-resolution)" "(defvar *a* 1)" "(main)" nil
                           "(setf *a* 2)" "(clear-screen)"
                           "(asm (ld v0 6) (ld v1 7))" "(wait 2)" "(setf *a* 3)"
                           ;; WAIT itself, which is a function of the
                           ;; language's, and the routines.
                           nil))
            (format nil "They are ~S." words))))

(define-test "what the compiler puts round a form, to keep a value or free one, is of that form"
  (let ((words (steps-of "(defvar *l* nil)
(defun start ()
  (setq *l* nil)
  (dotimes (i 2)
    (push i *l*)))
(defun count-up (n acc) (if (= n 0) acc (count-up (- n 1) (+ acc 1))))
(start)
(count-up 3 0)")))
    (values (and (not (member "(defun start ()" words :test #'equal))
                 (equal '("(= n 0)" "(if (= n 0) acc (count-up (- n 1) (+ acc 1)))"
                          "(- n 1)" "(count-up (- n 1) (+ acc 1))" "(+ acc 1)"
                          "(count-up (- n 1) (+ acc 1))")
                        (subseq words (position "(= n 0)" words :test #'equal)
                                (1- (length words)))))
            (format nil "They are ~S." words))))

(define-test "what a macro quotes is of the call, and what calls a function kept as a value is of nothing"
  (let ((words (steps-of "(defvar *a* 1)
(defmacro nine () '(setf *a* 9))
(defun twice (n) (+ n n))
(defun other ()
  (let ((f #'twice))
    (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) f))
    (setf *a* (funcall f 2))))
(defun main ()
  (nine)
  (other))
(main)")))
    (values (and (member "(nine)" words :test #'equal)
                 (notany (lambda (each) (and each (search "'(setf" each))) words)
                 (not (member "(setf *a* 9)" words :test #'equal))
                 ;; The whole of OTHER is not shown for what its FUNCALL
                 ;; goes through.
                 (not (member "(defun other ()" words :test #'equal)))
            (format nil "They are ~S." words))))

(define-test "what is freed at the end of a LET is of the LET, and what a function ends with is not of a form before"
  (let ((words (steps-of "(defvar *a* 0)
(defun main ()
  (let ((l (list 1 2)))
    (setf *a* (first l))
    (setf *a* 7)
    (setf *a* 8))
  (setf *a* 9))
(main)")))
    (values (equal '("(setf *a* 8)" "(let ((l (list 1 2)))" "(setf *a* 9)"
                     "(defun main ()")
                   (subseq words (position "(setf *a* 8)" words :test #'equal)
                           (1- (length words))))
            (format nil "They are ~S." words))))

(define-test "what a macro quotes is of the call when its DEFMACRO is inside another form"
  (let ((words (steps-of "(defvar *a* 1)
(progn (defmacro nine () '(setf *a* 9)))
(defun main () (nine))
(main)")))
    (values (and (member "(nine)" words :test #'equal)
                 (not (member "(setf *a* 9)" words :test #'equal)))
            (format nil "They are ~S." words))))

(define-test "the labels that say where a form's code begins are not among the program's"
  (let* ((compiled (nth-value 1 (xo-lisp:check-text *stepped*)))
         (noted (lambda (thing)
                  (and (symbolp thing)
                       (eql 0 (search "%AT-" (symbol-name thing)))))))
    (values (and (xo-lisp:compiled-sources compiled)
                 (notany noted (xo-lisp:compiled-assembly compiled))
                 (notany noted (mapcar #'car (xo-lisp:compiled-labels compiled))))
            "One of them is.")))

(define-test "what is freed at the end of a LET of one form is of the LET too"
  (let ((words (steps-of "(defvar *a* 0)
(defun f (n)
  (let ((q (list n 8)))
    (setf *a* (first q)))
  (setf *a* 3))
(f 1)")))
    (values (equal '("(setf *a* (first q))" "(let ((q (list n 8)))" "(setf *a* 3)")
                   (let ((from (position "(setf *a* (first q))" words
                                         :test #'equal :from-end t)))
                     (and from (subseq words from (min (length words) (+ from 3))))))
            (format nil "They are ~S." words))))

(define-test "a function of the program's that is put in place is shown as its own body"
  (let ((words (steps-of "(defvar *a* 2)
(declaim (inline sq))
(defun sq (n) (* n n))
(defun main () (setf *a* (sq *a*)))
(main)")))
    (values (and (member "(* n n)" words :test #'equal)
                 (member "(setf *a* (sq *a*))" words :test #'equal))
            (format nil "They are ~S." words))))

(define-test "the body of a LAMBDA that is kept is shown where it is written"
  (let ((words (steps-of "(defvar *a* 0)
(defun counter ()
  (let ((n 0))
    (lambda (k) (setq n (+ n k)) n)))
(defun main ()
  (let ((c (counter)))
    (declare (type (function ((unsigned-byte 8)) (unsigned-byte 8)) c))
    (setf *a* (funcall c 2))))
(main)")))
    (values (and (member "(+ n k)" words :test #'equal)
                 (member "(setq n (+ n k))" words :test #'equal))
            (format nil "They are ~S." words))))

(define-test "the call of the function that is named to be called last is of that function"
  (multiple-value-bind (problems compiled steps)
      (xo-lisp:check-text "(defvar *a* 0)
(defun main () (setf *a* 1))" :main "MAIN")
    (declare (ignore compiled))
    (values (and (null problems)
                 (equal "(defun main () (setf *a* 1))"
                        (step-words "(defvar *a* 0)
(defun main () (setf *a* 1))" (second steps))))
            (format nil "They are ~S, with ~S." steps problems))))

(define-test "the first of a list, read as a number or NIL, is of its own form"
  (let* ((text "(defvar *m* nil)
(defun head (l) (first l))
(defun main ()
  (let ((l (list 1 2)))
    (setf *m* (head l))))
(main)")
         (steps (nth-value 2 (xo-lisp:check-text text)))
         (at (position "(first l)" steps
                       :key (lambda (step) (step-words text step)) :test #'equal))
         (read (and at (nth at steps)))
         (after (and at (nth (1+ at) steps))))
    ;; The whole of the read, and not the two instructions that find the
    ;; list alone: what is left for the function is its return.
    (values (and read after
                 (equal "(defun head (l) (first l))" (step-words text after))
                 (> (- (first after) (first read)) 4))
            (format nil "They are ~S." steps))))

(define-test "what is made for a call, held while it is done, and freed after it, is all of the call"
  (let ((words (steps-of "(defvar *a* 0)
(defstruct ship (x 0 :type (unsigned-byte 8)))
(defun peek (s) (ship-x s))
(defun main ()
  (peek (make-ship :x 2))
  (list 1 2)
  (setf *a* 1))
(main)")))
    (values (equal '("(make-ship :x 2)" "(peek (make-ship :x 2))" "(list 1 2)"
                     "(setf *a* 1)")
                   (let ((from (position "(make-ship :x 2)" words :test #'equal)))
                     (and from (subseq words from (min (length words) (+ from 4))))))
            (format nil "They are ~S." words))))

(define-test "a label written in ASM with the name of one that says where a form begins is the program's own"
  (multiple-value-bind (problems compiled)
      (xo-lisp:check-text "(defvar *a* 0)
(defun main ()
  (setf *a* 1)
  (asm (jp %at-0) (ld v0 1) %at-0 (ld v0 2))
  (setf *a* 2))
(main)")
    (values (and (null problems)
                 (notany (lambda (thing)
                           (and (symbolp thing)
                                (eql 0 (search "%AT-" (symbol-name thing)))))
                         (xo-lisp:compiled-assembly compiled)))
            (format nil "The problems are ~S."
                    (mapcar #'xo-lisp:problem-message problems)))))

(define-test "a form given to a macro that makes a function is shown where it is written"
  (let ((words (steps-of "(defvar *a* 0)
(defmacro def (name &body body) `(defun ,name () ,@body))
(def main (setf *a* 4))
(main)")))
    (values (and (member "(setf *a* 4)" words :test #'equal) t)
            (format nil "They are ~S." words))))

(define-test "what is held for a call that one of its arguments may leave is of the call too"
  (let ((words (steps-of "(defvar *a* 0)
(defun two (xs n) (+ (car xs) n))
(defun g (k)
  (two (list 1 2) (if (= k 1) (return-from g 0) 2))
  (setf *a* 7))
(g 1)
(g 2)")))
    (values (let ((from (position "(list 1 2)" words :test #'equal))
                  (to (position "(setf *a* 7)" words :test #'equal)))
              (and from to
                   (not (member "(defun g (k)" (subseq words from to)
                                :test #'equal))))
            (format nil "They are ~S." words))))

;;; A number refused for taking two bytes is shown where it is refused,
;;; and again where it first held more than a byte does, which is often
;;; where the mistake is: but not again if that is a form the refusal is
;;; inside, as a LET that binds the number and holds what is refused.
(define-text-tests
  ("a number or NIL of 16 bits is shown where it is refused, and where the number came to be of 16 bits"
   "(defvar *y* 14)

(setf *y* 1000)

(defun move ()
  (cond ((key-down-p 5) (when (> *y* 0) (decf *y*)))
        ((key-down-p 8) (incf *y*))))

(defun main () (move) 1)"
   (6 40 6 50 "(SETF *Y* 1000) is where it first holds more than a byte does")
   (3 0 3 15 "That is refused in MOVE")
   (9 15 9 21 "(SETF *Y* 1000) is where it first holds more than a byte does"))
  ("a number of 16 bits given to a function of the library that takes one of 8 is shown at the call, by what it was given"
   "(defsprite dot \"#.......\")
(defvar *y* 14)
(setf *y* 1000)
(defun main () (draw dot 3 *y*))"
   (4 15 4 31 "*Y* is not a number of 8 bits, and DRAW takes one there: (SETF *Y* 1000)")
   (3 0 3 15 "That is refused in MAIN"))
  ("and at the call the program wrote, where the function calls another that takes it"
   "(defvar *y* 14)
(defun far (n) (setq *y* (+ n 500)))
(defun main () (draw-pixel *y* 3))"
   (3 15 3 33 "DRAW, which DRAW-PIXEL calls, is given what is not a number of 8 bits, and takes one there: (+ N 500)")
   (2 25 2 34 "That is refused in MAIN"))
  ("and where the function is given another of the library to call with it"
   "(defun main () (let ((xs (list 1 2 300))) (mapc #'buzz xs) 1))"
   (1 42 1 58 "BUZZ, which MAPC calls, is given what is not a number of 8 bits, and takes one there: (LIST 1 2 300)")
   (1 25 1 39 "That is refused in MAIN"))
  ("a variable of 16 bits that an ASM of the program has stand for a register"
   "(defun main ()
  (let ((r 0) (w 300))
    (setq w (+ w 1))
    (asm (ld r w))
    r))"
   (4 4 4 18 "W is not a number of 8 bits, so it can't stand for a register: (LET ((R 0) (W 300)) (SETQ W (+ W 1)) (ASM (LD R W)) ...) is where"))
  ("where a number came to be of 16 bits is shown as the macro that was written"
   "(defvar *score* 0)
(defun bump () (incf *score* 300))
(defun pick (x) (when (= x 1) *score*))
(defun main () (bump) (if (pick 1) 1 0))"
   (3 30 3 37 "(INCF *SCORE* 300) is where it first holds more than a byte does")
   (2 15 2 33 "That is refused in PICK")
   (4 26 4 34 "(INCF *SCORE* 300)"))
  ("a number written out that takes two bytes is where it came to"
   "(defun pick (x) (when (= x 1) 300))
(defun main () (if (pick 1) 1 0))"
   (1 0 1 35 "(WHEN (= X 1) 300) is where it first holds more than a byte does")
   (1 16 1 34 "That is refused in PICK")
   (2 19 2 27 "(WHEN (= X 1) 300)"))
  ("a number that takes two bytes as a global variable begins is shown at its definition"
   "(defvar *y* 1000)
(defun move ()
  (cond ((key-down-p 5) (when (> *y* 0) (decf *y*)))
        ((key-down-p 8) (incf *y*))))
(defun main () (move) 1)"
   (3 40 3 50 "the definition of *Y* is where it first holds more than a byte does")
   (1 0 1 17 "That is refused in MOVE")
   (5 15 5 21 "the definition of *Y*"))
  ("and so it is where a function of the library is given the variable"
   "(defsprite dot \"#.......\")
(defvar *y* 1000)
(defun main () (draw dot 3 *y*))"
   (3 15 3 31 "*Y* is not a number of 8 bits, and DRAW takes one there: the definition of *Y*")
   (2 0 2 17 "That is refused in MAIN"))
  ("a number that takes two bytes as all a function gives is shown at the function"
   "(defun big () 1000)
(defun main () (buzz (big)))"
   (2 15 2 27 "(BIG) is not a number of 8 bits, and BUZZ takes one there: the definition of BIG")
   (1 0 1 19 "That is refused in MAIN"))
  ("a number first met in a function of the library, which a LAMBDA given to it gives, is said to have come from nowhere"
   "(defun pick (xs) (if (first xs) (reduce (lambda (a b) 1000) xs 0) nil))
(defun main () (let ((xs (list 1 2 3))) (if (pick xs) 1 0)))"
   (1 32 1 65 "by what it is or by how it is used elsewhere in the program")
   (2 44 2 53 "by what it is or by how it is used elsewhere in the program"))
  ("what is no number at all, given where a function of the library takes one of 8 bits"
   "(defsprite dot \"#.......\")
(defun main () (let ((xs (list 1 2))) (draw dot xs 3)))"
   (2 38 2 53 "XS is not a number of 8 bits, and DRAW takes one there."))
  ("what a macro writes the same each time is shown where each call of it is"
   "(defmacro bad (x) `(progn ,x (car 5)))
(defun one () (bad 1))
(defun two () (bad 2))
(defun main () (one) (two))"
   (2 14 2 21 "This is an integer that holds 5")
   (3 14 3 21 "This is an integer that holds 5"))
  ("and where the second call of it is, if only that one is wrong"
   "(defsprite dot \"#.......\")
(defmacro show (at) `(progn (draw dot x 3) ,at))
(defun one () (let ((x 1)) (show 1)))
(defun two ()
  (let ((x (list 1)))
    (show 2)))
(defun main () (one) (two))"
   (6 4 6 12 "X is not a number of 8 bits, and DRAW takes one there."))
  ("a number that takes two bytes in a list that is quoted is shown at the list"
   "(defvar *v* '(1 2 1000))
(defun pick (x) (when (= x 1) (first *v*)))
(defun main () (if (pick 1) 1 0))"
   (2 30 2 41 "(QUOTE (1 2 1000)) is where it first holds more than a byte does")
   (1 13 1 23 "That is refused in PICK")
   (3 19 3 27 "(QUOTE (1 2 1000))"))
  ("a function that sets a place, given a number of 16 bits, is named as it is called"
   "(defvar *n* 0)
(defun main () (setq *n* 1000) (setf (pitch) *n*))"
   (2 31 2 49 "*N* is not a number of 8 bits, and SETF of PITCH takes one there: (SETQ *N* 1000)")
   (2 15 2 30 "That is refused in MAIN"))
  ("a list that a macro wrote wrong is shown where the macro is called, and said as the macro wrote it"
   "(defmacro byte! (x) `(the (unsigned-bite 8) ,x))
(defun main () (byte! 3))"
   (2 15 2 24 "(UNSIGNED-BITE 8) is not a type."))
  ("what is refused in a list that a macro wrote is shown where the macro is called"
   "(defun main ()
  (let ((xs (list 1 2)))
    (push #\\a xs)
    (first xs)))"
   (3 4 3 17 "This is character")))
