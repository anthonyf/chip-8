;;;; Characters, strings, fonts and the drawing of text.
(in-package #:xo-lisp/tests)

(tests-of "strings")

(define-run-tests
  ("a character is the same as itself"
   (if (char= #\A #\A) 1 0)
   1)
  ("and not as another"
   (if (char= #\A #\B) 1 0)
   0)
  ("two characters that differ"
   (if (char/= #\A #\B) 1 0)
   1)
  ("a character in a variable"
   (let ((c #\Q)) (if (char= c #\Q) 1 0))
   1)
  ("a character given to a function, and given back"
   ((defun same (c) c)
    (defun main () (if (char= (same #\x) #\x) 1 0)))
   1)
  ("a character in a field of a structure"
   ((defstruct tile (letter #\Space :type character))
    (defun main ()
      (let ((tile (make-tile :letter #\Z)))
        (if (char= (tile-letter tile) #\Z) 1 0))))
   1)
  ("characters in a list"
   (let ((letters (list #\a #\b #\c)))
     (if (char= (car (cdr letters)) #\b) 1 0))
   1)
  ("a digit made of a number is the digit written"
   (let ((n 7)) (if (char= (digit-char n) #\7) 1 0))
   1)
  ("a digit made of a number of 16 bits"
   (let ((n 1234)) (if (char= (digit-char (mod n 10)) #\4) 1 0))
   1)
  ("a digit made of a number written out"
   (if (char= (digit-char 3) #\3) 1 0)
   1)
  ("how long a string written out is"
   (length "ABBA")
   4)
  ("how long a string with nothing in it is"
   (length "")
   0)
  ("how long a string in a variable is"
   (let ((s "HELLO")) (length s))
   5)
  ("how long a string in a global variable is"
   ((defvar *title* "GAME OVER")
    (defun main () (length *title*)))
   9)
  ("how long a string given to a function that declares it is"
   ((defun long (s) (declare (type string s)) (length s))
    (defun main () (+ (long "AB") (long "ABCDE"))))
   7)
  ("how long a string a function gives is"
   ((defun title () "ABC")
    (defun main () (length (title))))
   3)
  ("LENGTH is still of a list"
   (length (list 1 2 3))
   3)
  ("a character of a string"
   (if (char= (char "ABC" 1) #\B) 1 0)
   1)
  ("the last character of a string in a variable, by a number worked out"
   ((defvar *s* "WXYZ")
    (defun main ()
      (let ((i (- (length *s*) 1)))
        (if (char= (char *s* i) #\Z) 1 0))))
   1)
  ("a character of a string, by a number of 16 bits"
   ((defvar *s* "WXYZ")
    (defun main ()
      (let ((i 2))
        (declare (type (unsigned-byte 16) i))
        (if (char= (schar *s* i) #\Y) 1 0))))
   1)
  ("a digit in a string is the number of its digit"
   (let ((n 4)) (if (char= (char "A4" 1) (digit-char n)) 1 0))
   1)
  ("the characters of a string, counted"
   ((defvar *s* "BANANA")
    (defun main ()
      (let ((count 0))
        (dotimes (i (length *s*))
          (when (char= (char *s* i) #\A) (incf count)))
        count)))
   3)
  ("one of two strings, by a test"
   ((defvar *n* 2)
    (defun main () (length (if (= *n* 1) "ONE" "THREE"))))
   5)
  ("a string in a field of a structure"
   ((defstruct label (text "" :type string))
    (defun main ()
      (let ((label (make-label :text "SCORE"))) (length (label-text label)))))
   5)
  ("strings in a list"
   (let ((names (list "A" "BCD")))
     (declare (type (list string) names))
     (let ((total 0))
       (dolist (name names) (incf total (length name)))
       total))
   4)
  ("a string that a closure captures"
   ((defun measure (f)
      (declare (type (function () (unsigned-byte 8)) f))
      (funcall f))
    (defun main ()
      (let ((s "CAPTURED"))
        (let ((f (lambda () (length s))))
          (measure f)))))
   8)
  ("the character nought is true, as every character is"
   ((defvar *c* #\0)
    (defun main () (if *c* 1 2)))
   1)
  ("and NOT of it is false"
   ((defvar *c* #\0)
    (defun main () (if (not *c*) 1 2)))
   2)
  ("OR of a character is that character, whatever its number"
   ((defvar *c* #\0)
    (defun main () (let ((x (or *c* #\1))) (if (char= x #\0) 1 2))))
   1)
  ("the first of a list of characters, tested, is true whatever its number"
   (let ((xs (list #\0))) (if (car xs) 1 0))
   1)
  ("the first of an empty list of characters, tested, is false"
   (let ((xs (list #\a))) (pop xs) (if (car xs) 1 0))
   0)
  ("characters popped until there are none"
   (let ((xs (list #\a #\0)) (n 0))
     (loop (unless (pop xs) (return n)) (incf n)))
   2)
  ("the characters of a list, each in turn"
   (let ((xs (list #\a #\b #\a)) (n 0))
     (dolist (c xs) (when (char= c #\a) (incf n)))
     n)
   2)
  ("a character past the end of a list, tested"
   (let ((xs (list #\a #\b))) (if (third xs) 1 0))
   0)
  ("how long the first of an empty list of strings is"
   (let ((xs (list "a"))) (pop xs) (length (car xs)))
   0)
  ("the first of an empty list of strings, tested, is false"
   (let ((xs (list "a"))) (pop xs) (if (car xs) 1 0))
   0)
  ("the first of a list of strings, tested, is true"
   (let ((xs (list "a"))) (if (car xs) 1 0))
   1)
  ("how long a string past the end of a list is"
   (let ((xs (list "ab" "cde"))) (+ (length (second xs)) (length (third xs))))
   3)
  ("a variable that holds a string is given NIL"
   (let ((s "abc")) (setq s nil) (length s))
   0)
  ("a variable that holds NIL is given a string"
   ((defvar *n* 1)
    (defun main () (let ((s nil)) (when (= *n* 1) (setq s "ab")) (length s))))
   2)
  ("a string or NIL, tested"
   ((defvar *n* 2)
    (defun main () (let ((s nil)) (when (= *n* 1) (setq s "ab")) (if s 1 0))))
   0)
  ("a string before the forms of a function is not one of them"
   ((defun main () "What MAIN does." 3))
   3)
  ("a string for nothing"
   (progn "nothing" 5)
   5))

(define-stop-tests
  ("a character past the end of a string"
   ((defvar *s* "ABC")
    (defun main () (if (char= (char *s* 3) #\A) 1 0)))
   3)
  ("a character of a string with nothing in it"
   ((defvar *s* "")
    (defun main () (let ((i 0)) (if (char= (char *s* i) #\A) 1 0))))
   0)
  ("a character far past the end, by a number of 16 bits"
   ((defvar *s* "ABC")
    (defun main ()
      (let ((i 258))
        (declare (type (unsigned-byte 16) i))
        (if (char= (char *s* i) #\A) 1 0))))
   258)
  ("a character of NIL, where a string was wanted"
   ((defun main ()
      (let ((xs (list "a"))) (pop xs) (if (char= (char (car xs) 0) #\a) 1 0))))
   0)
  ("a character of NIL, by a number of 16 bits"
   ((defun main ()
      (let ((xs (list "a")) (i 300))
        (declare (type (unsigned-byte 16) i))
        (pop xs)
        (if (char= (char (car xs) i) #\a) 1 0))))
   300)
  ("a character at a number less than nought that is written out"
   ((defun main () (if (char= (char "abc" -1) #\a) 1 0)))
   65535)
  ("and in a variable that is given it"
   ((defun main () (let ((i -2)) (if (char= (char "abc" i) #\a) 1 0))))
   65534))

(define-test "a number less than nought, written out, is inside no string however long"
  (let ((text (make-string 200 :initial-element #\a)))
    (handler-case
        (progn (run-program
                `((defun main () (if (char= (char ,text -100) #\a) 1 0))))
               (values nil "It did not stop."))
      (index-outside-array (condition)
        (eql 65436 (stopped-index condition))))))

(define-test "a digit made of a number less than nought, written out, stops the program"
  (handler-case
      (progn (run-program
              '((defun main () (if (char= (digit-char -1) #\1) 1 0))))
             (values nil "It did not stop."))
    (nil-as-number () t)))

(define-test "the first of an empty list of characters, used as one, stops the program"
  (handler-case
      (progn (run-program (as-program
                           '(let ((xs (list #\a)))
                             (pop xs)
                             (if (char= (car xs) #\a) 1 0))))
             (values nil "It did not stop."))
    (nothing-there () t)))

(define-test "a digit made of a number past nine stops the program"
  (handler-case
      (progn (run-program
              '((defun main ()
                  (let ((n 12)) (if (char= (digit-char n) #\A) 1 0)))))
             (values nil "It did not stop."))
    (nil-as-number () t)))

(define-test "and so does one made of a number of 16 bits whose low byte is a digit"
  (handler-case
      (progn (run-program
              '((defun main ()
                  (let ((n 258)) (if (char= (digit-char n) #\2) 1 0)))))
             (values nil "It did not stop."))
    (nil-as-number () t)))

;;; --- Fonts --------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *letters*
    '((defsprite letter-a
        ".#......"
        "#.#....."
        "###....."
        "#.#.....")
      (defsprite letter-b
        "##......"
        "###....."
        "#.#....."
        "##......")
      (deffont small (:advance 4)
        (#\A letter-a)
        (#\B letter-b)
        (#\Space nil)))
    "Two letters and a font of them, for the tests of text.")

  (defmacro with-letters (&body forms)
    "A program of the letters and FORMS, as a test's table has it."
    `'(,@*letters* ,@forms)))

(define-screen-tests
  ("a string drawn in a font"
   #.(with-letters (defun main () (draw-string small "AB BA" 0 0)))
   ".#..##......##...#.."
   "#.#.###.....###.#.#."
   "###.#.#.....#.#.###."
   "#.#.##......##..#.#.")
  ("a string drawn at a place"
   #.(with-letters (defun main () (draw-string small "BA" 3 1)))
   "...................."
   "...##...#..........."
   "...###.#.#.........."
   "...#.#.###.........."
   "...##..#.#..........")
  ("a string in a global variable, drawn by a function that is given it"
   #.(with-letters
       (defvar *word* "AB")
       (defun show (s y) (draw-string small s 0 y))
       (defun main () (show *word* 0) (show "B" 5)))
   ".#..##.."
   "#.#.###."
   "###.#.#."
   "#.#.##.."
   "........"
   "##......"
   "###....."
   "#.#....."
   "##......")
  ("a font given to a function that declares it"
   #.(with-letters
       (defun show (f s)
         (declare (type (font 4) f))
         (draw-string f s 0 0))
       (defun main () (show small "BB")))
   "##..##.."
   "###.###."
   "#.#.#.#."
   "##..##..")
  ("a font whose kind is found from what the function is called with"
   #.(with-letters
       (defun show (f s) (draw-string f s 0 0))
       (defun main () (show small "A")))
   ".#.."
   "#.#."
   "###."
   "#.#.")
  ("NIL where a string is drawn draws nothing"
   #.(with-letters
       (defun main ()
         (let ((words (list "A")))
           (pop words)
           (draw-string small (car words) 0 0))))
   "....")
  ("a string with nothing in it draws nothing"
   #.(with-letters (defun main () (draw-string small "" 0 0)))
   "....")
  ("a character the font lacks, in a string not known where it is drawn, is left out"
   #.(with-letters
       (defvar *n* 1)
       (defun main ()
         (let ((s (if (= *n* 1) "AZB" "A")))
           (draw-string small s 0 0))))
   ".#......##.."
   "#.#.....###."
   "###.....#.#."
   "#.#.....##..")
  ("a character numbered past the last the font has is left out too"
   #.(with-letters
       (defvar *n* 1)
       (defun main ()
         (let ((s (if (= *n* 1) "AqA" "A")))
           (draw-string small s 0 0))))
   ".#.......#.."
   "#.#.....#.#."
   "###.....###."
   "#.#.....#.#.")
  ("a font with no :ADVANCE goes the width of a sprite across"
   ((defsprite dot "#......." "........")
    (deffont dots () (#\. dot))
    (defun main () (draw-string dots "..." 0 0)))
   "#.......#.......#.......")
  ("two fonts of one kind, and a variable that is one or the other"
   ((defsprite dot "#......." "........")
    (defsprite bar "###....." "........")
    (deffont dots (:advance 2) (#\x dot))
    (deffont bars (:advance 4) (#\x bar))
    (defvar *n* 2)
    (defun main ()
      (let ((font (if (= *n* 1) dots bars)))
        (draw-string font "xx" 0 0))))
   "###.###.")
  ("fonts of two kinds, each drawn by its own routine"
   ((defsprite dot "#.......")
    (defsprite bar "#......." "#.......")
    (deffont dots (:advance 2) (#\x dot))
    (deffont bars (:advance 2) (#\x bar))
    (defun main ()
      (draw-string dots "xx" 0 0)
      (draw-string bars "xx" 6 0)))
   "#.#...#.#."
   "......#.#.")
  ("the digits of a font, drawn from numbers"
   ((defsprite one ".#......" ".#......")
    (defsprite two "##......" "##......")
    (deffont digits (:advance 3) (#\1 one) (#\2 two))
    (defun main () (draw-string digits "212" 0 0)))
   "##..#.##"
   "##..#.##")
  ("a character drawn in a font"
   ((defsprite one ".#......" ".#......")
    (defsprite two "##......" "##......")
    (deffont digits (:advance 3) (#\1 one) (#\2 two) (#\Space nil))
    (defun main ()
      (draw-character digits #\2 0 0)
      (draw-character digits (digit-char 1) 4 0)))
   "##...#.."
   "##...#..")
  ("a digit worked out as the program runs, drawn at a place"
   ((defsprite one ".#......" ".#......")
    (defsprite two "##......" "##......")
    (deffont digits (:advance 3) (#\1 one) (#\2 two) (#\Space nil))
    (defvar *n* 2)
    (defun main () (draw-character digits (digit-char *n*) 5 1)))
   "........"
   ".....##."
   ".....##.")
  ("a character that is only room draws nothing"
   ((defsprite one ".#......" ".#......")
    (deffont digits (:advance 3) (#\1 one) (#\Space nil))
    (defun main () (draw-character digits #\Space 0 0)))
   "....")
  ("a character the font lacks, not known where it is drawn, draws nothing"
   ((defsprite one ".#......" ".#......")
    (deffont digits (:advance 3) (#\1 one))
    (defvar *n* 7)
    (defun main ()
      (draw-character digits (digit-char *n*) 0 0)
      (draw-character digits (char "x" 0) 0 0)))
   "....")
  ("a number drawn digit by digit"
   ((defsprite nought "###....." "###.....")
    (defsprite one ".#......" ".#......")
    (defsprite two "##......" "##......")
    (deffont digits (:advance 4) (#\0 nought) (#\1 one) (#\2 two))
    (defvar *score* 210)
    (defun main ()
      (let ((left *score*) (x 8))
        (dotimes (i 3)
          (draw-character digits (digit-char (mod left 10)) x 0)
          (setq left (floor left 10))
          (when (> x 0) (decf x 4))))))
   "##...#..###."
   "##...#..###.")
  ("what is left in the registers of the function that draws is as it was"
   #.(with-letters
       (defun main ()
         (let ((a 1) (b 2) (c 3) (d 4) (e 5) (f 6) (g 7) (h 8))
           (draw-string small "A" 0 0)
           (when (= 36 (+ a b c d e f g h))
             (draw-string small "B" 4 0)))))
   ".#..##.."
   "#.#.###."
   "###.#.#."
   "#.#.##.."))

(define-run-tests
  ("drawing a string over itself says that something lit was drawn over"
   #.(with-letters
       (defun main ()
         (draw-string small "AB" 0 0)
         (if (draw-string small "AB" 0 0) 1 0)))
   1)
  ("and drawing where nothing is lit does not"
   #.(with-letters
       (defun main () (if (draw-string small "AB" 0 0) 1 0)))
   0)
  ("drawing a character over a string says that something lit was drawn over"
   #.(with-letters
       (defun main ()
         (draw-string small "AB" 0 0)
         (if (draw-character small #\B 4 0) 1 0)))
   1)
  ("and a character drawn where nothing is lit does not"
   #.(with-letters
       (defun main () (if (draw-character small #\B 4 0) 1 0)))
   0)
  ("the arguments of DRAW-STRING are worked out once each, in the order written"
   #.(with-letters
       (defvar *order* 0)
       (defun note (n) (setq *order* (+ (* *order* 4) n)) 0)
       (defun pick () (note 1) small)
       (defun word () (note 2) "A")
       (defun main ()
         (draw-string (pick) (word) (note 3) (note 4))
         *order*))
   112))

(define-refusal-tests
  ("a string drawn in a font that lacks one of its characters"
   #.(with-letters (defun main () (draw-string small "ABC" 0 0)))
   xo-lisp:missing-character nil "#\\C")
  ("a string in a variable of the function, drawn in a font that lacks one"
   #.(with-letters (defun main () (let ((s "CAB")) (draw-string small s 0 0))))
   xo-lisp:missing-character nil "#\\C")
  ("a character drawn in a font that lacks it"
   #.(with-letters (defun main () (draw-character small #\C 0 0)))
   xo-lisp:missing-character nil "#\\C")
  ("a digit drawn in a font that lacks it"
   #.(with-letters (defun main () (draw-character small (digit-char 3) 0 0)))
   xo-lisp:missing-character nil "#\\3")
  ("a string where a character is drawn"
   #.(with-letters (defun main () (draw-character small "A" 0 0)))
   xo-lisp:type-mismatch)
  ("a number where a string is drawn"
   #.(with-letters (defun main () (draw-string small 5 0 0)))
   xo-lisp:type-mismatch)
  ("a sprite where a font is wanted"
   #.(with-letters (defun main () (draw-string letter-a "A" 0 0)))
   xo-lisp:type-mismatch nil "a font is wanted")
  ("a place too far across for a byte"
   #.(with-letters (defun main () (draw-string small "A" 300 0)))
   xo-lisp:type-mismatch)
  ("a font of sprites of two kinds"
   ((defsprite dot "#.......")
    (defsprite bar "#......." "#.......")
    (deffont mixed () (#\a dot) (#\b bar))
    (defun main () 1))
   xo-lisp:type-mismatch nil "all of one kind")
  ("a font with a character twice"
   ((defsprite dot "#.......")
    (deffont twice () (#\a dot) (#\a dot))
    (defun main () 1))
   xo-lisp:malformed-form nil "twice")
  ("a font with no character"
   ((deffont none ())
    (defun main () 1))
   xo-lisp:malformed-form)
  ("a font of nothing but room"
   ((deffont gaps () (#\Space nil))
    (defun main () 1))
   xo-lisp:malformed-form nil "a sprite at least")
  ("a font of a sprite that is not defined"
   ((deffont lost () (#\a nowhere))
    (defun main () 1))
   xo-lisp:unknown-name nowhere)
  ("a font of a sprite that is defined after it"
   ((deffont early () (#\a dot))
    (defsprite dot "#.......")
    (defun main () 1))
   xo-lisp:unknown-name dot)
  ("a font of what is no sprite"
   ((defconstant +five+ 5)
    (deffont wrong () (#\a +five+))
    (defun main () 1))
   xo-lisp:type-mismatch +five+ "the name of a sprite")
  ("a font that says twice how far across it goes"
   ((defsprite dot "#.......")
    (deffont wrong (:advance 3 :advance 4) (#\a dot))
    (defun main () 1))
   xo-lisp:malformed-form nil "twice")
  ("a font of sprites of seventeen rows, as a type"
   ((defun show (f) (declare (type (font 17) f)) (draw-string f "A" 0 0))
    (defun main () 1))
   xo-lisp:malformed-form)
  ("a string drawn in NIL, of which no kind of font is known"
   #.(with-letters (defun main () (draw-string nil "AB" 0 0)))
   xo-lisp:not-constant nil "What kind of font")
  ("a string drawn in a number"
   #.(with-letters (defun main () (draw-string 5 "AB" 0 0)))
   xo-lisp:type-mismatch nil "a font is wanted")
  ("a character drawn in a string"
   #.(with-letters (defun main () (draw-character "AB" #\A 0 0)))
   xo-lisp:type-mismatch nil "a font is wanted")
  ("a string that lacks a character of the font, known through a function put in place"
   #.(with-letters
       (declaim (inline show))
       (defun show (s) (declare (type string s)) (draw-string small s 0 0))
       (defun main () (show "ABC")))
   xo-lisp:missing-character nil "#\\C")
  ("a character where an ASM takes a number"
   (let ((c #\a) (r 0)) (asm (ld r c)) r)
   xo-lisp:type-mismatch c "a character is no number")
  ("a character that an ASM would write"
   (let ((c #\a)) (asm (ld c 3)) (if (char= c #\3) 1 0))
   xo-lisp:type-mismatch c)
  ("a string where an ASM takes a number"
   (let ((s "a") (r 0)) (asm (ld r s)) r)
   xo-lisp:type-mismatch s "is a string here")
  ("a font where an ASM takes a number"
   #.(with-letters (defun main () (let ((f small) (r 0)) (asm (ld r f)) r)))
   xo-lisp:type-mismatch f "is a font here")
  ("a character where a digit of the machine's is drawn"
   (if (draw-digit #\a 0 0) 1 0)
   xo-lisp:type-mismatch)
  ("a character for where a pixel is drawn"
   (if (draw-pixel #\3 #\1) 1 0)
   xo-lisp:type-mismatch)
  ("a string counted along with a number found only later to have a sign"
   ((defun at (s i) (declare (type string s)) (if (char= (char s i) #\q) 1 0))
    (defun main ()
      (let ((i -1)) (declare (type (signed-byte 8) i)) (at "abc" i))))
   xo-lisp:type-mismatch nil "has a sign")
  ("an array counted along with a number found only later to have a sign"
   ((defvar *a* (make-array 4 :initial-element 7))
    (defun at (i) (aref *a* i))
    (defun main ()
      (let ((i -1)) (declare (type (signed-byte 8) i)) (at i))))
   xo-lisp:type-mismatch nil "has a sign")
  ("the characters of a string gone through as a list is"
   (let ((n 0)) (dolist (c "abc") (incf n)) n)
   xo-lisp:type-mismatch nil "no list of its characters")
  ("how long a string is, given by a function that is defined later"
   ((defun main () (length (name)))
    (defun name () "abc"))
   xo-lisp:type-mismatch nil "(the string ...)")
  ("a character written out where an ASM takes a number"
   (let ((r 0)) (asm (ld r #\b)) r)
   xo-lisp:type-mismatch nil "a character is no number")
  ("a string written out where an ASM points"
   (let ((r 0)) (asm (ld i "Aq") (ld v1 [i]) (ld r v1)) r)
   xo-lisp:type-mismatch nil "is a string here")
  ("a font where an ASM points"
   #.(with-letters
       (defun main () (let ((r 0)) (asm (ld i small) (ld v1 [i]) (ld r v1)) r)))
   xo-lisp:type-mismatch small "is a font here")
  ("a string drawn in what is found only later to be a number"
   #.(with-letters
       (defun show (font) (draw-string font "A" 0 0))
       (defun main () (show 5)))
   xo-lisp:type-mismatch nil "a font is wanted")
  ("a character drawn in what is found only later to be a string"
   #.(with-letters
       (defun show (font) (draw-character font #\A 0 0))
       (defun main () (show "A")))
   xo-lisp:type-mismatch nil "a font is wanted")
  ("an array written to at a number found only later to have a sign"
   ((defvar *a* (make-array 4 :initial-element 7))
    (defun put (i) (setf (aref *a* i) 1))
    (defun main ()
      (let ((i -1)) (declare (type (signed-byte 8) i)) (put i))))
   xo-lisp:type-mismatch nil "has a sign")
  ("a digit made of a number found only later to have a sign"
   ((defun digit (n) (if (char= (digit-char n) #\3) 1 0))
    (defun main ()
      (let ((n -1)) (declare (type (signed-byte 8) n)) (digit n))))
   xo-lisp:type-mismatch nil "has a sign")
  ("a font with nothing said of the whole of it, and no () for that"
   ((defsprite dot "#.......")
    (deffont wrong (#\A dot) (#\B dot))
    (defun main () 1))
   xo-lisp:malformed-form nil "what is so of the whole font")
  ("a character or NIL as what a function gives"
   ((defun pick (x) (when (= x 1) #\a))
    (defun main () (if (pick 1) 1 0)))
   xo-lisp:type-mismatch nil "A character or NIL is not held yet")
  ("whether two strings are one string"
   (if (eq "ab" "ab") 1 0)
   xo-lisp:not-built nil "STRING= asks whether two strings have the same")
  ("whether two strings are one, found to be strings only later, as a test"
   ((defun same (a b) (if (eq a b) 1 0))
    (defun main () (same "ab" "ab")))
   xo-lisp:not-built nil "kept once")
  ("a character of a string, worked out where an ASM takes a number"
   (let ((r 0)) (asm (ld r (char "ab" 1))) r)
   xo-lisp:type-mismatch nil "a character is no number")
  ("one of two characters, worked out where an ASM takes a number"
   (let ((r 0) (n 1)) (asm (ld r (if (= n 1) #\a #\b))) r)
   xo-lisp:type-mismatch nil "1) #\\a #\\b) is a character here")
  ("a font where a sprite is drawn"
   #.(with-letters (defun main () (if (draw small 0 0) 1 0)))
   xo-lisp:type-mismatch nil "is a font here")
  ("a string where a sprite is drawn"
   (if (draw "ab" 0 0) 1 0)
   xo-lisp:type-mismatch nil "is a string here")
  ("a font that goes across by a number not known when it is compiled"
   ((defsprite dot "#.......")
    (defvar *wide* 4)
    (deffont wrong (:advance *wide*) (#\a dot))
    (defun main () 1))
   xo-lisp:not-constant)
  ("a font with a number where what is so of it is named"
   ((defsprite dot "#.......")
    (deffont wrong (5 3) (#\a dot))
    (defun main () 1))
   xo-lisp:malformed-form nil "something else")
  ("a constant that is a string"
   ((defconstant +name+ "abc")
    (defun main () (length +name+)))
   xo-lisp:not-constant nil "held by a DEFVAR")
  ("the function that draws a string, kept as a value"
   #.(with-letters
       (defun main () (let ((f #'draw-string)) (if (funcall f small "A" 0 0) 1 0))))
   xo-lisp:not-built nil "built into the compiler")
  ("a string drawn with no place said"
   #.(with-letters (defun main () (draw-string small "A")))
   xo-lisp:malformed-form nil "the parts it takes")
  ("a character drawn with one thing too many"
   #.(with-letters (defun main () (draw-character small #\A 0 0 0)))
   xo-lisp:malformed-form nil "the parts it takes")
  ("whether a string is a cell of a list"
   (let ((s "ab")) (if (consp s) 1 0))
   xo-lisp:type-mismatch)
  ("whether a number is a cell of a list"
   (let ((n 3)) (if (consp n) 1 0))
   xo-lisp:type-mismatch)
  ("whether a string is the end of a list"
   (let ((s "ab")) (if (endp s) 1 0))
   xo-lisp:type-mismatch)
  ("a key of a CASE that is a character"
   (let ((c #\a)) (case c (#\a 1) (t 2)))
   xo-lisp:not-built nil "tests with CHAR=")
  ("a constant that is a character"
   ((defconstant +letter+ #\a)
    (defun main () (if (char= +letter+ #\a) 1 0)))
   xo-lisp:not-constant nil "held by a DEFVAR")
  ("whether two strings are one, found to be strings only later"
   ((defun same (a b) (eq a b))
    (defun main () (if (same "ab" "ab") 1 0)))
   xo-lisp:not-built nil "kept once")
  ("the function that gives the number of a character, kept as a value"
   (funcall #'char-code #\a)
   xo-lisp:malformed-form nil "numbers the characters")
  ("a character or NIL, as a type"
   ((defun pick (c) (declare (type (or null character) c)) (if c 1 0))
    (defun main () (pick #\a)))
   xo-lisp:not-built nil "only a number of 8 bits or NIL")
  ("the number of a character, as CHAR-INT"
   (char-int #\A)
   xo-lisp:malformed-form nil "numbers the characters")
  ("a font that goes too far across"
   ((defsprite dot "#.......")
    (deffont wide (:advance 256) (#\a dot))
    (defun main () 1))
   xo-lisp:malformed-form)
  ("a font with something else said of it"
   ((defsprite dot "#.......")
    (deffont odd (:height 5) (#\a dot))
    (defun main () 1))
   xo-lisp:malformed-form)
  ("a font with a name where a character is wanted"
   ((defsprite dot "#.......")
    (deffont named () (a dot))
    (defun main () 1))
   xo-lisp:malformed-form)
  ("a font with the name of a function of Common Lisp's"
   ((defsprite dot "#.......")
    (deffont list () (#\a dot))
    (defun main () 1))
   xo-lisp:malformed-form)
  ("a character added to a number"
   (+ #\A 1)
   xo-lisp:type-mismatch)
  ("a character compared with a number"
   (if (char= #\A 65) 1 0)
   xo-lisp:type-mismatch)
  ("a character compared as a number is"
   (if (= #\A #\A) 1 0)
   xo-lisp:type-mismatch)
  ("the number of a character"
   (char-code #\A)
   xo-lisp:malformed-form nil "numbers the characters")
  ("the character of a number"
   (if (char= (code-char 65) #\A) 1 0)
   xo-lisp:malformed-form nil "numbers the characters")
  ("a character of a list"
   (let ((xs (list 1 2))) (if (char= (char xs 0) #\A) 1 0))
   xo-lisp:type-mismatch)
  ("a character of a string, by a number with a sign"
   ((defvar *s* "ABC")
    (defun main ()
      (let ((i 1))
        (declare (type (signed-byte 8) i))
        (if (char= (char *s* i) #\B) 1 0))))
   xo-lisp:type-mismatch nil "a sign")
  ("a string where a number is wanted"
   (+ "A" 1)
   xo-lisp:type-mismatch)
  ("a string given to a variable that holds a number"
   (let ((x 1)) (setq x "A") 2)
   xo-lisp:type-mismatch)
  ("NIL given to a variable that holds a character"
   (let ((c #\A)) (setq c nil) 2)
   xo-lisp:type-mismatch)
  ("a character of a string that is set"
   (let ((s "AB")) (setf (char s 0) #\B) 1)
   xo-lisp:malformed-form)
  ("a character of a string read as the element of an array is"
   (let ((s "AB")) (if (char= (aref s 0) #\A) 1 0))
   xo-lisp:type-mismatch nil "read with CHAR")
  ("a string in an array"
   (let ((a (make-array 2 :initial-element "A"))) (length (aref a 0)))
   xo-lisp:type-mismatch)
  ("how long a string is, where it is not yet known to be one"
   ((defun long (s) (length s))
    (defun main () (long "AB")))
   xo-lisp:type-mismatch nil "(declare (type string")
  ("a string of more than 255 characters"
   ((defun main () (length #.(make-string 256 :initial-element #\a))))
   xo-lisp:too-many)
  ("a digit made of a number with a sign"
   (let ((n 3))
     (declare (type (signed-byte 8) n))
     (if (char= (digit-char n) #\3) 1 0))
   xo-lisp:type-mismatch nil "has a sign"))

(define-test "a program of more than 256 characters is refused"
  (refused `((defun main ()
               (+ ,@(loop for code from 200 below 450
                          collect `(if (char= ,(code-char code) #\0) 1 0)))))
           'xo-lisp:too-many))

(define-checks "what a string and a font are in the ROM"
  (let* ((compiled (xo-lisp:compile-program
                    (with-letters
                      (defvar *a* "AB 7")
                      (defvar *b* "AB 7")
                      (defun main () (+ (length *a*) (length *b*))))
                    :main "MAIN"))
         (bytes (xo-lisp:compiled-bytes compiled))
         (text (search #(4 10 11 12 7) bytes)))
    (check "a string is how long it is, then the numbers of its characters"
           (integerp text))
    (check "a string written twice is in the ROM once"
           (and text (null (search #(4 10 11 12 7) bytes :start2 (1+ text)))))
    (check "a font is how far across it goes, its last number, and its table"
           (let ((font (search #(4 12 0 0) bytes)))
             (and font
                  ;; The digits have no sprite, nor has the space.
                  (every #'zerop (subseq bytes (+ font 2) (+ font 2 20)))
                  (notany #'zerop (list (aref bytes (+ font 2 21))
                                        (aref bytes (+ font 2 23))))
                  (every #'zerop
                         (subseq bytes (+ font 2 24) (+ font 2 26))))))))

(define-checks "one routine draws every string of a font, and of fonts of its kind"
  (flet ((routines (forms)
           (count-if (lambda (label)
                       (let ((name (symbol-name
                                    (if (consp label) (car label) label))))
                         (and (search "%DRAW-STRING-" name)
                              (not (search "-" name
                                           :start2 (length "%DRAW-STRING-"))))))
                     (xo-lisp:compiled-labels
                      (xo-lisp:compile-program forms :main "MAIN")))))
    (check "three strings drawn in one font"
           (= 1 (routines (with-letters
                            (defun main ()
                              (draw-string small "A" 0 0)
                              (draw-string small "B" 0 8)
                              (draw-string small "AB" 0 16))))))
    (check "a program that draws no string has none"
           (= 0 (routines (with-letters (defun main () 1)))))))

;;; --- Strings and fonts as values, and fonts of other kinds --------------

(define-run-tests
  ("how long a string is, given by a function defined later and said to be one"
   ((defun main () (length (the string (name))))
    (defun name () "abc"))
   3)
  ("LENGTH, passed as a function, of a string"
   (funcall #'length "abc")
   3)
  ("LENGTH mapped over a list of strings"
   (let ((n 0))
     (dolist (each (mapcar #'length (list "a" "abc"))) (incf n each))
     n)
   4)
  ("whether there is a string, asked with NULL and with EQ of NIL"
   ((defun there (s)
      (declare (type string s))
      (+ (if (null s) 0 1) (if (eq s nil) 0 2) (if (eq nil s) 0 4)))
    (defun main () (+ (there "ab") (* 8 (there nil)))))
   7)
  ("a string of which only the first character is drawn over says so"
   #.(with-letters
       (defun main ()
         (draw letter-a 0 0)
         (if (draw-string small "AB" 0 0) 1 0)))
   1)
  ("whether two characters are the same, as a value"
   (let ((s "aba") (same nil) (other nil))
     (setq same (char= (char s 0) (char s 2))
           other (char= (char s 0) (char s 1)))
     (+ (if same 2 0) (if other 1 0)))
   2)
  ("whether two characters differ, as a value"
   (let ((s "aba") (differ nil) (other nil))
     (setq differ (char/= (char s 0) (char s 1))
           other (char/= (char s 0) (char s 2)))
     (+ (if differ 2 0) (if other 1 0)))
   2)
  ("two characters that are the same do not differ"
   (if (char/= #\a #\a) 1 0)
   0)
  ("a string and a character declared with no TYPE"
   ((defun starts (s c)
      (declare (string s) (character c))
      (if (char= (char s 0) c) (length s) 0))
    (defun main () (starts "abc" #\a)))
   3)
  ("a string or NIL, declared the other way round"
   ((defun long (s) (declare (type (or string null) s)) (length s))
    (defun main () (+ (long nil) (long "abc"))))
   3)
  ("a list of strings, each of which may be NIL, as its type"
   ((defun total (names)
      (declare (type (list (or null string)) names))
      (let ((n 0)) (dolist (each names) (incf n (length each))) n))
    (defun main () (total (list "a" "bc"))))
   3)
  ("the arguments of DRAW-CHARACTER are worked out once each, in the order written"
   #.(with-letters
       (defvar *order* 0)
       (defun note (n) (setq *order* (+ (* *order* 4) n)) 0)
       (defun pick () (note 1) small)
       (defun letter () (note 2) #\A)
       (defun main ()
         (draw-character (pick) (letter) (note 3) (note 0))
         *order*))
   108)
  ("a string or NIL, declared as Common Lisp has it"
   ((defun long (s) (declare (type (or null string) s)) (length s))
    (defun main () (+ (long nil) (long "ab"))))
   2)
  ("a string in a field declared SIMPLE-STRING"
   ((defstruct page (title "" :type simple-string))
    (defun main () (let ((p (make-page :title "ab"))) (length (page-title p)))))
   2)
  ("a font in a variable of the whole program"
   #.(with-letters
       (defvar *font* small)
       (defun main ()
         (draw-string *font* "A" 0 0)
         (if (draw-character *font* #\A 0 0) 1 0)))
   1)
  ("a font in a field of a structure"
   #.(with-letters
       (defstruct page (font small :type (font 4)))
       (defun main ()
         (let ((p (make-page)))
           (draw-string (page-font p) "A" 0 0)
           (if (draw-character (page-font p) #\A 0 0) 1 0))))
   1)
  ("a font that a closure captures"
   #.(with-letters
       (defun call (f) (declare (type (function () boolean) f)) (funcall f))
       (defun main ()
         (let ((font small))
           (let ((f (lambda () (draw-string font "A" 0 0))))
             (call f)
             (if (call f) 1 0)))))
   1)
  ("whether two characters are the same, asked with EQ"
   (let ((s "aba")) (if (eq (char s 0) (char s 2)) 1 0))
   1))

(define-screen-tests
  ("a font of sprites of two planes is drawn in both"
   ((defsprite flag
      "12......"
      "3.......")
    (deffont flags () (#\F flag))
    (defun main () (draw-string flags "FF" 0 0) (draw-character flags #\F 4 2)))
   "#o......#o.."
   "@.......@..."
   "....#o......"
   "....@.......")
  ("what is drawn while a string's place is worked out leaves its planes as they are"
   ((defsprite flag
      "12......"
      "3.......")
    (defsprite dot
      "#......."
      "#.......")
    (deffont flags () (#\F flag))
    (defun where () (draw dot 20 0) 0)
    (defun main () (draw-string flags "F" (where) 0)))
   "#o..................#..."
   "@...................#...")
  ("and so does what is drawn while a character's is"
   ((defsprite flag
      "12......"
      "3.......")
    (defsprite dot
      "#......."
      "#.......")
    (deffont dots () (#\F dot))
    (defun where () (draw flag 20 0) 0)
    (defun main () (draw-character dots #\F (where) 0)))
   "#...................#o.."
   "#...................@...")
  ("a font of one plane, drawn after the second plane was drawn in, is in the first"
   ((defsprite dot "#.......")
    (deffont dots () (#\. dot))
    (defun main ()
      (draw-on 2 dot 0 0)
      (draw-string dots "." 2 0)
      (draw-on 2 dot 4 0)
      (draw-character dots #\. 6 0)))
   "o.#.o.#.")
  ("a font of two planes, known where it is drawn only by its type"
   ((defsprite flag
      "12......"
      "3.......")
    (deffont flags () (#\F flag))
    (defun show (f) (declare (type (font 2 2) f)) (draw-string f "F" 1 0))
    (defun main () (show flags)))
   ".#o."
   ".@..")
  ("a font of large sprites goes sixteen across for each"
   ((defsprite corner
        "#..............#"
        "#..............."
        "#..............."
        "#..............."
        "#..............."
        "#..............."
        "#..............."
        "#..............."
        "#..............."
        "#..............."
        "#..............."
        "#..............."
        "#..............."
        "#..............."
        "#..............."
        "#..............#")
    (deffont large () (#\L corner))
    (defun main ()
      (draw-string large "LL" 0 0)
      (draw-character large #\L 32 0)))
   "#..............##..............##..............#"
   "#...............#...............#..............."
   "#...............#...............#..............."
   "#...............#...............#..............."
   "#...............#...............#..............."
   "#...............#...............#..............."
   "#...............#...............#..............."
   "#...............#...............#..............."
   "#...............#...............#..............."
   "#...............#...............#..............."
   "#...............#...............#..............."
   "#...............#...............#..............."
   "#...............#...............#..............."
   "#...............#...............#..............."
   "#...............#...............#..............."
   "#..............##..............##..............#")
  ("how far across a font goes, worked out from a constant"
   ((defsprite dot "#.......")
    (defconstant +half+ 2)
    (deffont dots (:advance (* 2 +half+)) (#\. dot))
    (defun main () (draw-string dots "..." 0 0)))
   "#...#...#...")
  ("a font that goes nowhere across draws every character in one place"
   ((defsprite dot "#.......")
    (defsprite bar ".##.....")
    (deffont still (:advance 0) (#\a dot) (#\b bar))
    (defun main () (draw-string still "ab" 1 0)))
   ".###")
  ("a font, a string and a place that a closure captures"
   #.(with-letters
       (defun call (f) (declare (type (function () boolean) f)) (funcall f))
       (defun main ()
         (let ((font small) (word "BA") (x 3) (y 1))
           (call (lambda () (draw-string font word x y)))
           (call (lambda () (draw-character font (char word 0) (+ x 8) y))))))
   "................"
   "...##...#..##..."
   "...###.#.#.###.."
   "...#.#.###.#.#.."
   "...##..#.#.##...")
  ("a font, a string and a place in variables of the whole program"
   #.(with-letters
       (defvar *font* small)
       (defvar *word* "BA")
       (defvar *x* 3)
       (defvar *y* 1)
       (defun main ()
         (draw-string *font* *word* *x* *y*)
         (draw-character *font* (char *word* 0) (+ *x* 8) *y*)))
   "................"
   "...##...#..##..."
   "...###.#.#.###.."
   "...#.#.###.#.#.."
   "...##..#.#.##...")
  ("the first of an empty list of fonts draws nothing"
   #.(with-letters
       (defun main ()
         (let ((fonts (list small)))
           (pop fonts)
           (draw-string (car fonts) "AB" 0 0)
           (draw-character (car fonts) #\A 0 0))))
   "...."))

;;; The numbers of characters past 127 take the carries of the table's
;;; arithmetic, and a program has that many only if it is made of them.
(defun characters-from (code count)
  "A string of COUNT characters, from the one whose code is CODE on."
  (coerce (loop for each from code below (+ code count)
                collect (code-char each))
          'string))

(define-test "a program of exactly 256 characters is taken"
  (eql 246 (run-program `((defvar *one* ,(characters-from 300 200))
                          (defvar *other* ,(characters-from 500 46))
                          (defun main ()
                            (+ (length *one*) (length *other*)))))))

(define-test "the characters numbered highest are found in a font, and drawn"
  (multiple-value-bind (value machine)
      (run-program
       `((defsprite dot "#.......")
         (defsprite bar "###.....")
         (defvar *one* ,(characters-from 300 200))
         (defvar *other* ,(characters-from 500 44))
         (defvar *n* 1)
         ;; X and Y are numbered 254 and 255.
         (deffont high (:advance 4) (,(code-char 300) bar) (#\x dot) (#\y bar))
         (defun main ()
           (let ((s (if (= *n* 1)
                        ,(format nil "~Cxy~Cy" (code-char 300) (code-char 543))
                        "x")))
             (draw-string high s 0 0)
             (draw-character high (char s 2) 24 0)
             (draw-character high (char s 1) 28 0)
             (+ (length *one*) (length *other*))))))
    (let ((row (first (chip8:screen-rows machine))))
      (values (and (eql value 244)
                   (string= "###.#...###.....###.....###.#..." row :end2 32)
                   (= 14 (lit (chip8:screen-rows machine))))
              (format nil "It gives ~S, and the first row is ~A."
                      value (subseq row 0 32))))))

(define-test "the last character of the longest string is read"
  (let ((text (concatenate 'string (make-string 254 :initial-element #\z) "q")))
    (eql 255 (run-program `((defvar *s* ,text)
                            (defvar *i* 254)
                            (defun main ()
                              (if (char= (char *s* *i*) #\q)
                                  (length *s*)
                                  0)))))))

;;; --- Two strings compared -----------------------------------------------

(define-run-tests
  ("two strings written the same have the same characters"
   (if (string= "abc" "abc") 1 0)
   1)
  ("two strings written with another character have not"
   (if (string= "abc" "abx") 1 0)
   0)
  ("strings compared where neither is known: the same, another last character, a shorter one, two with nothing in them, one with nothing in it, and another first character"
   ((defun same (a b) (declare (type string a b)) (if (string= a b) 1 0))
    (defun main ()
      (+ (same "abc" "abc")
         (* 2 (same "abc" "abd"))
         (* 4 (same "ab" "abc"))
         (* 8 (same "" ""))
         (* 16 (same "" "a"))
         (* 32 (same "xbc" "abc")))))
   9)
  ("a string that begins as a longer one does is not the same as it, either way round"
   ((defun same (a b) (declare (type string a b)) (if (string= a b) 1 0))
    (defun main () (+ (same "abcd" "abc") (same "abc" "abcd"))))
   0)
  ("two strings in global variables, compared"
   ((defvar *a* "hello")
    (defvar *b* "hell")
    (defvar *c* "hello")
    (defun main ()
      (+ (if (string= *a* *b*) 1 0) (if (string= *a* *c*) 2 0))))
   2)
  ("a string compared with itself"
   (let ((s "ab")) (if (string= s s) 1 0))
   1)
  ("the strings of a list, each compared with one"
   (let ((names (list "up" "down" "up" "left")) (count 0))
     (dolist (name names) (when (string= name "up") (incf count)))
     count)
   2)
  ("whether two strings are the same, held in a variable"
   (let ((s "abc")) (let ((same (string= s "abc"))) (if same 7 8)))
   7)
  ("whether two strings are the same, as what a function gives"
   ((defun same (a b) (string= a b))
    (defun main () (+ (if (same "q" "q") 1 0) (if (same "q" "r") 2 0))))
   1)
  ("strings found to be strings only by being compared"
   ((defun same (a b) (if (string= a b) 1 0))
    (defun main () (same "ab" "ab")))
   1)
  ("what is compared is worked out once, the first before the second"
   (let ((n 1))
     (if (string= (progn (incf n) "a") (progn (setq n (* n 2)) "a")) n 0))
   4)
  ("the variables of a function are as they were after two strings are compared"
   (let ((a 1) (b 2) (c 3) (d 4) (e 5) (f 6) (g 7) (s "abcd") (u "abce"))
     (if (string= s u) 0 (+ a b c d e f g)))
   28)
  ("and so are what a function is given"
   ((defun sum (a b c d e s u)
      (declare (type string s u))
      (let ((same (string= s u)))
        (+ a b c d e (if same 100 0))))
    (defun main () (sum 1 2 3 4 5 "abcd" "abcd")))
   115)
  ("strings compared that a function keeps in memory, past its registers"
   ((defun sum (a b c d e f g h i j k s u)
      (declare (type string s u))
      (+ a b c d e f g h i j k (if (string= s u) 100 0)))
    (defun main () (sum 1 2 3 4 5 6 7 8 9 10 11 "abcd" "abcd")))
   166)
  ("the function that compares two strings, called as a value"
   (if (funcall #'string= "a" "a") 1 0)
   1))

(define-test "two of the longest strings that differ in the last character alone"
  (let ((a (concatenate 'string (make-string 254 :initial-element #\z) "q"))
        (b (concatenate 'string (make-string 254 :initial-element #\z) "r")))
    (eql 2 (run-program
            `((defun same (a b)
                (declare (type string a b))
                (if (string= a b) 1 0))
              (defvar *copy* ,a)
              (defun main ()
                (+ (same ,a ,b) (* 2 (same ,a *copy*)))))))))

(define-test "a string compared with NIL, where a string was wanted, stops the program"
  (handler-case
      (progn (run-program
              (as-program '(let ((names (list "a")))
                            (pop names)
                            (if (string= "a" (car names)) 1 0))))
             (values nil "It did not stop."))
    (nil-as-number () t)))

(define-test "and so does NIL compared with a string"
  (handler-case
      (progn (run-program
              (as-program '(let ((names (list "a")))
                            (pop names)
                            (if (string= (car names) "a") 1 0))))
             (values nil "It did not stop."))
    (nil-as-number () t)))

(define-test "and NIL compared with NIL, where both were to be strings"
  (handler-case
      (progn (run-program
              (as-program '(let ((names (list "a")))
                            (pop names)
                            (if (string= (car names) (car names)) 1 0))))
             (values nil "It did not stop."))
    (nil-as-number () t)))

(define-checks "what comparing two strings takes in the ROM"
  (flet ((routine-p (program)
           (find "%STRING=" (xo-lisp:compiled-labels
                             (xo-lisp:compile-program (as-program program)
                                                      :main "MAIN"))
                 :key (lambda (label)
                        (symbol-name (if (consp label) (car label) label)))
                 :test #'string=)))
    (check "two strings that are known as the program is compiled are compared then"
           (not (routine-p '(if (string= "abc" "abd") 1 0))))
    (check "two that are not are compared by a routine"
           (routine-p '((defun same (a b) (if (string= a b) 1 0))
                        (defun main () (same "ab" "ab")))))
    (check "a program that compares no strings has no routine for it"
           (not (routine-p '(length "abc"))))))

(define-refusal-tests
  ("a string compared with a character"
   (if (string= "a" #\a) 1 0)
   xo-lisp:type-mismatch nil "string is wanted")
  ("a string compared with a number"
   (let ((s "a")) (if (string= s 3) 1 0))
   xo-lisp:type-mismatch nil "string is wanted")
  ("a part of a string compared with a part of another"
   (if (string= "abc" "abd" :end1 2 :end2 2) 1 0)
   xo-lisp:malformed-form nil "STRING= takes 2 arguments")
  ("a string compared with nothing"
   (let ((s "a")) (if (string= s) 1 0))
   xo-lisp:malformed-form nil "STRING= takes 2 arguments"))
