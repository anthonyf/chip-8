;;;; Text, in XO-Lisp: a font of letters three pixels wide and five high,
;;;; and some strings drawn in it. A key from 0 to 9 is counted and shown,
;;;; and the count is drawn digit by digit.
;;;;
;;;; Build it and run it from the project's directory:
;;;;
;;;;     sbcl --load tools/xo-lisp.lisp examples/text.lisp
;;;;     sbcl --load run.lisp examples/text.ch8 xo-chip
;;;;
;;;; A string is written in the program and kept in the ROM. The compiler
;;;; numbers the characters itself: the digits are 0 to 9, so a digit
;;;; worked out as the program runs is its character, as DIGIT-CHAR gives
;;;; it. A font says which sprite is drawn for each character, and how far
;;;; across each goes. The font here can be copied into a program of your
;;;; own, with only the letters it uses.
(in-package #:xo-lisp-user)

(defprogram text)

;;; The letters, each a sprite of five rows.
(defsprite glyph-a
  ".#......"
  "#.#....."
  "###....."
  "#.#....."
  "#.#.....")
(defsprite glyph-b
  "##......"
  "#.#....."
  "##......"
  "#.#....."
  "##......")
(defsprite glyph-c
  ".##....."
  "#......."
  "#......."
  "#......."
  ".##.....")
(defsprite glyph-d
  "##......"
  "#.#....."
  "#.#....."
  "#.#....."
  "##......")
(defsprite glyph-e
  "###....."
  "#......."
  "##......"
  "#......."
  "###.....")
(defsprite glyph-f
  "###....."
  "#......."
  "##......"
  "#......."
  "#.......")
(defsprite glyph-g
  ".##....."
  "#......."
  "#.#....."
  "#.#....."
  ".##.....")
(defsprite glyph-h
  "#.#....."
  "#.#....."
  "###....."
  "#.#....."
  "#.#.....")
(defsprite glyph-i
  "###....."
  ".#......"
  ".#......"
  ".#......"
  "###.....")
(defsprite glyph-j
  "..#....."
  "..#....."
  "..#....."
  "#.#....."
  ".#......")
(defsprite glyph-k
  "#.#....."
  "#.#....."
  "##......"
  "#.#....."
  "#.#.....")
(defsprite glyph-l
  "#......."
  "#......."
  "#......."
  "#......."
  "###.....")
(defsprite glyph-m
  "#.#....."
  "###....."
  "###....."
  "#.#....."
  "#.#.....")
(defsprite glyph-n
  "##......"
  "#.#....."
  "#.#....."
  "#.#....."
  "#.#.....")
(defsprite glyph-o
  ".#......"
  "#.#....."
  "#.#....."
  "#.#....."
  ".#......")
(defsprite glyph-p
  "##......"
  "#.#....."
  "##......"
  "#......."
  "#.......")
(defsprite glyph-q
  ".#......"
  "#.#....."
  "#.#....."
  "###....."
  ".##.....")
(defsprite glyph-r
  "##......"
  "#.#....."
  "##......"
  "#.#....."
  "#.#.....")
(defsprite glyph-s
  ".##....."
  "#......."
  ".#......"
  "..#....."
  "##......")
(defsprite glyph-t
  "###....."
  ".#......"
  ".#......"
  ".#......"
  ".#......")
(defsprite glyph-u
  "#.#....."
  "#.#....."
  "#.#....."
  "#.#....."
  "###.....")
(defsprite glyph-v
  "#.#....."
  "#.#....."
  "#.#....."
  "#.#....."
  ".#......")
(defsprite glyph-w
  "#.#....."
  "#.#....."
  "###....."
  "###....."
  "#.#.....")
(defsprite glyph-x
  "#.#....."
  "#.#....."
  ".#......"
  "#.#....."
  "#.#.....")
(defsprite glyph-y
  "#.#....."
  "#.#....."
  ".#......"
  ".#......"
  ".#......")
(defsprite glyph-z
  "###....."
  "..#....."
  ".#......"
  "#......."
  "###.....")
(defsprite glyph-0
  "###....."
  "#.#....."
  "#.#....."
  "#.#....."
  "###.....")
(defsprite glyph-1
  ".#......"
  "##......"
  ".#......"
  ".#......"
  "###.....")
(defsprite glyph-2
  "##......"
  "..#....."
  ".#......"
  "#......."
  "###.....")
(defsprite glyph-3
  "##......"
  "..#....."
  ".#......"
  "..#....."
  "##......")
(defsprite glyph-4
  "#.#....."
  "#.#....."
  "###....."
  "..#....."
  "..#.....")
(defsprite glyph-5
  "###....."
  "#......."
  "##......"
  "..#....."
  "##......")
(defsprite glyph-6
  ".##....."
  "#......."
  "###....."
  "#.#....."
  "###.....")
(defsprite glyph-7
  "###....."
  "..#....."
  ".#......"
  ".#......"
  ".#......")
(defsprite glyph-8
  "###....."
  "#.#....."
  "###....."
  "#.#....."
  "###.....")
(defsprite glyph-9
  "###....."
  "#.#....."
  "###....."
  "..#....."
  "##......")
(defsprite glyph-full-stop
  "........"
  "........"
  "........"
  "........"
  ".#......")
(defsprite glyph-exclamation
  ".#......"
  ".#......"
  ".#......"
  "........"
  ".#......")
(defsprite glyph-dash
  "........"
  "........"
  "###....."
  "........"
  "........")
(defsprite glyph-question
  "##......"
  "..#....."
  ".#......"
  "........"
  ".#......")
(defsprite glyph-colon
  "........"
  ".#......"
  "........"
  ".#......"
  "........")

;;; The font: each character and its sprite, four pixels across for each.
;;; A space is only room.
(deffont small (:advance 4)
  (#\A glyph-a) (#\B glyph-b) (#\C glyph-c) (#\D glyph-d) (#\E glyph-e)
  (#\F glyph-f) (#\G glyph-g) (#\H glyph-h) (#\I glyph-i) (#\J glyph-j)
  (#\K glyph-k) (#\L glyph-l) (#\M glyph-m) (#\N glyph-n) (#\O glyph-o)
  (#\P glyph-p) (#\Q glyph-q) (#\R glyph-r) (#\S glyph-s) (#\T glyph-t)
  (#\U glyph-u) (#\V glyph-v) (#\W glyph-w) (#\X glyph-x) (#\Y glyph-y)
  (#\Z glyph-z) (#\0 glyph-0) (#\1 glyph-1) (#\2 glyph-2) (#\3 glyph-3)
  (#\4 glyph-4) (#\5 glyph-5) (#\6 glyph-6) (#\7 glyph-7) (#\8 glyph-8)
  (#\9 glyph-9) (#\. glyph-full-stop) (#\! glyph-exclamation)
  (#\- glyph-dash) (#\? glyph-question) (#\: glyph-colon) (#\Space nil))

(defconstant +left+ 2 "How far in from the left every line begins.")

(defvar *count* 0)
(declaim (type (unsigned-byte 16) *count*))

(defun show (line row)
  "Draw LINE, a string, on the row numbered ROW from the top."
  (draw-string small line +left+ (+ 2 (* row 7))))

(defun show-number (number x y)
  "Draw NUMBER, of five digits at most, so that its last digit is at X."
  (declare (type (unsigned-byte 16) number))
  (let ((left number) (at x))
    (loop
      (draw-character small (digit-char (mod left 10)) at y)
      (setq left (floor left 10))
      (when (= left 0) (return))
      (decf at 4))))

(defun show-count ()
  ;; Drawn again where it is, the number is taken off.
  (show-number *count* 56 23))

(defun show-key (key)
  ;; After the line that asks for it.
  (draw-character small (digit-char key) 58 16))

(defun main ()
  (show "TEXT IN XO-LISP" 0)
  (show "PRESS 0 TO 9:" 2)
  (show "KEYS:" 3)
  (show-count)
  (let ((last 0) (shown nil))
    (loop
      (let ((key (wait-for-key)))
        (when (< key 10)
          (when shown (show-key last))
          (show-key key)
          (setq last key shown t)
          (show-count)
          (incf *count*)
          (show-count))))))

(build-rom "text.ch8")
