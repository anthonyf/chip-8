;;;; Characters, strings and fonts.
;;;;
;;;; A character is a byte: its number, which the compiler gives it, and
;;;; which is no number that Common Lisp has for it. The digits are 0 to 9,
;;;; and every other character is numbered from 10 as the program comes to
;;;; it. A string is written in the program, and is the address of its
;;;; bytes in the ROM: how long it is, then its characters. Nothing owns
;;;; it, and it is never changed. Where there is none it is NIL, the
;;;; pointer of nought, as the first of an empty list of strings is. A
;;;; font is the address of a table in the ROM: how far across each
;;;; character goes, the greatest number it has a character for, and then
;;;; the address of the sprite of each number up to that one, or nought
;;;; where it has none.
(in-package #:xo-lisp)

;;; --- Characters ---------------------------------------------------------

(defun character-number (character form)
  "The number of CHARACTER in this program, which is written in FORM."
  (let ((table (program-characters *program*)))
    (or (gethash character table)
        (position character "0123456789")
        (let ((number (+ 10 (hash-table-count table))))
          (when (> number 255)
            (refuse 'too-many form
                    "A program has 256 characters at most, the ten digits ~
                     among them, and ~S is one more."
                    character :limit 256 :count (1+ number)))
          (setf (gethash character table) number)))))

(defun type-characters (node)
  "The typer of what asks something of characters, and says yes or no."
  (dolist (argument (primitive-arguments node))
    (unify :character (node-type argument) (node-form argument)))
  (setf (node-type node) :boolean))

(define-primitive "CHAR=" (2)
  :typer #'type-characters
  :folder (truth-folder #'eql)
  :generator #'gen-boolean
  :tester (equality-tester)
  :pure-p t)

(define-primitive "CHAR/=" (2)
  :typer #'type-characters
  :folder (truth-folder (lambda (a b) (not (eql a b))))
  :generator #'gen-boolean
  :tester (equality-tester :differ t)
  :pure-p t)

;;; A digit is its own number, so DIGIT-CHAR has nothing to work out. In
;;; Common Lisp a number past 9 has no digit, and DIGIT-CHAR gives NIL for
;;; it: here that is NIL where a character is used, and the program stops.
(defparameter *digit-count* "A digit is not made of"
  "What begins what is said of a digit made of a number that has a sign.")

(define-primitive "DIGIT-CHAR" (1)
  :typer (lambda (node)
           (let ((argument (first (primitive-arguments node))))
             (type-count argument *digit-count*)
             (setf (node-type node) :character)))
  :folder (lambda (values)
            (if (<= 0 (first values) 9)
                (values (first values) t)
                (values nil nil)))
  :generator (lambda (node)
               (let ((argument (first (primitive-arguments node))))
                 (check-count argument *digit-count*)
                 (gen argument)
                 (use-routine "%STOP")
                 (when (= 2 (node-size argument))
                   (emit 'se (v 0) 0)
                   (emit 'jp '%no-number)
                   (emit 'ld (v 0) (v 1))))
               (emit 'ld (v +vc+) 9)
               (emit 'sub (v +vc+) (v 0))
               (emit 'se 'vf 1)
               (emit 'jp '%no-number))
  :pure-p t
  :stops-p t)

(defun refuse-character-code (name form)
  "Refuse FORM, which asks with NAME for the number of a character, or the
character of a number."
  (refuse 'malformed-form form
          "~A is not taken: the compiler numbers the characters of a ~
           program itself, and not as Common Lisp does, so the number would ~
           be another here. Compare characters with CHAR=, and make one of ~
           a digit with DIGIT-CHAR."
          name))

(dolist (each *character-codes*)
  ;; A name of its own for each, and not the one that the DOLIST steps.
  (let ((name each))
    (define-special name (form context)
      (refuse-character-code name form))))

;;; --- Strings ------------------------------------------------------------

(defun string-constant (string form)
  "The node for STRING, written in the program as FORM. One that is written
twice is in the ROM once."
  (when (> (length string) 255)
    (refuse 'too-many form
            "A string has 255 characters at most, and this has ~D."
            (length string) :limit 255 :count (length string)))
  (let ((label (or (gethash string (program-strings *program*))
                   (let ((label (make-label "TEXT"))
                         (numbers (loop for character across string
                                        collect (character-number character
                                                                  form))))
                     (push (list* label (length string) numbers)
                           (program-data *program*))
                     (setf (gethash label (program-texts *program*)) string
                           (gethash string (program-strings *program*))
                           label)))))
    (make-address :label label :type :string :form form)))

(defun known-string (node)
  "The string that NODE is, if that is known now."
  (let ((label (constant-address node)))
    (and label (values (gethash label (program-texts *program*))))))

(defun type-string (node)
  "Hold the first argument of NODE to being a string."
  (let ((string (first (primitive-arguments node))))
    (unify :string (node-type string) (node-form string))))

(define-primitive "%STRING-LENGTH" (1)
  :typer (lambda (node)
           (type-string node)
           (setf (node-type node) :u8))
  :teller (lambda (node)
            (let ((string (known-string (first (primitive-arguments node)))))
              (if string (values (length string) t) (values nil nil))))
  ;; NIL where a string is wanted has no characters, as LENGTH of NIL is
  ;; nought in Common Lisp: its pointer is nought, and so is what is left
  ;; in V0.
  :generator (lambda (node)
               (let ((end (make-label)))
                 (gen (first (primitive-arguments node)))
                 (skip-if-nil end)
                 (point)
                 (emit 'ld (v 0) '[i])
                 (emit-label end)))
  :pure-p t)

(define-by-type "LENGTH" (form node)
  (and (eq :string (prune (node-type node)))
       (typed-primitive "%STRING-LENGTH" form (list node))))

;;; A character of a string. A number that is not less than how long the
;;; string is stops the program, as an index outside its array does: so
;;; does any number where there is NIL and no string.
(defparameter *string-count* "A string is not counted along with"
  "What begins what is said of a string read at a number that has a sign.")

(defun type-char (node)
  "The typer of CHAR: of a string and a number with no sign, a character."
  (type-string node)
  (type-count (second (primitive-arguments node)) *string-count*)
  (setf (node-type node) :character))

(defun gen-char (node)
  "Leave in V0 the character of the string at the number, or stop the
program if the string has none there."
  (destructuring-bind (string index) (primitive-arguments node)
    (check-count index *string-count*)
    ;; A number that is known now and less than nought stops the program
    ;; where it is come to, as it does for an array: read as a byte it
    ;; could be inside a long string.
    (multiple-value-bind (value known) (constant-value index)
      (when (and known (minusp value))
        (gen-effect string)
        (use-routine "%STOP")
        (load-constant (ldb (byte 16 0) value) 2 +vd+)
        (emit 'jp '%out-of-bounds)
        (return-from gen-char)))
    (gen string)
    (let* ((size (node-size index))
           (wide-p (= size 2)))
      ;; The number in VE, or VD:VE, which the stop shows.
      (fetch index size :copy t)
      (use-routine "%STOP")
      (skip-if-nil (if wide-p '%out-of-bounds '%out-of-bounds-8))
      (point)
      (emit 'ld (v +vc+) (v 0))
      (emit 'ld (v 0) '[i])
      (when wide-p
        (emit 'se (v +vd+) 0)
        (emit 'jp '%out-of-bounds))
      ;; How long it is, less the number: no borrow if the number is past
      ;; the end.
      (emit 'subn (v 0) (v +ve+))
      (emit 'se 'vf 0)
      (emit 'jp (if wide-p '%out-of-bounds '%out-of-bounds-8))
      ;; The character is one past the number, after the length.
      (emit 'ld (v 0) (v +vc+))
      (emit 'add (v +ve+) 1)
      (emit 'add (v 1) (v +ve+))
      (emit 'add (v 0) 'vf)
      (point)
      (emit 'ld (v 0) '[i]))))

(dolist (name '("CHAR" "SCHAR"))
  (define-primitive name (2)
    :typer #'type-char
    :generator #'gen-char
    :hold-all-p t
    :pure-p t
    :stops-p t))

;;; Whether two strings have the same characters. It is true at once of a
;;; string and itself, which two that are written the same are here. NIL
;;; where a string is wanted stops the program: in Common Lisp NIL is
;;; compared as the name it has, a string of three characters, and that is
;;; not what a program that has no string there means.
(define-routine "%STRING=" (:depth 2 :needs ("%POINT" "%POINT-DE" "%STOP"))
  ;; V0 := 1 if the string at V0:V1 and the string at VD:VE are as long as
  ;; each other and have the same characters, and 0 if not. V2:V3 is
  ;; where the first is read, and V4 how many characters are left.
  %string=
  (ld vc v0)
  (or vc v1)
  (sne vc 0)
  (jp %no-number)
  (ld vc vd)
  (or vc ve)
  (sne vc 0)
  (jp %no-number)
  (se v0 vd)
  (jp %string=-read)
  (se v1 ve)
  (jp %string=-read)
  (ld v0 1)
  (ret)
  %string=-read
  (ld i %string=-saved)
  (save v2 v4)
  (ld v2 v0)
  (ld v3 v1)
  (call %point)
  (ld v0 [i])
  (ld v4 v0)
  (call %point-de)
  (ld v0 [i])
  (se v0 v4)
  (jp %string=-differ)
  %string=-loop
  ;; The 1 is the answer if none is left, and the step to the next if one
  ;; is.
  (ld v0 1)
  (sne v4 0)
  (jp %string=-done)
  (add v3 v0)
  (add v2 vf)
  (add ve v0)
  (add vd vf)
  (ld v0 v2)
  (ld v1 v3)
  (call %point)
  (ld v0 [i])
  (ld vc v0)
  (call %point-de)
  (ld v0 [i])
  (add v4 255)
  (sne v0 vc)
  (jp %string=-loop)
  %string=-differ
  (ld v0 0)
  %string=-done
  (ld i %string=-saved)
  (load v2 v4)
  (ret)
  %string=-saved
  (bytes 0 0 0))

(define-primitive "STRING=" (2)
  :typer (lambda (node)
           (dolist (argument (primitive-arguments node))
             (unify :string (node-type argument) (node-form argument)))
           (setf (node-type node) :boolean))
  :teller (lambda (node)
            (destructuring-bind (a b)
                (mapcar #'known-string (primitive-arguments node))
              (if (and a b)
                  (values (if (string= a b) 1 0) t)
                  (values nil nil))))
  :generator (lambda (node)
               (destructuring-bind (a b) (primitive-arguments node)
                 (gen b)
                 (emit 'ld (v +vd+) (v 0))
                 (emit 'ld (v +ve+) (v 1))
                 (gen a)
                 (call-routine "%STRING=")))
  :hold-all-p t
  :pure-p t
  :stops-p t)

;;; --- Fonts --------------------------------------------------------------

(defun font-sprite (name form)
  "The address node of the sprite called NAME, for a font written as FORM."
  (let* ((maker (and name (symbolp name)
                     (known (program-constants *program*) name)))
         (node (and maker (funcall maker name)))
         (type (and node (prune (node-type node)))))
    (cond ((null node)
           (refuse 'unknown-name form
                   "~S is no sprite that is defined before this font: each ~
                    character of a font has the name of a sprite, or NIL ~
                    for one that is only room."
                   name :about name))
          ((not (and (address-p node) (consp type) (eq (first type) :sprite)))
           (refuse 'type-mismatch form
                   "~S is ~A, and each character of a font has the name of ~
                    a sprite, or NIL for one that is only room."
                   name (type-words type) :found type :about name)))
    node))

(define-definer ("DEFFONT" :least 2 :named-p t :kind "VALUE") (form library-p)
  (with-parts (name options &rest entries) ((rest form) form)
    (check-variable-name name form :global t)
    (let ((*definition* name)
          (advance nil)
          (kind nil)
          (sprites '()))
      (unless (and (proper-list-p options) (evenp (length options))
                   (not (characterp (first options))))
        (refuse 'malformed-form form
                "DEFFONT takes a name, then what is so of the whole font, as ~
                 (:advance 5) or (), then a character and its sprite, each ~
                 pair in a list."))
      (loop for (key value) on options by #'cddr
            do (unless (and (named-p key "ADVANCE") (keywordp key))
                 (refuse 'malformed-form form
                         "What is so of a whole font is :ADVANCE, how far ~
                          across each character goes, and ~S is something ~
                          else."
                         key))
               (when advance
                 (refuse 'malformed-form form
                         "This font is given :ADVANCE twice."))
               (setf advance (constant-form-value value form))
               (unless (typep advance '(integer 0 255))
                 (refuse 'malformed-form form
                         "A font goes from 0 to 255 across for each ~
                          character, and ~S is not that."
                         advance)))
      (unless entries
        (refuse 'malformed-form form "A font has a character at least."))
      (dolist (entry entries)
        (unless (and (proper-list-p entry) (= 2 (length entry))
                     (characterp (first entry)))
          (refuse 'malformed-form (if (consp entry) entry form)
                  "~S is not a character and its sprite, as (#\\A letter-a) ~
                   is."
                  entry))
        (destructuring-bind (character sprite) entry
          (when (assoc character sprites)
            (refuse 'malformed-form entry "~S is in this font twice."
                    character))
          (let ((node (and sprite (font-sprite sprite entry))))
            (when node
              (let ((type (prune (node-type node))))
                (unless (or (null kind) (equal kind type))
                  (refuse 'type-mismatch entry
                          "The sprites of a font are all of one kind, and ~
                           ~A is ~A where one before it is ~A."
                          sprite (type-words type) (type-words kind)
                          :wanted kind :found type))
                (setf kind type)))
            (push (cons character (and node (address-label node))) sprites))))
      (unless kind
        (refuse 'malformed-form form
                "A font has a sprite at least: every character of this one ~
                 is only room."))
      (let* ((label (make-label "FONT"))
             (numbered (mapcar (lambda (entry)
                                 (cons (character-number (car entry) form)
                                       (cdr entry)))
                               (reverse sprites)))
             (last (loop for (number) in numbered maximize number))
             (type (list :font (second kind) (third kind)))
             (width (if (= 16 (second kind)) 16 8)))
        (push (list* label (or advance width) last
                     (loop for number from 0 to last
                           for sprite = (cdr (assoc number numbered))
                           append (if sprite
                                      (list (list :high sprite)
                                            (list :low sprite))
                                      (list 0 0))))
              (program-data *program*))
        (setf (gethash label (program-fonts *program*))
              (mapcar #'car (reverse sprites)))
        (setf (gethash name (program-constants *program*))
              (lambda (form)
                (make-address :label label :type type :form form)))))))

(defun font-type-of (node)
  "The type of the font that NODE is, or NIL if it isn't known to be one."
  (let ((type (prune (node-type node))))
    (and (consp type) (eq (first type) :font) type)))

(defun refuse-no-font (node font)
  "Refuse NODE, which draws in FONT, which is no font."
  (refuse 'type-mismatch (node-form node)
          "What this is drawn in is ~A, and a font is wanted."
          (type-words (node-type font)) :found (prune (node-type font))))

(defun type-font (node font)
  "Refuse NODE, which draws in FONT, if that is known now to be something
other than a font."
  (let ((type (prune (node-type font))))
    (unless (or (font-type-of font)
                ;; What nothing is known of yet, or only that it may be NIL.
                (and (tvar-p type) (not (eq :int (tvar-kind type)))))
      (refuse-no-font node font))))

(defun known-font-type (node font)
  "The type of FONT, which NODE draws in and whose code is about to be
made. NODE is refused if FONT is no font, or if what kind of font it is
isn't known."
  (let ((type (prune (node-type font))))
    (cond ((font-type-of font))
          ((tvar-p type)
           (refuse 'not-constant (node-form node)
                   "What kind of font this is drawn in isn't known: it is ~
                    ~A. Say its type, as in (declare (type (font 5) name))."
                   (type-words type)))
          (t (refuse-no-font node font)))))

(defun gen-font-planes (type)
  "Select the planes that a font of TYPE is drawn in, as DRAW selects them
from a sprite's type. A program has a font of two planes only if it has a
sprite of two, and the DEFSPRITE of that says that the second plane is
drawn in."
  (when (program-planes-p *program*)
    (emit 'plane (if (= 2 (third type)) 3 1))))

(defun font-lookup (high low none)
  "The instructions that leave in V0:V1 the address of the sprite of the
character numbered as V0 says, in the font whose table is at HIGH:LOW,
two registers, after the two bytes it begins with. They go to NONE if
the font has no sprite for it. The number is no more than the font's
last."
  `(;; Its place in the table: two bytes for each number.
    (ld v1 v0)
    (shl v1 v1)
    (ld v0 vf)
    (add v1 ,low)
    (add v0 vf)
    (add v0 ,high)
    (call %point)
    (ld v1 [i])
    (ld vc v0)
    (or vc v1)
    (sne vc 0)
    (jp ,none)))

(defun draw-string-routine (rows)
  "The routine that draws a string in a font whose sprites have ROWS rows:
the font in V0:V1, the string in VD:VE, and where it starts in the two
bytes at the routine's own -AT. It leaves in V0 whether anything that was
lit was drawn over. How many rows there are is in the instruction that
draws, so there is a routine for each number of them that a program uses."
  (let* ((name (format nil "%DRAW-STRING-~D" rows))
         (saved (label "~A-SAVED" name))
         (at (label "~A-AT" name))
         (next (label "~A-NEXT" name))
         (loop (label "~A-LOOP" name))
         (done (label "~A-DONE" name)))
    (ensure-routine
     name 2 (list "%POINT" "%POINT-DE")
     `(,(label "~A" name)
       ;; V2 and V3 are where the next character goes, V4 how many are
       ;; left, V5 whether any was drawn over, V6:V7 the table, V8 how far
       ;; across each goes, and V9 the greatest number the font has.
       (ld i ,saved)
       (save v2 v9)
       (ld v6 v0)
       (ld v7 v1)
       (ld i ,at)
       (load v2 v3)
       (ld v5 0)
       ;; Nothing is drawn where there is NIL and no string, or no font.
       (ld vc vd)
       (or vc ve)
       (sne vc 0)
       (jp ,done)
       (ld vc v0)
       (or vc v1)
       (sne vc 0)
       (jp ,done)
       (call %point)
       (ld v1 [i])
       (ld v8 v0)
       (ld v9 v1)
       (ld vc 2)
       (add v7 vc)
       (add v6 vf)
       (call %point-de)
       (ld v0 [i])
       (ld v4 v0)
       ,loop
       (sne v4 0)
       (jp ,done)
       (ld vc 1)
       (add ve vc)
       (add vd vf)
       (call %point-de)
       (ld v0 [i])
       ;; A character past the last the font has is left out.
       (ld vc v9)
       (sub vc v0)
       (se vf 1)
       (jp ,next)
       ;; And so is one it has no sprite for.
       ,@(font-lookup 'v6 'v7 next)
       (call %point)
       (drw v2 v3 ,(if (= rows 16) 0 rows))
       (or v5 vf)
       ,next
       (add v2 v8)
       (add v4 255)
       (jp ,loop)
       ,done
       (ld v0 v5)
       (ld i ,saved)
       (load v2 v9)
       (ret)
       ,saved
       (bytes 0 0 0 0 0 0 0 0)
       ,at
       (bytes 0 0)))))

(defun draw-character-routine (rows)
  "The routine that draws one character in a font whose sprites have ROWS
rows: the font in V0:V1, where it goes in the two bytes at the routine's
own -AT, and the character in the byte at its -OF. It leaves in V0 whether
anything that was lit was drawn over."
  (let* ((name (format nil "%DRAW-CHARACTER-~D" rows))
         (at (label "~A-AT" name))
         (of (label "~A-OF" name))
         (none (label "~A-NONE" name)))
    (ensure-routine
     name 2 (list "%POINT")
     `(,(label "~A" name)
       ;; Nothing is drawn where there is NIL and no font.
       (ld vc v0)
       (or vc v1)
       (sne vc 0)
       (jp ,none)
       (ld vc v0)
       (ld vd v1)
       (call %point)
       (ld v1 [i])
       (ld ve v1)
       ;; The table, after the two bytes it begins with.
       (ld v0 2)
       (add vd v0)
       (add vc vf)
       (ld i ,of)
       (ld v0 [i])
       ;; Nor a character past the last the font has.
       (sub ve v0)
       (se vf 1)
       (jp ,none)
       ;; Nor one it has no sprite for.
       ,@(font-lookup 'vc 'vd none)
       (ld i ,at)
       (load vc vd)
       (call %point)
       (drw vc vd ,(if (= rows 16) 0 rows))
       (ld v0 vf)
       (ret)
       ,none
       (ld v0 0)
       (ret)
       ,at
       (bytes 0 0)
       ,of
       (bytes 0)))))

(defun font-characters (font)
  "The characters that FONT, a node, has, if which font it is is known now."
  (let ((table (constant-address font)))
    (and table (values (gethash table (program-fonts *program*))))))

(defun refuse-missing (node character &optional text)
  "Refuse NODE, which draws CHARACTER, of TEXT if it is of a string, in a
font that lacks it."
  (refuse 'missing-character (node-form node)
          "~:[The character ~*~S is drawn here~;~S has the character ~S~], ~
           and the font it is drawn in has none. Give the font one, as ~
           (~S sprite), or (~:*~S nil) if it is only room."
          text text character character))

(defun check-characters (node font string)
  "Refuse NODE, which draws STRING in FONT, if both are known now and the
font lacks a character of the string."
  (let ((text (known-string string))
        (has (font-characters font)))
    (when (and text has)
      (let ((missing (find-if-not (lambda (character) (member character has))
                                  text)))
        (when missing (refuse-missing node missing text))))))

(defun numbered-character (number)
  "The character that has NUMBER in this program."
  (if (< number 10)
      (char "0123456789" number)
      (maphash (lambda (character its)
                 (when (= its number)
                   (return-from numbered-character character)))
               (program-characters *program*))))

(defun check-character (node font character)
  "Refuse NODE, which draws CHARACTER in FONT, if both are known now and
the font lacks the character."
  (let ((has (font-characters font)))
    (multiple-value-bind (number known) (constant-value character)
      (when (and has known)
        (let ((written (numbered-character number)))
          (unless (member written has) (refuse-missing node written)))))))

(defun type-drawing (of)
  "The typer of a primitive that draws, in a font, something of the type OF
at a place."
  (lambda (node)
    (destructuring-bind (font thing x y) (primitive-arguments node)
      (type-font node font)
      (unify of (node-type thing) (node-form thing))
      (unify :u8 (node-type x) (node-form x))
      (unify :u8 (node-type y) (node-form y))
      (setf (node-type node) :boolean))))

(defun gen-place (name x y)
  "Put X and Y, which are simple, in the two bytes at the -AT of the
routine called NAME."
  (gen y)
  (emit 'ld (v +vc+) (v 0))
  (gen x)
  (emit 'ld (v 1) (v +vc+))
  (emit 'ld 'i (label "~A-AT" name))
  (emit 'ld '[i] (v 1)))

(define-primitive "%DRAW-STRING" (4)
  :typer (type-drawing :string)
  :generator (lambda (node)
               (destructuring-bind (font string x y) (primitive-arguments node)
                 (let ((type (known-font-type node font)))
                   (check-characters node font string)
                   (let ((name (draw-string-routine (second type))))
                     (gen-place name x y)
                     (gen string)
                     (emit 'ld (v +vd+) (v 0))
                     (emit 'ld (v +ve+) (v 1))
                     (gen font)
                     ;; Last, when all it is given is worked out: any of
                     ;; that may have drawn in other planes.
                     (gen-font-planes type)
                     (call-routine name)))))
  :hold-all-p t)

(define-primitive "%DRAW-CHARACTER" (4)
  :typer (type-drawing :character)
  :generator (lambda (node)
               (destructuring-bind (font character x y)
                   (primitive-arguments node)
                 (let ((type (known-font-type node font)))
                   (check-character node font character)
                   (let ((name (draw-character-routine (second type))))
                     (gen character)
                     (emit 'ld 'i (label "~A-OF" name))
                     (emit 'ld '[i] (v 0))
                     (gen-place name x y)
                     (gen font)
                     ;; Last, when all it is given is worked out: any of
                     ;; that may have drawn in other planes.
                     (gen-font-planes type)
                     (call-routine name)))))
  :hold-all-p t)

;;; DRAW-STRING and DRAW-CHARACTER are functions of the language, each of
;;; whose arguments is worked out once, in the order written, as the
;;; primitive that draws for it holds them.
(defun define-drawing (name primitive)
  "Make NAME the function of the language that PRIMITIVE draws for."
  (setf (gethash name *functions*) t
        (gethash name *macros*)
        (lambda (form)
          (with-parts (font thing x y) ((rest form) form)
            (stands-for (list primitive font thing x y) form)))))

(define-drawing "DRAW-STRING" '%draw-string)
(define-drawing "DRAW-CHARACTER" '%draw-character)
