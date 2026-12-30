;;;; Types. Every value's type is known when the program is compiled, and
;;;; most are worked out, not written: a type not yet known is a TVAR, and
;;;; UNIFY makes two types the same or refuses the program.
;;;;
;;;; A type is one of
;;;;   :U8 :S8 :U16 :S16        the four integers
;;;;   :BOOLEAN                 T or NIL, in a byte
;;;;   :CHARACTER               a character, as its number in the program
;;;;   :STRING                  the address of a string's bytes in the ROM;
;;;;                            NIL when there is none
;;;;   :VOID                    no value at all
;;;;   (:LIST element)          NIL or a cons whose car is ELEMENT
;;;;   (:STRUCT name)           a structure, by pointer; NIL when there is none
;;;;   (:ARRAY element size)    an array, by pointer
;;;;   (:SPRITE rows planes)    the address of a sprite's bytes
;;;;   (:FONT rows planes)      the address of a font's table, whose sprites
;;;;                            are all (:SPRITE rows planes)
;;;;   (:SOUND pitch)           the address of a sound's bytes
;;;;   (:FUNCTION (argument ...) result width)
;;;;   a TVAR
;;;;
;;;; The WIDTH of a function's type is not written. A function kept as a
;;;; value is a byte, unless it is a closure, which is a pointer to a block.
;;;; So a place that holds a function is narrow or wide, and the width says
;;;; which: a TVAR of the kind :WIDTH, which turns out to be :WIDE if a
;;;; closure can come to the place, and is narrow if it never does. Two
;;;; places that one value can be in have the same width, as they have the
;;;; same type. A type the compiler makes only to compare with has none.
(in-package #:xo-lisp)

(defvar *library-code* nil
  "Whether the form being converted came with the language. It goes with
the form and not with where it is converted: a LAMBDA of the program is
put in place in a function of the library, and a value for a parameter
left out is converted where the call is, and each is the program's all
the same. So it is set where a function's own forms begin, kept with a
function that is given on, as what is in scope there is, and asked of a
LAMBDA itself where one is come to. See CAPTURE and LAMBDA-LIBRARY-P.")

(defstruct (tvar (:constructor %make-tvar))
  link        ; what it has turned out to be, another type
  kind        ; NIL: anything. :INT: some integer. :NIL: the constant NIL.
              ; :GIVES: what a function that is kept as a value gives back.
              ; :WIDTH: how wide a place that holds a function is.
  (low 0)     ; for :INT, the least and the greatest it has to hold
  (high 0)
  wide-at     ; for :INT, the form of the program that first had it hold
              ; what a byte does not: see WIDE-ORIGIN
  gives)      ; for :GIVES, what each function it may be gives back itself

(defun make-tvar () (%make-tvar))
(defun make-integer-tvar (&optional (low 0) (high low))
  (%make-tvar :kind :int :low low :high high))
(defun make-nil-tvar () (%make-tvar :kind :nil))
(defun make-width () (%make-tvar :kind :width))

;;; What a function gives back, where it is kept as a value, is one of two
;;; things: what the function gives back, or nothing, if it is kept where a
;;; function that gives nothing is wanted. Its value is then never looked
;;; at. Which of the two is settled by where the function is first put.
(defun make-gives-tvar (gives) (%make-tvar :kind :gives :gives (list gives)))
(defun gives-tvar-p (type) (and (tvar-p type) (eq (tvar-kind type) :gives)))

(defun settle-gives (type form)
  "Whatever function in TYPE could yet be kept as one that gives nothing is
one that gives what it gives, from here on: a function that is called, and
any that it takes or gives back. If one may be one of several functions,
they have to give the same."
  (let ((type (prune type)))
    (cond ((gives-tvar-p type)
           (dolist (other (rest (tvar-gives type)))
             (unify (first (tvar-gives type)) other form))
           (setf (tvar-link type) (first (tvar-gives type)))
           (settle-gives type form))
          ((consp type)
           (case (first type)
             ((:list :array) (settle-gives (second type) form))
             (:function
              (dolist (each (second type)) (settle-gives each form))
              (settle-gives (third type) form)))))))

(defun prune (type)
  "TYPE, or what it has turned out to be."
  (loop while (and (tvar-p type) (tvar-link type))
        do (setf type (tvar-link type)))
  type)

(defparameter *integers*
  ;; type, bytes, least, greatest, how Common Lisp writes it
  '((:u8 1 0 255 (unsigned-byte 8))
    (:s8 1 -128 127 (signed-byte 8))
    (:u16 2 0 65535 (unsigned-byte 16))
    (:s16 2 -32768 32767 (signed-byte 16))))

(defun number-type-p (type)
  "Whether TYPE is of a number, settled or not."
  (let ((type (prune type)))
    (if (tvar-p type)
        (eq :int (tvar-kind type))
        (and (assoc type *integers*) t))))

(defun nil-type-p (type)
  "Whether TYPE is that of NIL, and nothing more is known of it."
  (let ((type (prune type)))
    (and (tvar-p type) (eq :nil (tvar-kind type)))))

;;; (:MAYBE number) is a number or NIL: a byte that is 1 for a number and
;;; 0 for NIL, and then the number. A type is one only where it is
;;; declared, until the whole program has been converted: see "A number
;;; or NIL" in convert.lisp.
(defun maybe-type-p (type)
  (let ((type (prune type))) (and (consp type) (eq (first type) :maybe))))

(defun wide-type-p (type)
  "Whether TYPE is of a function in a wide place: a pointer to a closure."
  (let ((type (prune type)))
    (and (consp type) (eq (first type) :function)
         (eq (prune (fourth type)) :wide))))

(defun make-wide (type)
  "Make TYPE, of a function, that of a function in a wide place."
  (let ((width (prune (fourth type))))
    (when (tvar-p width) (setf (tvar-link width) :wide))))

(defun unify-widths (a b)
  "Make A and B, types of functions, as wide as each other. One that has
no width was made to compare with, and is as wide as whatever it meets."
  (let ((mine (prune (fourth a))) (theirs (prune (fourth b))))
    (cond ((or (null mine) (null theirs) (eq mine theirs)))
          ((tvar-p mine) (setf (tvar-link mine) theirs))
          ((tvar-p theirs) (setf (tvar-link theirs) mine)))))

(defun with-own-widths (type)
  "TYPE, with a width of its own for each function in it. What is declared
of several variables at once says they are of one type, and not that they
are as wide as each other: only a value that goes from one to the other
says that."
  (let ((pruned (prune type)))
    (if (consp pruned)
        (case (first pruned)
          (:function (list :function (mapcar #'with-own-widths (second pruned))
                           (with-own-widths (third pruned)) (make-width)))
          (:list (list :list (with-own-widths (second pruned))))
          (:array (list :array (with-own-widths (second pruned))
                        (third pruned)))
          (t type))
        type)))

(defun same-type-p (a b)
  "Whether A and B, types with nothing unknown in them, are the same but
for how wide the functions in them are."
  (cond ((not (and (consp a) (consp b))) (equal a b))
        ((and (eq (first a) :function) (eq (first b) :function))
         (and (= (length (second a)) (length (second b)))
              (every #'same-type-p (second a) (second b))
              (same-type-p (third a) (third b))))
        (t (and (same-type-p (car a) (car b))
                (same-type-p (cdr a) (cdr b))))))

(defun integer-type-p (type) (and (assoc (prune type) *integers*) t))
(defun signed-type-p (type) (and (member (prune type) '(:s8 :s16)) t))

(defun never-nil-type-p (type)
  "Whether a value of TYPE is never NIL, and so is always true, whatever
its bytes are: a number, or a character, which may be numbered nought."
  (or (integer-type-p type) (eq :character (prune type))))

(defun resolve (type)
  "TYPE with nothing unknown left in it. What was never settled becomes the
least that will do: a byte for a number, a boolean for NIL. How wide a
function is, is not settled by asking: it is written :WIDE if it is known
to be, and left out if not, which is right once the whole program has been
looked at."
  (let ((type (prune type)))
    (cond ((tvar-p type)
           (setf (tvar-link type)
                 (ecase (tvar-kind type)
                   ((nil) :u8)
                   (:nil :boolean)
                   (:gives (resolve (first (tvar-gives type))))
                   (:int (let ((low (tvar-low type)) (high (tvar-high type)))
                           (or (loop for (name nil least greatest) in *integers*
                                     when (<= least low high greatest)
                                       return name)
                               :s16))))))
          ((consp type)
           (case (first type)
             (:list (list :list (resolve (second type))))
             (:maybe (list :maybe (resolve (second type))))
             (:array (list :array (resolve (second type)) (third type)))
             (:function (list* :function (mapcar #'resolve (second type))
                               (resolve (third type))
                               (and (wide-type-p type) '(:wide))))
             (t type)))
          (t type))))

(defun type-size (type)
  "How many bytes a value of TYPE takes: 0, 1 or 2."
  (let ((type (resolve type)))
    (cond ((eq type :void) 0)
          ((member type '(:u8 :s8 :boolean :character)) 1)
          ;; A function kept as a value is a number that says which, or
          ;; a pointer to a closure.
          ((and (consp type) (eq (first type) :function))
           (if (fourth type) 2 1))
          (t 2))))

(defun settled-type (type &optional as-given-p)
  "TYPE with nothing unknown in it, or NIL if some of it is not known yet.
Nothing is settled by asking. If AS-GIVEN-P, a kept function that could
yet be kept as one that gives nothing counts as giving what it gives."
  (let ((type (prune type)))
    (cond ((and as-given-p (gives-tvar-p type))
           (settled-type (first (tvar-gives type)) t))
          ((tvar-p type) nil)
          ((atom type) type)
          (t (ecase (first type)
               ((:struct :sprite :font) type)
               (:list (let ((of (settled-type (second type) as-given-p)))
                        (and of (list :list of))))
               (:maybe (let ((of (settled-type (second type) as-given-p)))
                         (and of (list :maybe of))))
               (:array (let ((of (settled-type (second type) as-given-p)))
                         (and of (list :array of (third type)))))
               (:function
                (let ((takes (mapcar (lambda (each) (settled-type each as-given-p))
                                     (second type)))
                      (gives (settled-type (third type) as-given-p)))
                  ;; How wide it is goes with it, known or not.
                  (and (every #'identity takes) gives
                       (list* :function takes gives (cdddr type))))))))))

(defun pointer-type-p (type)
  (let ((type (prune type)))
    (and (consp type) (member (first type) '(:list :struct :array)) t)))

(defun type-words (type)
  "TYPE as the language writes it, for a message."
  (let ((type (prune type)))
    (cond ((tvar-p type)
           (ecase (tvar-kind type)
             ((nil) "a type not yet known")
             (:nil "NIL")
             (:gives (type-words (first (tvar-gives type))))
             (:int (if (= (tvar-low type) (tvar-high type) 0)
                       "an integer"
                       (format nil "an integer that holds ~D~@[ to ~D~]"
                               (tvar-low type)
                               (and (/= (tvar-low type) (tvar-high type))
                                    (tvar-high type)))))))
          ((assoc type *integers*)
           (format nil "~(~S~)" (fifth (assoc type *integers*))))
          ((eq type :boolean) "boolean")
          ((eq type :void) "no value")
          ((eq type :character) "character")
          ((eq type :string) "string")
          (t (ecase (first type)
               (:list (format nil "(list ~A)" (type-words (second type))))
               (:maybe (format nil "~A or NIL" (type-words (second type))))
               (:struct (format nil "~(~A~)" (second type)))
               (:array (format nil "(array ~A (~D))"
                               (type-words (second type)) (third type)))
               ((:sprite :font)
                (format nil "(~(~A~) ~D~@[ ~D~])" (first type) (second type)
                        (and (/= 1 (third type)) (third type))))
               (:function (format nil "(function (~{~A~^ ~}) ~A)"
                                  (mapcar #'type-words (second type))
                                  (type-words (third type)))))))))

(defun type-clash (form wanted found)
  (flet ((list-p (type) (and (consp type) (eq (first type) :list)))
         (character-p (type) (eq :character (prune type))))
    (cond ((and (maybe-type-p found) (number-type-p wanted))
           (refuse 'type-mismatch form
                   "This is ~A, and a number is wanted: it may be NIL here. ~
                    Test it first, as in (when x ...) or (if x ... ...), and ~
                    use it where it has been found not to be NIL."
                   (type-words found)
                   :wanted wanted :found found))
          ((or (and (nil-type-p found) (character-p wanted))
               (and (nil-type-p wanted) (character-p found)))
           (refuse 'type-mismatch form
                   "This is ~A, and ~A is wanted. A character or NIL is not ~
                    held yet: where there may be none, say so apart, as ~
                    with a variable that is true or false beside it."
                   (type-words found) (type-words wanted)
                   :wanted wanted :found found))
          ;; LENGTH of what is not known to be a string, where it is
          ;; written, is LENGTH of a list: that may be how a string came
          ;; to be where a list is wanted.
          ((or (and (eq found :string) (list-p wanted))
               (and (eq wanted :string) (list-p found)))
           (refuse 'type-mismatch form
                   "This is ~A, and ~A is wanted. A string is no list of ~
                    its characters. If this is LENGTH of a string, say ~
                    that it is one: (length (the string ...)), or ~
                    (declare (type string name)) where it is named."
                   (type-words found) (type-words wanted)
                   :wanted wanted :found found))
          (t (refuse 'type-mismatch form "This is ~A, and ~A is wanted."
                     (type-words found) (type-words wanted)
                     :wanted wanted :found found)))))

(defun within-type-p (variable type)
  "Whether VARIABLE, a type not yet known, is part of TYPE."
  (let ((type (prune type)))
    (cond ((eq type variable) t)
          ;; What a kept function gives back may come to be what the
          ;; function itself gives.
          ((gives-tvar-p type)
           (some (lambda (each) (within-type-p variable each)) (tvar-gives type)))
          ((atom type) nil)
          (t (case (first type)
               ((:list :array) (within-type-p variable (second type)))
               (:function (or (some (lambda (each) (within-type-p variable each))
                                    (second type))
                              (within-type-p variable (third type)))))))))

(defun check-not-within (variable type form)
  "Refuse a type that would have itself as a part: a list of itself, or a
function that takes or gives a function of its own type. It has no end."
  (when (within-type-p variable type)
    (refuse 'type-mismatch form
            "The type of this would have itself as a part, with no end to ~
             it: something is a list of what it is itself, or a function ~
             takes or gives back a function of its own type.")))

(defun unify (wanted found form)
  "Make WANTED and FOUND one type, or refuse the program at FORM."
  (let ((a (prune wanted)) (b (prune found)))
    (cond ((eq a b))
          ((gives-tvar-p a) (bind-gives a b form nil))
          ((gives-tvar-p b) (bind-gives b a form t))
          ((tvar-p a) (check-not-within a b form) (bind-tvar a b form wanted found))
          ((tvar-p b) (check-not-within b a form) (bind-tvar b a form wanted found))
          ((and (consp a) (consp b) (eq (first a) (first b)))
           (ecase (first a)
             ((:list :maybe) (unify (second a) (second b) form))
             (:struct (unless (eq (second a) (second b)) (type-clash form a b)))
             (:array (unless (eql (third a) (third b)) (type-clash form a b))
              (unify (second a) (second b) form))
             ((:sprite :font)
              (unless (equal a b) (type-clash form a b)))
             (:function
              (unless (= (length (second a)) (length (second b)))
                (type-clash form a b))
              (mapc (lambda (x y) (unify x y form)) (second a) (second b))
              (unify (third a) (third b) form)
              (unify-widths a b))))
          (t (type-clash form a b)))))

(defun bind-gives (variable type form found-p)
  "VARIABLE, what a function kept as a value gives back, meets TYPE.
FOUND-P is whether VARIABLE is what was found, and TYPE what is wanted."
  (cond ((eq type :void) (setf (tvar-link variable) :void))
        ;; One or another of two functions: both give nothing, or both
        ;; what is wanted of them, when that is known.
        ((gives-tvar-p type)
         ;; Neither may be part of what the other comes to give.
         (dolist (gives (tvar-gives variable)) (check-not-within type gives form))
         (dolist (gives (tvar-gives type)) (check-not-within variable gives form))
         (setf (tvar-gives type) (append (tvar-gives type) (tvar-gives variable))
               (tvar-link variable) type))
        ((and (tvar-p type) (null (tvar-kind type)))
         (dolist (gives (tvar-gives variable))
           (check-not-within type gives form))
         (setf (tvar-link type) variable))
        (t (dolist (gives (tvar-gives variable))
             (if found-p (unify type gives form) (unify gives type form)))
           (setf (tvar-link variable) (first (tvar-gives variable))))))

;;; A number that takes two bytes is refused in some places where one of
;;; a byte is not: where it may be NIL instead, and where an ASM has it
;;; stand for a register. The place that is refused is often not where
;;; the mistake is. A variable is as wide as the widest number it is ever
;;; given, so one number written too big, anywhere, makes two bytes of
;;; every number that meets it. So each number not yet settled keeps the
;;; form of the program that first had it hold what a byte does not, and
;;; what refuses it can say where that was.
(defun byte-holds-p (low high)
  "Whether a number of 8 bits holds everything from LOW to HIGH."
  (or (<= 0 low high 255) (<= -128 low high 127)))

(defstruct defined-in
  "Where a number came to take two bytes, where that is no list of the
program that can be found again: the definition called NAME, at PLACE."
  name place)

(defun note-wide (variable form)
  "Keep where VARIABLE, a number not yet settled, first held what a byte
does not, if it does now and nothing is kept for it: FORM, or the list
it is in if it is a number or a name, which can't be found again, or the
definition it is in if it is in no list, as what a DEFVAR begins as. If
none of those can be told, or the form came with the language and is not
the program's to change, that it is not known is kept: so that no form
met later is taken for it."
  (when (and (not (tvar-wide-at variable))
             (not (byte-holds-p (tvar-low variable) (tvar-high variable))))
    (setf (tvar-wide-at variable)
          (cond (*library-code* :unknown)
                ((consp form) form)
                ((consp *within*) *within*)
                (*definition*
                 (make-defined-in :name *definition* :place *place*))
                (t :unknown)))))

(defun known-origin (variable)
  "Where VARIABLE came to take two bytes, if that is kept and known."
  (let ((at (tvar-wide-at variable)))
    (and (not (eq at :unknown)) at)))

(defun wide-origin (type)
  "Where TYPE, of a number, first came to take two bytes, if that was
kept: a form of the program, or a DEFINED-IN. See NOTE-WIDE."
  (loop while (tvar-p type)
        do (when (known-origin type) (return (known-origin type)))
           (setf type (tvar-link type))))

(defun said-of-origin (origin)
  "What a refusal of a number that takes two bytes goes on to say of
ORIGIN, where it first did, or NIL if there is none: a form as it was
written, or a DEFINED-IN. A long form is shown in short: it is there to
be found by."
  (and origin
       (let ((*print-length* 4) (*print-level* 3)
             (*print-circle* t) (*print-pretty* nil))
         (format nil ": ~:[~S~;the definition of ~A~] is where it first ~
                      holds more than a byte does"
                 (defined-in-p origin)
                 (if (defined-in-p origin) (defined-in-name origin) origin)))))

(defun bind-tvar (variable type form wanted found)
  "VARIABLE, which is not yet settled, turns out to be TYPE."
  ;; A number that takes two bytes as it is, such as one written out, is
  ;; first met here.
  (dolist (each (list variable type))
    (when (and (tvar-p each) (eq :int (tvar-kind each)))
      (note-wide each form)))
  (flet ((fail () (type-clash form wanted found)))
    (ecase (tvar-kind variable)
      ((nil))
      (:int
       (cond ((tvar-p type)
              (ecase (tvar-kind type)
                ((nil) (setf (tvar-kind type) :int
                             (tvar-low type) (tvar-low variable)
                             (tvar-high type) (tvar-high variable)
                             (tvar-wide-at type) (tvar-wide-at variable))
                 (note-wide type form))
                (:nil (fail))
                (:int (setf (tvar-low type) (min (tvar-low type) (tvar-low variable))
                            (tvar-high type) (max (tvar-high type) (tvar-high variable)))
                 ;; Where either came to take two bytes is where what
                 ;; they are together did, if that is known of one.
                 (unless (known-origin type)
                   (when (tvar-wide-at variable)
                     (setf (tvar-wide-at type) (tvar-wide-at variable))))
                 (note-wide type form)
                 ;; One less than nought and one past what 16 bits with
                 ;; a sign hold, or one that is written and one past 65535
                 ;; that was worked out: no type holds both.
                 (unless (loop for (nil nil least greatest) in *integers*
                               thereis (<= least (tvar-low type)
                                           (tvar-high type) greatest))
                   (refuse 'type-mismatch form
                           "No type of number holds both ~D and ~D: a number ~
                            of 16 bits is from 0 to 65535, or from -32768 to ~
                            32767."
                           (tvar-low type) (tvar-high type))))))
             ((assoc type *integers*)
              (destructuring-bind (least greatest &rest more)
                  (cddr (assoc type *integers*))
                (declare (ignore more))
                (unless (<= least (tvar-low variable) (tvar-high variable) greatest)
                  (fail))))
             (t (fail))))
      (:nil
       (cond ((tvar-p type)
              ;; NIL is no number, whichever of the two is met first.
              (when (eq :int (tvar-kind type)) (fail))
              (when (null (tvar-kind type)) (setf (tvar-kind type) :nil)))
             ;; NIL is false, and nothing; and a string is a pointer, of
             ;; which NIL is the one of nought.
             ((member type '(:boolean :void :string)))
             ((and (consp type)
                   (member (first type) '(:list :struct :function :maybe))))
             (t (fail)))))
    (setf (tvar-link variable) type)))
