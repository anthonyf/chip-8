;;;; What a program is refused with: the conditions, each a kind of
;;;; XO-LISP-ERROR, and REFUSE, which every refusal goes through.
(in-package #:xo-lisp)

;;; --- What a program is refused with -------------------------------------

(defvar *definition* nil
  "The name of the definition being compiled, for a refusal to carry.")

(defvar *place* nil
  "Where the definition being compiled was written, if that is known.")

(defvar *within* nil
  "The innermost form, of those that are lists, that is being looked at. A
refusal about a name alone carries it, so that the editor has a place to
go to: only a list can be found again in the file.")

(define-condition xo-lisp-error (error)
  ((form :initarg :form :initform nil :reader refusal-form)
   (definition :initarg :definition :initform nil :reader refusal-definition)
   (place :initarg :place :initform nil :reader refusal-place)
   (about :initarg :about :initform nil :reader refusal-about)
   (within :initarg :within :initform nil :reader refusal-within)
   ;; For a number refused for taking two bytes: the form that first had
   ;; it hold what a byte does not, which may be far from what is refused.
   (origin :initarg :origin :initform nil :reader refusal-origin)
   (message :initarg :message :initform "" :reader refusal-message))
  (:report (lambda (condition stream)
             (let ((*print-circle* t) (*print-pretty* nil))
               (format stream "~@[In ~A~]~@[, in ~A~]~:[~;: ~]~A~@[~%  ~S~]"
                       (refusal-definition condition)
                       (and (refusal-definition condition)
                            (first (refusal-place condition)))
                       (refusal-definition condition)
                       (refusal-message condition)
                       (refusal-form condition))))))

(defvar *refusal-keys* '(:about :origin)
  "The keywords that REFUSE takes for the slots of what it signals.")

(defmacro define-refusals (&body classes)
  "Each of CLASSES is (name documentation slot ...), a kind of XO-LISP-ERROR,
or ((name parent) documentation slot ...), a kind of PARENT. A slot is
(name reader), and REFUSE takes a keyword of its name."
  `(progn
     ,@(loop for (name-and-parent documentation . slots) in classes
             for (name parent) = (if (consp name-and-parent)
                                     name-and-parent
                                     (list name-and-parent 'xo-lisp-error))
             for keys = (loop for (slot) in slots
                              collect (intern (symbol-name slot) :keyword))
             collect `(define-condition ,name (,parent)
                        ,(loop for (slot reader) in slots
                               for key in keys
                               collect `(,slot :initarg ,key :initform nil
                                               :reader ,reader))
                        (:documentation ,documentation))
             collect `(setf *refusal-keys* (union *refusal-keys* ',keys)))))

(define-refusals
  (malformed-form "A form is not written as the language has it.")
  ((not-built malformed-form)
   "A form is of the design, and the compiler doesn't take it yet.")
  (unknown-name "A variable or function is not defined.")
  ((unknown-function unknown-name)
   "A function is not defined. In a file that is still being written it may
be, further on.")
  (type-mismatch "A value is not of the type wanted."
   (wanted mismatch-wanted) (found mismatch-found))
  (used-after-move "A variable is used after it was moved."
   (moved-at moved-at))
  (borrow-conflict "Something is changed, moved or freed while it is borrowed."
   (borrower conflict-borrower))
  (move-missing "An owned parameter is given a value without MOVE.")
  (borrow-outlives "A borrow would outlast what it borrows.")
  (changed-capture "A closure changes its own copy of a variable that is
used outside it afterwards.")
  (recursion "A function could be entered while it waits."
   (calls recursion-loop))
  (calls-too-deep "The longest chain of calls is more than the machine holds."
   (chain calls-chain))
  (not-constant "A number that goes into an instruction is not known when compiled.")
  (too-many "A limit of the design is passed."
   (limit too-many-limit) (count too-many-count))
  (too-big "The program, or a part kept together, doesn't fit.")
  (missing-character "A character is drawn in a font that lacks it.")
  (bad-assembly "The assembler refused what an ASM form came to."
   (cause bad-assembly-cause)))

(defvar *step* (make-symbol "SETQ")
  "The head of the SETQ that DOTIMES steps its variable with. It is a SETQ
like any other, but for what CHECK-CHANGED-CAPTURES makes of it. No name
that can be written is this symbol.")

(defvar *closure-number* (make-symbol "%CLOSURE-NUMBER")
  "The head of the form that reads which function a closure is, which only
the compiler writes. No name that can be written is this symbol.")

(defvar *left-out* (make-symbol "%LEFT-OUT")
  "The head of a form the compiler writes, (left-out fn before names form):
FORM, the value that a parameter of FN has when it is left out of a call.
It sees no variable of where the call is written but those called NAMES.
BEFORE names the parameters of FN before that one, which Common Lisp has
in scope there. No name that can be written is this symbol.")

(defvar *held* (make-symbol "HELD")
  "The head of a form the compiler writes, (held type form): FORM, whose
value has to be of TYPE. No name that can be written is this symbol.")

(defvar *stood-for* nil
  "While a program is compiled, a table from a form the compiler wrote in
place of one of the program's to the form it stands for.")

(defun conses-of (form)
  "A table of every cons of FORM: those of each list in it, at any depth."
  (let ((conses (make-hash-table :test #'eq)))
    (labels ((mark (list)
               (loop for tail = list then (rest tail)
                     while (and (consp tail) (not (gethash tail conses)))
                     do (setf (gethash tail conses) t)
                        (mark (first tail)))))
      (mark form))
    conses))

(defvar *made-in* nil
  "While a program is compiled, a table from a list inside a form the
compiler wrote to the form of the program that it was written for. It
says where what is refused is to be found, and not what it is: a message
shows such a list as it is. See STANDS-FOR.")

(defun stands-for (made written)
  "MADE, which the compiler wrote in place of WRITTEN: a refusal of MADE
shows WRITTEN, and is found where that is. A refusal of a list inside
MADE that the compiler wrote too is found there as well, though what is
said of it shows the list itself: it may be what is wrong. A list that
is WRITTEN or a part of it, put into MADE as it was, was written itself
and is found where it is; and one that is already found at a form goes
on being found there."
  (when *stood-for*
    (cond ((consp made)
           ;; The end of a list of WRITTEN may be put into MADE as well as
           ;; one of the forms in it: so every cons of it is looked for.
           (let ((given (conses-of written))
                 (seen (make-hash-table :test #'eq)))
             (labels ((along (list)
                        (loop for tail = list then (rest tail)
                              while (and (consp tail)
                                         (not (gethash tail given)))
                              do (when (consp (first tail))
                                   (note (first tail)))))
                      (note (list)
                        (unless (or (gethash list given) (gethash list seen))
                          (setf (gethash list seen) t)
                          (unless (or (nth-value 1 (gethash list *stood-for*))
                                      (nth-value 1 (gethash list *made-in*)))
                            (setf (gethash list *made-in*) written))
                          (along list))))
               (unless (gethash made given)
                 ;; MADE itself stands for WRITTEN whatever it stood for.
                 (setf (gethash made *stood-for*) written)
                 (when *made-in* (along made))))))
          ;; A name the compiler made up, for a variable of its own.
          ((and made (symbolp made) (null (symbol-package made)))
           (setf (gethash made *stood-for*) written))))
  made)

(defun own-copy (made written)
  "MADE, what a macro made of WRITTEN, with every list of it that is no
part of WRITTEN made anew. A macro gives back the same list each time
for what it writes the same each time, as a part of its form that
nothing is put into: and a list that is two forms of the program can
stand for only one of them. What a list stood for, or was to be found
at, its copy is too. MADE is small enough to follow: see SMALL-ENOUGH-P."
  (let ((given (conses-of written)))
    (labels ((copy (thing)
               (if (or (atom thing) (gethash thing given))
                   thing
                   (let* ((head (list (copy (first thing))))
                          (last head))
                     (dolist (table (list *stood-for* *made-in*))
                       (when table
                         (multiple-value-bind (stood found)
                             (gethash thing table)
                           (when found
                             (setf (gethash head table) stood)))))
                     (loop for tail = (rest thing) then (rest tail)
                           while (and (consp tail) (not (gethash tail given)))
                           do (let ((next (list (copy (first tail)))))
                                (setf (rest last) next
                                      last next))
                           ;; What it ends in: nothing, or the end of a
                           ;; list of WRITTEN, or what is no list.
                           finally (setf (rest last) tail))
                     head))))
      (copy made))))

(defparameter *deepest* 1000
  "How deep in lists a form may be, and how deep a form is converted. The
compiler follows a form by calling itself, and what is deeper than this
is refused by the count, before the stack it would take is wanted.")

(defun as-written (form &optional place-p)
  "FORM without what the compiler wrote into it to hold a value to a type,
or wrote in place of a part of it. If PLACE-P, a list inside what the
compiler wrote is the form of the program it was written for as well:
that is where it is to be found, and not what a message is to show."
  ;; A form that comes back to itself is left as it is where it does. A
  ;; list is gone along and not down, so that a long one takes no more of
  ;; the stack than a short one: only what is inside what is followed.
  ;; What is deeper in lists than the compiler follows is left as it is
  ;; too: the compiler makes such a form itself, of a sum of thousands,
  ;; and refuses it, and this is on the way to saying so.
  (let ((above (make-hash-table :test #'eq))
        (depth 0))
    (labels ((stood-for (form)
               ;; What FORM stands for, and whether it stands for
               ;; anything.
               (multiple-value-bind (stood found)
                   (if *stood-for* (gethash form *stood-for*) (values nil nil))
                 (cond (found (values stood t))
                       ((and place-p *made-in*) (gethash form *made-in*))
                       (t (values nil nil)))))
             (stood-for-p (form) (nth-value 1 (stood-for form)))
             (plain-p (form)
               ;; A cons that is only a cons: one more of a list.
               (and (consp form)
                    (not (gethash form above))
                    (not (eq (first form) *held*))
                    (not (eq (first form) *left-out*))
                    (not (stood-for-p form))))
             (written (form)
               (cond ((and *stood-for* form (symbolp form)
                           (null (symbol-package form))
                           (stood-for-p form))
                      (written (stood-for form)))
                     ((atom form) form)
                     ((gethash form above) form)
                     ((eq (first form) *held*) (written (third form)))
                     ((eq (first form) *left-out*) (written (fifth form)))
                     ((stood-for-p form)
                      (setf (gethash form above) t)
                      (prog1 (written (stood-for form))
                        (remhash form above)))
                     (t (along form))))
             (along (form)
               ;; Each cons of the list with its first as written, the last
               ;; first; then what the list ends in, which is NIL or is
               ;; not one more of it.
               (let ((done '()) (tail form))
                 (loop while (plain-p tail)
                       do (setf (gethash tail above) t)
                          (push (cons tail
                                      (if (> depth *deepest*)
                                          (car tail)
                                          (progn (incf depth)
                                                 (prog1 (written (car tail))
                                                   (decf depth)))))
                                done)
                          (setf tail (cdr tail)))
                 (let ((result (written tail)))
                   (loop for (cell . first) in done
                         do (remhash cell above)
                            (setf result
                                  (if (and (eq first (car cell)) (eq result (cdr cell)))
                                      cell
                                      (cons first result))))
                   result))))
      (written form))))

(defun small-enough-p (thing &optional (limit 30000))
  "Whether THING is made of no more than LIMIT conses, and none of them
more than *DEEPEST* lists deep. Each is counted with no table of those
met, so that one that holds itself, which is met without end, is not
small enough."
  (let ((left limit) (todo (list (cons 0 thing))))
    (loop while todo
          do (destructuring-bind (depth . each) (pop todo)
               (when (consp each)
                 (when (or (minusp (decf left)) (> depth *deepest*))
                   (return-from small-enough-p nil))
                 (push (cons depth (cdr each)) todo)
                 (push (cons (1+ depth) (car each)) todo))))
    t))

(defun refuse (class form control &rest arguments)
  "Refuse the program: signal CLASS about FORM. ARGUMENTS are for CONTROL,
and after them can come keywords for the slots of CLASS."
  ;; The keywords are the pairs at the end. One of them that the program
  ;; wrote, and that the message is to show, is no keyword of these: so
  ;; if the message is left short of what it shows, fewer pairs are taken.
  (let ((cut (length arguments)))
    (loop while (and (>= cut 2)
                     (member (nth (- cut 2) arguments) *refusal-keys*))
          do (decf cut 2))
    (loop
      (let ((message (handler-case
                         ;; A form that holds itself can be written out,
                         ;; and has an end.
                         ;; It is not broken over lines in the middle of
                         ;; a sentence.
                         (let ((*print-circle* t) (*print-pretty* nil))
                           (apply #'format nil control
                                  (mapcar #'as-written (subseq arguments 0 cut))))
                       (error () nil))))
        (when (or message (>= cut (length arguments)))
          (return
            (apply #'error class
                   :form (as-written form t)
                   :definition *definition* :place *place*
                   :within (as-written *within* t)
                   :message (or message control)
                   (subseq arguments cut))))
        (incf cut 2)))))

(defun not-built (form what)
  "Refuse FORM, which is of the design and not yet of the compiler. WHAT
names it and ends in is or are."
  (refuse 'not-built form "~A not built yet." what))

;;; --- Taking a form apart ------------------------------------------------

(defun refuse-parts (whole)
  (refuse 'malformed-form whole
          "~:[This~;~:*~A~] is not written with the parts it takes."
          (and (consp whole) (symbolp (first whole)) (first whole))))

(defmacro with-parts (lambda-list (parts whole) &body body)
  "Bind LAMBDA-LIST to PARTS as DESTRUCTURING-BIND does, for BODY. PARTS are
of WHOLE, a form of the program: if they are not what LAMBDA-LIST wants,
that is a mistake in the program, and WHOLE is refused. Only the taking
apart is watched: what goes wrong in BODY is BODY's own."
  (let ((declarations (loop while (and (consp (first body))
                                       (eq (first (first body)) 'declare))
                            collect (pop body))))
    `(funcall
      (handler-case (destructuring-bind ,lambda-list ,parts
                      ,@declarations
                      (lambda () ,@body))
        (xo-lisp-error (condition) (error condition))
        (error () (refuse-parts ,whole))))))

;;; --- What is too deep to follow ----------------------------------------
;;;
;;; The compiler follows a call into what is called by calling itself, in
;;; two places: where it converts what a function comes to, and where it
;;; checks what is owned, which looks at a function where it is first
;;; reached and so can't take them in another order. Each counts how deep
;;; it is, and past its limit the program is refused by the count, before
;;; the stack it would take is wanted. The rest of the program is not
;;; looked at then: it would be refused for the same, over and over.

(defparameter *longest-chain* 1000
  "How many functions, each calling the next, are converted one inside
another.")

(defvar *chain* 0 "How many functions are being converted, one inside another.")

(defparameter *deepest-followed* 3000
  "How deep the check of what is owned goes: one for each form inside
another, and three more for each function inside another, which takes
that much more of the stack. The form that takes the most of the stack, a
call that is an argument of another, takes some 350 bytes for each: so
this many come to about half of a stack of 2 MB.")

(defvar *followed* 0 "How deep the check of what is owned is.")

(defvar *gave-up* nil
  "True once a program is refused for being too deep to follow, while it
is compiled.")

(defun give-up (control &rest arguments)
  "Refuse the program as too deep to follow, and have no more of it looked
at."
  (setf *gave-up* t)
  (apply #'refuse 'too-many nil control arguments))

(defun check-chain (name)
  "Refuse the program if the function named NAME, about to be converted,
is at the end of a chain of calls that is too long."
  (when (> *chain* *longest-chain*)
    (give-up "A chain of more than ~D functions, each calling the next, ~
              comes to ~A: that is a longer chain of calls than the ~
              compiler follows. The rest of the program is not looked at."
             *longest-chain* name)))

(defun check-followed (name)
  "Refuse the program if the check of what is owned, now in the function
named NAME, is too deep."
  (when (> *followed* *deepest-followed*)
    (give-up "What is owned is followed through forms and calls, one ~
              inside another, more than ~D deep by ~A: a chain of calls ~
              this long, with what each is nested in, is more than the ~
              compiler follows. The rest of the program is not looked at."
             *deepest-followed* name)))
