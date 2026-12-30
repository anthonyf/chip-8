;;;; The whole compiler: a list of forms goes in, and the bytes of a ROM
;;;; come out.
(in-package #:xo-lisp)

(defvar *library* '() "The definitions that come with the language.")

(defstruct compiled
  bytes            ; the ROM, as chip8:load-rom takes it
  assembly         ; the assembler forms it was made from, without the
                   ; labels that only say where a form's code begins
  labels           ; (label . address), in order, without those labels
  functions        ; (name . address), for the map
  variables        ; (name . address) of each global variable
  result           ; the type of what the function called last gives back
  sources)         ; (address place . forms), in order: where the code of
                   ; other forms begins, those forms, the innermost first,
                   ; and where what they are in was written. See
                   ; NOTE-SOURCE.

(defvar *collecting* nil
  "True while refusals are gathered, one for each definition, and not
signalled.")
(defvar *refusals* '() "The refusals gathered, last first.")
(defvar *places* nil "form -> where it was written, for those that are known.")

(defun call-guarded (function)
  (if *collecting*
      (handler-case (funcall function)
        (xo-lisp-error (condition)
          (push condition *refusals*)
          ;; Too much put in place is counted over the whole program, and
          ;; the rest of the program is not looked at: it would be
          ;; refused for the same. So with what is too deep to follow.
          (when (or (too-much-expanded-p) *gave-up*) (throw 'stop-compiling nil))
          nil))
      (funcall function)))

(defmacro guarded (&body body)
  "Do BODY. A refusal in it is signalled, or, while refusals are gathered,
kept, and NIL is the value."
  `(call-guarded (lambda () ,@body)))

;;; --- Definitions --------------------------------------------------------

(defvar *pending-inline* '() "Names declaimed inline before they are defined.")
(defvar *global-inits* '()
  "What the program does when it starts, last first: (VAR form number place)
for each global variable, which is given what FORM comes to, and (NIL form
number place) for each form written outside a function that defines
nothing, which is only done.")
(defvar *main* nil
  "The name of the function that the program is to call after everything
written outside a function is done, if whoever compiles it said one. A
program says so itself, with a call at its end.")

(defvar *calls-p* nil
  "Whether something is written outside a function that is no definition,
though it be refused there and never done: a BUILD-ROM, which is a call,
a macro that can't take what it is given, or what is no form at all.")

(defun find-main (name &key exactly)
  "The function of the program's that is called NAME, a string: the one
of just that name, or else, unless EXACTLY, one whose name differs only
in which letters are capitals, as \"main\" is MAIN."
  (flet ((named (test)
           (find-if (lambda (fn)
                      (and (symbolp (fn-name fn))
                           (not (fn-library-p fn))
                           (funcall test name (symbol-name (fn-name fn)))))
                    (program-function-order *program*))))
    (or (named #'string=)
        (and (not exactly) (named #'string-equal)))))

(defvar +rom-call+ (make-symbol "ROM-CALL")
  "What begins, among what the program does when it starts, the call that
a BUILD-ROM is: (this name form), NAME being that of the function and FORM
the BUILD-ROM.")

(defun rom-call-form (form)
  "FORM, which the program does when it starts, or the call that it
stands for if it is what a BUILD-ROM left there."
  (if (and (consp form) (eq +rom-call+ (first form)))
      (destructuring-bind (name written) (rest form)
        (let ((fn (find-main name)))
          (unless fn
            (refuse 'unknown-name written
                    "There is no function ~A for BUILD-ROM to call." name))
          (list (fn-name fn))))
      form))

(defun rom-function-name (given)
  "The name of the function a BUILD-ROM is to call, as a string, where
GIVEN is what is written for it: a string, or a quoted name. NIL if it is
neither, since nothing here works out what a form comes to."
  (cond ((stringp given) given)
        ((and (quoted-p given) (second given) (symbolp (second given)))
         (symbol-name (second given)))))

(defparameter *not-a-rom-function*
  "BUILD-ROM takes the name of the function to call as a string or a ~
   quoted name, and ~S is neither."
  "What is said of a BUILD-ROM whose function is written as something
else, which is the one thing the message is given.")

(defvar *written* 0
  "How many forms outside a function have been gone through: the number of
the one that is being.")

(defun note-order (number)
  "Whatever the program has defined that has no number yet was defined by
the form of NUMBER, or by the library if that is nought. A name defined
again stands for something new, which has the number of the later form."
  (dolist (table (list (program-functions *program*) (program-macros *program*)
                       (program-globals *program*) (program-constants *program*)
                       (program-structs *program*)))
    (maphash (lambda (name thing)
               (declare (ignore name))
               (unless (nth-value 1 (gethash thing *order*))
                 (setf (gethash thing *order*) number)))
             table)))

(defun define-all (forms &key library)
  (dolist (form forms)
    (guarded
      (let ((*place* (or (and *places* (gethash form *places*)) *place*)))
        (unless library (incf *written*))
        (define-toplevel form library)))))

(defun not-a-form (form)
  ;; It was meant for something, so the program is not one of definitions
  ;; alone.
  (setf *calls-p* t)
  (refuse 'malformed-form form
          "This is not a definition, nor a form that does anything: a form ~
           is a list that begins with a name, or with a LAMBDA to call."))

(defun define-toplevel (form library-p)
  "Take in FORM, which is written outside a function. One that defines
nothing is a form like any in a function, and is done when the program
starts, in its turn among the global variables and the other such forms."
  (when (and (consp form) (not (proper-list-p form)))
    ;; It was meant for something, as what is no form is.
    (setf *calls-p* t)
    (refuse 'malformed-form form "A form has to be a list that ends."))
  (unless (and (consp form) (or (symbolp (first form)) (consp (first form))))
    (not-a-form form))
  (let ((head (first form))
        (*definition* nil))
    (cond
      ;; A LAMBDA called where it is written, or what is refused as no
      ;; function when the form is converted.
      ((consp head) (push (list nil form *written* *place*) *global-inits*))
      ;; A function of the program's comes before a macro of the name, as
      ;; it does in a form inside a function.
      ((and (gethash head (program-macros *program*))
            (not (gethash head (program-functions *program*))))
       (let ((*expansions* (1+ *expansions*))
             (expansion nil)
             (expanded-p nil))
         ;; One that is refused was still written to do something, so the
         ;; program is not one of definitions alone.
         (unwind-protect
              (setf expansion (expand (gethash head (program-macros *program*))
                                      form)
                    expanded-p t)
           (unless expanded-p (setf *calls-p* t)))
         (unless (consp expansion)
           (setf *calls-p* t)
           (refuse 'malformed-form form
                   "The macro ~A comes to ~S here, which is no form that ~
                    does anything outside a function."
                   head expansion))
         (define-toplevel expansion library-p)))
      ((named-p head "PROGN") (define-all (rest form) :library library-p))
      ;; A function of the program's with the name of one of the words
      ;; below is called like any other.
      ((and (not library-p)
            (named-p head "IN-PACKAGE" "DEFPROGRAM" "BUILD-ROM")
            (gethash head (program-functions *program*)))
       (push (list nil form *written* *place*) *global-inits*))
      ;; What a file has for the editor's sake.
      ((named-p head "IN-PACKAGE" "DEFPROGRAM"))
      ;; In a file that Lisp compiles, a call written outside a function
      ;; is Lisp's to do, so there BUILD-ROM is what calls the function
      ;; the program is to do last, MAIN unless it says another. Read as
      ;; text, it is that call, where it is written.
      ((named-p head "BUILD-ROM")
       (setf *calls-p* t)
       (when (cdddr form)
         (refuse 'malformed-form form
                 "BUILD-ROM takes where the ROM goes and the name of the ~
                  function to call, and is given ~D things."
                 (length (rest form))))
       (let* ((given (if (cddr form) (third form) "MAIN"))
              (name (or (rom-function-name given)
                        (refuse 'malformed-form form *not-a-rom-function*
                                given))))
         ;; Where whoever compiles the program has named the function to
         ;; call last, this names it for Lisp alone.
         ;; Which function has the name is seen when all of them are
         ;; defined: one that is defined further on is said to be that.
         (unless *main*
           (push (list nil (list +rom-call+ name form) *written* *place*)
                 *global-inits*))))
      ((definer head)
       ;; What it defined before it was refused, if it was, is its own.
       (unwind-protect (define-with (definer head) form library-p)
         (unless library-p (note-order *written*))))
      (t (push (list nil form *written* *place*) *global-inits*)))))

(defun compile-own (lambda-form form)
  "The function that LAMBDA-FORM is, which is Common Lisp that the program
wrote, in the DEFMACRO or DEFTYPE that is FORM. What can't be read as
Common Lisp is refused, and not left to stop the compiler."
  (handler-case (handler-bind ((warning #'muffle-warning))
                  (let ((*error-output* (make-broadcast-stream)))
                    (compile nil lambda-form)))
    (error (condition)
      (refuse 'malformed-form form
              "This ~A can't be read as the Common Lisp it is written in: ~A"
              (first form) condition))))

(define-definer "DEFUN" (form library-p)
  (define-function form library-p))

(define-definer ("DEFMACRO" :least 2 :named-p t) (form library-p)
  (with-parts (name lambda-list &rest body) ((rest form) form)
    (unless library-p (check-function-name name form))
    ;; In Common Lisp the name would be the macro from here on, and here
    ;; a function of the program's comes before a macro.
    (let ((fn (gethash name (program-functions *program*))))
      (when (and fn (not library-p) (not (fn-library-p fn)))
        (refuse 'malformed-form form
                "~A is defined twice: it is a function already, and can't ~
                 be made a macro as well."
                name :about name)))
    ;; It is no longer what a DEFSTRUCT made, if it was.
    (remhash name (program-readers *program*))
    (setf (gethash name (program-macros *program*))
          (let ((whole (gensym "FORM")))
            (compile-own `(lambda (,whole)
                            (destructuring-bind ,lambda-list (rest ,whole)
                              ,@body))
                         form)))))

(defun define-variable (form)
  (with-parts (name &optional init documentation) ((rest form) form)
    (declare (ignore documentation))
    (check-variable-name name form :global t)
    ;; A DEFPARAMETER of a variable that the program has already is that
    ;; variable given a new value, as in Common Lisp.
    (let* ((before (gethash name (program-globals *program*)))
           (var (if (and before (plusp (gethash before *order* 0)))
                    before
                    (make-var :name name :kind :global :assigned-p t))))
      (unless (eq var before)
        (setf (gethash name (program-globals *program*)) var)
        (push var (program-global-order *program*)))
      (push (list var init *written* *place*) *global-inits*))))

(define-definer ("DEFVAR" :least 1 :named-p t :kind "VALUE") (form library-p)
  ;; The second DEFVAR of a name does nothing in Common Lisp, and here
  ;; it would give the variable what it begins as again.
  (let ((before (gethash (second form) (program-globals *program*))))
    (when (and before (plusp (gethash before *order* 0)))
      (refuse 'malformed-form form
              "~A is defined twice. A second DEFVAR leaves a variable that ~
               has a value as it is: write SETF to give it a new one."
              (second form) :about (second form))))
  (define-variable form))

(define-definer ("DEFPARAMETER" :least 1 :named-p t :kind "VALUE") (form library-p)
  (define-variable form))

(define-definer ("DEFCONSTANT" :least 2 :named-p t :kind "VALUE") (form library-p)
  (with-parts (name value &optional documentation) ((rest form) form)
    (declare (ignore documentation))
    (check-variable-name name form :global t)
    (let ((value (constant-form-value value form)))
      (check-number-fits value form)
      (setf (gethash name (program-constants *program*))
            (lambda (form)
              (constant value (make-integer-tvar value) form))))))

(define-definer ("DEFTYPE" :least 2 :named-p t) (form library-p)
  (with-parts (name lambda-list &rest body) ((rest form) form)
    (check-type-name name form)
    (setf (gethash name (program-types *program*))
          (let ((arguments (gensym "ARGUMENTS")))
            (compile-own `(lambda (,arguments)
                            (destructuring-bind ,lambda-list ,arguments
                              ,@body))
                         form)))))

(define-definer ("DECLAIM" :kind :whole) (form library-p)
  (dolist (declaration (rest form))
    (unless (and (consp declaration) (proper-list-p declaration))
      (refuse 'malformed-form form "~S is not a declaration." declaration))
    (cond ((named-p (first declaration) "INLINE")
           (dolist (name (rest declaration))
             (let ((fn (gethash name (program-functions *program*))))
               (if fn
                   (setf (fn-inline-p fn) t)
                   (push name *pending-inline*)))))
          ((named-p (first declaration) "TYPE")
           (let ((type (parse-type (second declaration) form)))
             (dolist (name (cddr declaration))
               (let ((var (gethash name (program-globals *program*))))
                 (unless var
                   (refuse 'unknown-name form "There is no variable ~A." name))
                 (declare-type var type form)))))
          ((named-p (first declaration) "RESIDENT" "TOGETHER" "OPTIMIZE"
                    "NOTINLINE"))
          (t (refuse 'malformed-form form "There is no declaration ~A."
                     (first declaration))))))

(defparameter *constant-functions*
  '(+ - * / floor ceiling truncate round mod rem ash logand logior logxor
    lognot logandc1 logandc2 min max 1+ 1- abs signum expt gcd lcm isqrt
    integer-length logcount)
  "What the form of a constant can be written with: the arithmetic of
Common Lisp, by name. Nothing else is run when a program is compiled.")

(defun constant-sized-p (number)
  "Whether NUMBER is one that a constant may be worked out through: of no
more than 128 bits, above and below the line if it is a fraction."
  (typecase number
    (integer (< (abs number) (expt 2 128)))
    (ratio (and (< (abs (numerator number)) (expt 2 128))
                (< (denominator number) (expt 2 128))))
    (float (and (= number number) (< (abs number) (expt 2 128))))))

(defun constant-form-value (form whole)
  "The number that FORM comes to, worked out here and now. It is made of
numbers, the constants before it, and the arithmetic of Common Lisp: a
form of the program is not run as Common Lisp, which could do anything."
  (labels ((no ()
             (refuse 'not-constant whole
                     "~S is not a number that is known when the program is ~
                      compiled.~:[~; A constant is a number so far: a ~
                      string or a character is held by a DEFVAR or a ~
                      DEFPARAMETER.~]"
                     form
                     (and (typep form '(or string character))
                          (consp whole) (symbolp (first whole))
                          (named-p (first whole) "DEFCONSTANT"))))
           (too-big (form)
             ;; A number that is too big is not written out again.
             (refuse 'not-constant whole
                     "~:[~S~;A number written here~*~] is more than a ~
                      constant can be worked out through: nothing on the ~
                      way may be past 128 bits, nor a shift up be of more ~
                      than 64, nor a power of more than 64 either way."
                     (realp form) form))
           (one-step (function form arguments)
             (let ((result (handler-case (apply function arguments)
                             (error () (no)))))
               (unless (realp result) (no))
               (unless (constant-sized-p result) (too-big form))
               result))
           (value (form)
             (cond ((realp form)
                    (unless (constant-sized-p form) (too-big form))
                    form)
                   ((and (symbolp form) form
                         (known (program-constants *program*) form))
                    (let ((node (funcall (known (program-constants *program*) form)
                                         form)))
                      (if (literal-p node) (literal-value node) (no))))
                   ((and (consp form) (proper-list-p form) (symbolp (first form)))
                    (let ((function (find (symbol-name (first form))
                                          *constant-functions*
                                          :key #'symbol-name :test #'string=))
                          (arguments '()))
                      (unless function
                        (refuse 'not-constant whole
                                "~S can't be used to work out a constant: ~
                                 only the arithmetic of Common Lisp can, ~
                                 which is ~{~(~A~)~^ ~}."
                                (first form) *constant-functions*))
                      (setf arguments (mapcar #'value (rest form)))
                      ;; A shift up, or a power either way, by a number of
                      ;; any size would make a number of any size.
                      (when (member function '(ash expt))
                        (unless (and (= 2 (length arguments))
                                     (integerp (second arguments)))
                          (no))
                        (unless (if (eq function 'ash)
                                    (<= (second arguments) 64)
                                    (<= -64 (second arguments) 64))
                          (too-big form)))
                      ;; More than two are taken two at a time, so that
                      ;; what they come to on the way is looked at too.
                      (if (and (cddr arguments)
                               (member function '(+ - * / min max gcd lcm
                                                  logand logior logxor)))
                          (reduce (lambda (so-far next)
                                    (one-step function form (list so-far next)))
                                  arguments)
                          (one-step function form arguments))))
                   (t (no)))))
    (let ((result (value form)))
      (unless (integerp result)
        (refuse 'not-constant whole
                "~S comes to ~A, and a constant is a whole number."
                form result))
      result)))

(defun define-function (form library-p)
  (unless (>= (length form) 3)
    (refuse 'malformed-form form "DEFUN takes a name, parameters and a body."))
  (with-parts (name lambda-list &rest body) ((rest form) form)
    (unless (or (and name (symbolp name)) (function-name-p name))
      (refuse 'malformed-form form "~S can't be the name of a function." name))
    (unless library-p (check-function-name name form))
    (let* ((key (if (consp name) (list 'setf (second name)) name))
           (*definition* name))
      (when (gethash key (program-functions *program*))
        (refuse 'malformed-form form "~A is defined twice." name))
      (multiple-value-bind (declarations source) (parse-body body)
        (let ((fn (make-fn :name name :lambda-list lambda-list
                           :declarations declarations :source source
                           :library-p library-p :place *place*
                           :inline-p (and (member name *pending-inline* :test #'equal) t))))
          (setf (fn-label fn) (make-label "F"))
          (parse-lambda-list fn form)
          (declare-variables declarations (fn-parameters fn) form)
          (setf (gethash key (program-functions *program*)) fn)
          (push fn (program-function-order *program*)))))))

;;; --- The passes ---------------------------------------------------------

(defun raw-calls (node)
  "Every function that NODE might call, whatever is known of its tests."
  (let ((found '()))
    (labels ((visit (node)
               (etypecase node
                 ((or literal address reference jump moved release assembly))
                 (assignment (visit (assignment-value node)))
                 (conditional (visit (conditional-test node))
                  (visit (conditional-then node))
                  (visit (conditional-else node)))
                 (binding (dolist (var (binding-vars node)) (visit (var-init var)))
                  (visit (binding-body node)))
                 (series (mapc #'visit (series-forms node)))
                 (tags (dolist (item (tags-items node))
                         (when (node-p item) (visit item))))
                 (call (pushnew (call-fn node) found)
                  (mapc #'visit (call-arguments node)))
                 (primitive (mapc #'visit (primitive-arguments node))))))
      (visit node))
    found))

(defun convert-reachable (fn &optional (seen (list nil)))
  "Convert FN and every function it might call."
  (unless (member fn (rest seen))
    (check-chain (fn-name fn))
    (push fn (rest seen))
    (unless (fn-converted-p fn)
      (convert-function fn))
    ;; One that was refused has no body.
    (when (fn-body fn)
      (let ((*chain* (1+ *chain*)))
        (dolist (callee (raw-calls (fn-body fn)))
          (convert-reachable callee seen))))))

(defun finish-function-values (seen)
  "Convert the functions that are kept as values, which nothing may call by
name, and write the functions that call them. Gives back those."
  ;; Converting one may keep another. The body of a LAMBDA that is kept
  ;; was converted where it was written, and what it calls is seen to here.
  (loop for waiting = (remove-if (lambda (fn) (member fn (rest seen)))
                                 (mapcar #'car (program-taken *program*)))
        while waiting
        do (dolist (fn waiting)
             (guarded (convert-reachable fn seen))))
  (let ((before *refusals*)
        (written '()))
    (flet ((write-it (type fn usable wide-p)
             (guarded
               (write-dispatcher type fn usable wide-p)
               (setf (fn-converted-p fn) nil)
               ;; One that gives nothing may call what gives something.
               (convert-function fn (if (eq (third type) :void) :effect :value))
               (dolist (callee (raw-calls (fn-body fn)))
                 (convert-reachable callee seen)))))
      ;; Which calls go through a closure is known only now, and writing
      ;; the function for one type may show it of another.
      (loop
        (widen-calls)
        (let ((new (remove-if (lambda (entry)
                                (or (member entry written)
                                    (left-p (second entry))))
                              (reverse (program-dispatchers *program*)))))
          (unless new (return))
          (loop for entry in new
                for (type fn nil wide-p) = entry
                do (push entry written)
                   (write-it type fn t wide-p)
                   ;; If something was refused before, what is refused of
                   ;; this would only be that again: it is left to go round.
                   (when (and before (not (eq before *refusals*)))
                     (setf *refusals* before)
                     (write-it type fn nil wide-p))))))
    (loop for (nil fn) in (reverse (program-dispatchers *program*))
          when (and (fn-body fn) (not (left-p fn))) collect fn)))

(defun check-function-values ()
  "Refuse what a function kept as a value can't do yet, which shows only
once the types of the whole program are worked out."
  (dolist (closure (reverse (program-closures *program*)))
    (guarded (check-closure closure)))
  (loop for (type form definition place) in (reverse (program-plain *program*))
        do (guarded
             (let ((*definition* definition) (*place* place))
               (check-plain type form)))))

(defun coming-to-nothing (fns)
  "Those of FNS that can come to a call through a value with nothing it
could call. What such a call gives back is not known."
  (let ((found (loop for (nil fn) in (program-dispatchers *program*)
                     when (and (fn-body fn) (nothing-kept-p fn)) collect fn)))
    (loop for more = (loop for fn in fns
                           when (and (not (member fn found))
                                     (fn-body fn)
                                     (intersection found (raw-calls (fn-body fn))))
                             collect fn)
          while more
          do (setf found (append more found)))
    found))

(defun reachable (start)
  "START and every function it can come to call, callers before callees
where that can be."
  (let ((seen '()))
    (labels ((visit (fn)
               (unless (member fn seen)
                 (push fn seen)
                 (loop for (callee) in (reverse (fn-calls fn)) do (visit callee)))))
      (visit start))
    (nreverse seen)))

(defvar *start-steps* '()
  "What the start of the program does, in order: (node number
form place VAR) for each, the node being what the form was converted to,
and VAR the global variable it is what begins, if it is one's.")

(defun make-start (main)
  "The function that the program begins in: it sets the global variables
and does the other forms written outside a function, in the order they
are written. Then it calls MAIN, if whoever compiles the program named a
function to be called last, as (MAIN) written there would: a program
calls what it will itself."
  (let* ((start (make-fn :name "the start of the program" :converted-p t :start-p t
                         :label (make-label "START")))
         (*fn* start) (*vars* '()) (*tags* '()) (*blocks* '())
         (*inlining* '())
         (steps '())
         (inits (loop for (var form number place) in (reverse *global-inits*)
                      for done = (guarded
                                   (let* ((*place* (or place *place*))
                                          (*definition* (and var (var-name var)))
                                          (*doing* number)
                                          (form (rom-call-form form)))
                                     (cond (var
                                            (let* ((node (convert form :any))
                                                   (value (flow-to node var form)))
                                              (push (list node number form place var)
                                                    steps)
                                              (make-assignment
                                               :var var :value value :form form
                                               :type (var-type var))))
                                           (t
                                            (let ((node (convert form :effect)))
                                              (push (list node number form place nil)
                                                    steps)
                                              node)))))
                      when done
                        collect done
                        and collect (cons (or place *place*)
                                          (and var (var-name var)))
                              into places
                      finally (setf *start-places* places)))
         ;; What is refused of the call of MAIN is shown where MAIN is.
         (call (and main
                    (guarded
                      (let ((*place* (or (fn-place main) *place*))
                            (*definition* (fn-name main)))
                        (when (fn-required main)
                          (refuse 'malformed-form (fn-name main)
                                  "~A is the function to call last, with no ~
                                   arguments, and it has to be given some."
                                  (fn-name main)))
                        (convert (list (fn-name main)) :any))))))
    (setf *start-steps* (nreverse steps))
    (when call
      (setf *start-places*
            (append *start-places* (list (cons (fn-place main) nil)))))
    (setf (fn-body start)
          (make-series :forms (append inits (and call (list call)))
                       :type (if call (node-type call) :void)))
    ;; It is of no form: each of its forms is of its own.
    (setf (gethash (fn-body start) *node-forms*) '())
    ;; With every form refused and no MAIN, there is nothing to start in.
    (and (series-forms (fn-body start)) start)))

(defun check-start-order ()
  "Refuse what is done at the start of the program with a global variable
or a function that is written further on. What is written outside a
function is done in the order it is written, as Common Lisp does it when
it loads a file: the variable would have no value yet there, and the
function would not be defined. What a function that is called comes to
counts, whether or not it comes to it that time."
  (loop for (node number form place var) in (and (not *any-order*) *start-steps*)
        do (guarded
             (let ((*place* (or place *place*))
                   (*definition* (and var (var-name var)))
                   (seen '()))
               (labels ((late-p (thing)
                          (>= (gethash thing *order* 0) number))
                        (note (global through)
                          ;; The variable that this begins is among them:
                          ;; it has no value until this is done.
                          (when (and (eq :global (var-kind global))
                                     (late-p global))
                            (refuse 'unknown-name form
                                    "~A has no value yet where this is done: ~
                                     what is written outside a function is ~
                                     done in the order it is written, and ~
                                     ~:*~A is defined further on.~@[ It is ~
                                     ~A that uses it, which this comes to ~
                                     call.~]"
                                    (var-name global)
                                    (and through (fn-name through))
                                    :about (var-name global))))
                        (visit (node through)
                          (typecase node
                            (reference (note (reference-var node) through))
                            (assignment (note (assignment-var node) through))
                            (moved (note (moved-var node) through))
                            (call
                             (let ((fn (call-fn node)))
                               (when (late-p fn)
                                 (refuse 'unknown-function form
                                         "~A is not defined yet where this is ~
                                          done: what is written outside a ~
                                          function is done in the order it is ~
                                          written, and ~:*~A is defined ~
                                          further on.~@[ It is ~A that calls ~
                                          it, which this comes to call.~]"
                                         (fn-name fn)
                                         (and through (fn-name through))
                                         :about (fn-name fn)))
                               (unless (member fn seen)
                                 (push fn seen)
                                 ;; What its body uses that no node of
                                 ;; it says.
                                 (loop for (thing . name) in (gethash fn *uses*)
                                       do (if (var-p thing)
                                              (note thing fn)
                                              (when (late-p thing)
                                                (refuse 'unknown-name form
                                                        "~A is not defined yet ~
                                                         where this is done: what ~
                                                         is written outside a ~
                                                         function is done in the ~
                                                         order it is written, and ~
                                                         ~:*~A is defined further ~
                                                         on. It is ~A that uses ~
                                                         it, which this comes to ~
                                                         call."
                                                        name (fn-name fn)
                                                        :about name))))
                                 (when (fn-body fn)
                                   (visit (fn-body fn) fn))))))
                          (dolist (child (all-children node))
                            (visit child through))))
                 (visit node nil))))))

(defun resolve-labels (forms addresses)
  "FORMS with each (:HIGH label) and (:LOW label) made a number. ADDRESSES
is the table of them, or NIL to put nought for all."
  (labels ((fix (thing)
             (cond ((and (consp thing) (member (first thing) '(:high :low)))
                    (let ((address (if addresses
                                       (cdr (assoc (second thing) addresses))
                                       0)))
                      (byte-of address (first thing))))
                   ((consp thing) (mapcar #'fix thing))
                   (t thing))))
    (mapcar #'fix forms)))

(defun assemble-forms (forms)
  (handler-case
      (multiple-value-bind (bytes labels)
          (chip8:assemble (resolve-labels forms nil) :platform :xo-chip)
        (declare (ignore bytes))
        (chip8:assemble (resolve-labels forms labels) :platform :xo-chip))
    (chip8:assembly-error (condition)
      (refuse 'bad-assembly (chip8:assembly-error-form condition)
              "The assembler refused this: ~A"
              (chip8:assembly-error-reason condition)
              :cause condition))))

(defconstant +code-end+ #x1000 "Nothing at or after here can be jumped to.")

(defun make-rom (start main-fn)
  "The COMPILED of the program that begins in START, whose functions have
been converted and checked. MAIN-FN is the function START calls last, if
it was named by whoever compiles the program."
  (let ((fns (reachable start)))
    (maphash (lambda (name info) (declare (ignore name)) (lay-out info))
             (program-structs *program*))
    (loop for (type fn form) in (program-dispatchers *program*)
          do (when (and (member fn fns) (nothing-kept-p fn))
               (let ((*definition* nil))
                 (refuse 'unknown-function form
                         "Nothing of the type ~A is ever kept by the program, ~
                          so there is nothing this could call."
                         (type-words type)))))
    (dolist (fn fns)
      (setf (fn-body fn) (normalize (fn-body fn) fn))
      (assign-slots fn))
    (assign-bases fns)
    (assign-places fns (reverse (program-global-order *program*)))
    (setf (program-planes-p *program*)
          (or (program-planes-p *program*)
              (some (lambda (fn) (contains-p #'second-plane-p (fn-body fn)))
                    fns)))
    (dolist (fn fns)
      (let ((*fn* fn) (*definition* (fn-name fn)) (*place* (fn-place fn))
            (*source-forms* '())
            ;; What calls a function kept as a value has the place of
            ;; the first FUNCALL of its type, and is of no form there.
            (*source-placed* (not (find fn (program-dispatchers *program*)
                                        :key #'second))))
        (emit-label (fn-label fn))
        (cond ((fn-start-p fn)
               ;; What MAIN gives is left where a test can read it.
               (if main-fn
                   (gen (fn-body fn))
                   (gen-effect (fn-body fn)))
               (emit 'exit))
              (t (gen-tail (fn-body fn))))))
    (check-depth start fns)
    ;; What follows is no form's.
    (let ((*source-forms* '()) (*place* nil))
      (note-source))
    (dolist (name (reverse *used*))
      (dolist (form (third (routine name)))
        (push form *code*)))
    (emit-label '%code-end)
    (loop for (label . bytes) in (reverse (program-data *program*))
          do (emit-label label)
             (push (cons 'bytes bytes) *code*))
    (emit-label '%heap-start)
    (let ((assembly (reverse *code*))
          (notes (make-hash-table :test #'eq)))
      (loop for (label) in *source-notes*
            do (setf (gethash label notes) t))
      (multiple-value-bind (bytes labels) (assemble-forms assembly)
        (let ((end (cdr (assoc '%code-end labels))))
          (when (> (+ chip8:+program-start+ (length bytes)) 65536)
            (refuse 'too-big nil
                    "The program is ~D bytes, and the machine has room for ~D."
                    (length bytes) (- 65536 chip8:+program-start+)))
          (when (> end +code-end+)
            (refuse 'too-big nil
                    "The code is ~D bytes, and ~D is all that can be ~
                     jumped to. Code kept in high memory and copied ~
                     down is not built yet."
                    (- end chip8:+program-start+)
                    (- +code-end+ chip8:+program-start+))))
        (make-compiled
         :bytes bytes
         ;; The labels that only say where a form's code begins are
         ;; not among the program's.
         :assembly (remove-if (lambda (form) (gethash form notes)) assembly)
         :labels (remove-if (lambda (entry) (gethash (car entry) notes))
                            labels)
         :sources (let ((addresses (make-hash-table :test #'eq)))
                    (loop for (label . address) in labels
                          do (setf (gethash label addresses) address))
                    (loop for (label . rest) in (reverse *source-notes*)
                          collect (cons (gethash label addresses) rest)))
         :functions (loop for fn in fns
                          collect (cons (fn-name fn)
                                        (cdr (assoc (fn-label fn) labels))))
         :variables (loop for var in (program-global-order *program*)
                          collect (cons (var-name var) (var-address var)))
         :result (if main-fn (resolve (node-type (fn-body start))) :void))))))

(defun compile-program (forms &key main partial)
  "Compile FORMS, the forms of a program, to a ROM for XO-CHIP. The program
does what is written outside a function, in the order it is written, and
ends when the last of it is done: a function called MAIN is one like any
other, which the program calls, most often last. Gives back a COMPILED.
Signals XO-LISP-ERROR.

With MAIN, the name of a function that can be called with no arguments,
that function is called after the rest, as if the call were written at
the end, and what it gives back is left in V0, or V0 and V1.

With PARTIAL the program need not be whole: it is checked as far as it
goes, and NIL comes back if it does nothing yet."
  (let ((*program* (make-program))
        (*expanded* (list 0))
        (*stood-for* (make-hash-table :test #'eq))
        (*made-in* (make-hash-table :test #'eq))
        (*pending-inline* '())
        (*global-inits* '())
        (*written* 0)
        (*main* (and main (typep main '(or string symbol character))
                     (string main)))
        (*calls-p* nil)
        (*order* (make-hash-table :test #'eq))
        (*uses* (make-hash-table :test #'eq))
        (*start-steps* '())
        (*start-places* '())
        (*code* '())
        (*source-notes* '())
        (*node-forms* (make-hash-table :test #'eq))
        (*converting* '())
        (*source-forms* '())
        (*source-noted* (cons nil nil))
        (*source-placed* t)
        (*used* '())
        (*gave-up* nil)
        (*definition* nil))
    (unless (guarded (check-written forms main) t)
      (return-from compile-program nil))
    ;; A form that can't be gone through is refused. The rest are not
    ;; looked at then: they would be refused for what it defines, if it
    ;; is a definition, which is there.
    (unless (every #'identity
                   (mapcar (lambda (form) (guarded (check-definition form) t)) forms))
      (return-from compile-program nil))
    (setf main (and main (string main)))
    ;; The catch is outside, since the refusal below can be the one that
    ;; stops the compiling.
    (catch 'stop-compiling
      (handler-case (compile-written forms main partial)
        ;; The compiler goes down into a form as deep as it is written.
        (storage-condition ()
          (guarded
            (refuse 'malformed-form nil
                    "Something in this program is nested too deep, or is too ~
                     long, for the compiler to follow.")))))))

(defun check-written (forms main)
  "Refuse what can't be gone through: FORMS that are no list, a form that
holds itself, and one too big to be a program for this machine."
  (unless (typep main '(or string symbol character))
    (refuse 'malformed-form nil "~S can't be the name of the function to call last."
            main))
  (unless (handler-case (list-length forms) (error () nil))
    (refuse 'malformed-form nil "A program is a list of forms."))
  t)

(defun check-definition (form)
  "Refuse FORM if it holds itself, is nested too deep to follow, or is too
big to be of a program for this machine."
  (unless (small-enough-p form)
    ;; Where it is, and what it defines if it is a definition and that
    ;; can be told, are said.
    (let* ((defines-p (and (consp form) (symbolp (first form))
                           (definer (first form))
                           t))
           (*place* (or (and *places* (gethash form *places*)) *place*))
           (*definition* (and defines-p (consp (cdr form))
                              (symbolp (second form))
                              (second form))))
      (refuse 'malformed-form nil
              "The ~:[form~;definition~] that begins ~A holds itself, is ~
               nested too deep, or is far too big for a program."
              defines-p
              (let ((*print-length* 4) (*print-level* 3) (*print-circle* t))
                (prin1-to-string form))))))

(defun compile-written (forms main partial)
  (progn
    (define-all *library* :library t)
    (note-order 0)
    (define-all forms)
    (let* ((functions (reverse (program-function-order *program*)))
           (written (remove-if (lambda (fn) (or (fn-library-p fn) (fn-inline-p fn)))
                               functions))
           (main-fn (and main (find-main main :exactly partial)))
           ;; Whether anything written outside a function is done.
           (does-p (or *calls-p* (find nil *global-inits* :key #'first)))
           ;; The global variables first, so that their types are known to
           ;; the functions that use them.
           (start (and (or main-fn *global-inits*)
                       (guarded (make-start main-fn)))))
      (cond ((or main-fn partial))
            (main
             (guarded (refuse 'unknown-name nil
                              "There is no function ~A for the program to call last."
                              main)))
            ;; Refused, and not made a ROM that ends where it starts.
            ((not does-p)
             (guarded
               (if (null forms)
                   (refuse 'malformed-form nil
                           "There is nothing in this program. What is ~
                            written outside a function is what a program ~
                            does, in order.")
                   (refuse 'malformed-form nil
                           "This program does nothing: it has only ~
                            definitions. What is written outside a ~
                            function is what it does, in order, so call ~
                            a function after them~:[~;, as with (main) ~
                            at the end~]."
                           (find-main "MAIN" :exactly t))))))
      (dolist (fn functions)
        (guarded (check-parameters-not-global fn)))
      ;; Everything the program wrote is converted, so that a mistake in it
      ;; is found whether or not it is called.
      (dolist (fn written)
        (guarded (convert-function fn)))
      (let* ((seen (list nil))
             (dispatchers
               (progn
                 (dolist (fn (if start (cons start written) written))
                   (guarded (convert-reachable fn seen)))
                 (prog1 (finish-function-values seen)
                   (check-start-order))))
             (converted (append (and start (list start))
                                (remove-if-not #'fn-body functions)
                                (mapcar #'closure-fn
                                        (reverse (program-closures *program*)))
                                dispatchers)))
        (settle-numbers-or-nil converted)
        (check-function-values)
        (let ((*fn-kinds* (make-hash-table :test #'eq))
              (*asked-early* '())
              (*changes* (make-hash-table :test #'eq))
              (*lendings* '())
              (*parameter-holds* (make-hash-table :test #'eq))
              (*parameter-passes* '())
              (*parameter-cuts* (make-hash-table :test #'eq))
              (*given-to-change* '())
              (*pending-given* '())
              (*borrowed-given* '())
              (*mutable-lendings* '())
              (*fresh-globals* (copy-list (program-global-order *program*)))
              (*entries* (make-hash-table :test #'eq))
              (*leaves* (make-hash-table :test #'eq))
              (*fills* (make-hash-table :test #'eq))
              (*needs* (make-hash-table :test #'eq))
              (*assigns* (make-hash-table :test #'eq))
              (*moves* (make-hash-table :test #'eq))
              (*waits* (make-hash-table :test #'eq))
              (*moved-by* (make-hash-table :test #'eq))
              (*calls-made* '()))
          ;; The start first: what it gives a global is that global's
          ;; first value.
          ;; A function that comes to a call through a value with nothing
          ;; yet to call is not checked, where no ROM can come of this, in
          ;; a file half written or with a mistake found, or where the
          ;; program never comes to it: it would be refused for what is
          ;; only not there yet. One the program comes to is checked, and
          ;; refused when the ROM is made.
          (read-as-written (and *refusals* t))
          (let ((left (let ((nothing (coming-to-nothing converted)))
                        (if (or *refusals* (null start))
                            nothing
                            (let ((seen (list nil)))
                              (labels ((visit (fn)
                                         (unless (member fn (rest seen))
                                           (push fn (rest seen))
                                           (when (fn-body fn)
                                             (mapc #'visit (raw-calls (fn-body fn)))))))
                                (visit start))
                              (set-difference nothing (rest seen)))))))
            (note-assigns converted)
            (let ((*unchecked* left))
              (dolist (fn converted)
                (unless (member fn left)
                  (guarded (check-ownership fn))))))
          (check-lendings converted)
          (check-calls))
        ;; Recursion is looked for among whatever was converted, and the
        ;; rest takes the whole program, with nothing in it refused.
        (guarded
          (dolist (fn converted) (mark-tails fn))
          (check-recursion converted)
          (and start (or main-fn does-p) (null *refusals*)
               (make-rom start main-fn)))))))

(defun check-program (forms &key main partial)
  "Compile FORMS as COMPILE-PROGRAM does, but gather what is refused: one
mistake stops one definition, or one form outside a function, and the rest
are still looked at. Gives back the refusals, in the order they were found,
and the COMPILED if there were none. One that can't be gone through at
all, which holds itself or is nested too deep, or a program that puts too
much in place, is refused and the rest of the program is not looked at."
  (let* ((*collecting* t)
         (*refusals* '())
         (compiled (compile-program forms :main main :partial partial)))
    (values (reverse *refusals*) (and (null *refusals*) compiled))))

;;; --- Programs in files --------------------------------------------------

(defun read-program (path)
  "The forms of the program in the file at PATH."
  (with-open-file (stream path)
    (let ((*package* (find-package '#:xo-lisp-user))
          (*read-eval* nil))
      (handler-case (loop for form = (read stream nil stream)
                          until (eq form stream)
                          collect form)
        ;; A bracket left open, a package that is not there, a number no
        ;; float holds: what is wrong with the text, and not with the file.
        ;; Whatever stops the reader, running out of stack on brackets
        ;; without end among it.
        ((or error storage-condition) (condition)
          (refuse 'malformed-form nil "This can't be read: ~A"
                  (if (typep condition 'end-of-file)
                      "it ends inside a form, with a bracket left open."
                      (remove #\Newline (princ-to-string condition)))))))))

(defun compile-rom (path &key output main)
  "Compile the program in the file at PATH, and write its ROM beside it, or
to OUTPUT. Gives back where the ROM is, and the COMPILED."
  (let* ((compiled (compile-program (read-program path) :main main))
         (output (or output (make-pathname :type "ch8" :defaults path))))
    (with-open-file (stream output :direction :output :if-exists :supersede
                                   :element-type '(unsigned-byte 8))
      (write-sequence (compiled-bytes compiled) stream))
    (values output compiled)))

;;; --- A number or NIL, when the whole program has been converted -----------

(defun check-narrowed ()
  "Each reading of a variable as a number, where a test found it not to
be NIL, may be NIL after all if the test does not hold for good: the
variable is given NIL, or what may be NIL, after what it starts as, or
one it was known through is given anything. It is then as any reading of
a number or NIL is: looked at as the program runs where it is used as a
number, and given on as it is elsewhere. Telling one may undo another,
so they are gone over till nothing changes. Whether anything was told."
  (let ((any nil))
   (loop
    (let ((changed nil))
      (loop for (var through nil nil nil read) in (program-narrowed *program*)
            for null = (primitive-data read)
            do (when (and (not (nvar-state null))
                          (number-or-nil-p (var-type var) (place-null var))
                          (or (some #'null-p (var-given var))
                              (some #'var-given through)))
                 (may-be-nil null)
                 (setf changed t any t)))
      (unless changed (return))))
   any))

(defun settle-number-places ()
  "A variable that an ASM names, one that a LAMBDA that is kept uses, and
what a function that is kept as a value gives and takes, hold numbers
only so far. Given NIL, or what is a number or NIL by what it is, they
are refused further on. Given only the first of a list, or a variable
that holds one, they are numbers: what they are given is looked at as
the program runs."
  (flet ((number (null)
           (when (and (nvar-p null) (not (nvar-direct-p null)))
             (setf (nvar-declared-p null) t))))
    (loop for (var) in (program-asm-vars *program*)
          do (number (place-null var)))
    (dolist (closure (program-closures *program*))
      (dolist (captured (closure-captures closure))
        (number (place-null (captured-var captured)))))
    (loop for (fn) in (program-kept *program*)
          do (number (fn-result-null fn))
             (dolist (var (fn-parameters fn)) (number (place-null var))))))

(defun refuse-declared ()
  "Refuse each variable that is declared a number and is given NIL."
  (loop for (var form definition place) in (reverse (program-declared *program*))
        do (guarded
            (let ((*definition* definition) (*place* place))
              (when (and (nvar-p (var-null var))
                         (nvar-nil-given-p (var-null var))
                         (number-type-p (var-type var)))
                (refuse 'type-mismatch form
                        "~A is declared ~A, and is given NIL. Declare it ~
                         (or null ~:*~A) if it is to hold NIL."
                        (var-name var) (type-words (var-type var)))))))
  (setf (program-declared *program*) '()))

(defun refuse-asm ()
  "Refuse each variable that an ASM names and that holds a character, a
string or a font, or that may be NIL, but for one that is true or false:
what goes into an instruction is a number."
  (loop for (var form definition place) in (reverse (program-asm-vars *program*))
        do (guarded
            (let ((*definition* definition) (*place* place)
                  (type (prune (var-type var))))
              (when (no-number-type-p type)
                (refuse-asm-type form (var-name var) type (var-name var)))
              (when (or (maybe-type-p type)
                        (and (null-p (place-null var))
                             (or (tvar-p type) (number-type-p type))))
                (refuse 'type-mismatch form
                        "~A is ~:[NIL~;a number or NIL~] here, and an ASM ~
                         takes a variable that holds a number. Where it has ~
                         been found not to be NIL, bind the number to a ~
                         variable of its own, as in (let ((n ~:*~:*~A)) ...), ~
                         and use that."
                        (var-name var)
                        (or (maybe-type-p type) (number-type-p type))
                        :about (var-name var))))))
  (setf (program-asm-vars *program*) '()))

(defun number-or-nil-p (type null)
  "Whether what is of TYPE, and may be NIL as NULL says, is a number or
NIL."
  (or (maybe-type-p type)
      (and (null-p null) (number-type-p type))))

(defun check-obliged ()
  "Each number or NIL that is used as a number is looked at as the
program runs, which stops if it is NIL: Common Lisp signals an error
there."
  (loop for (node) in (program-obliged *program*)
        do (when (number-or-nil-p (node-type node) (null-of node))
             (setf (gethash node (program-checked *program*)) t)))
  (setf (program-obliged *program*) '()))

(defun refuse-kept ()
  "Refuse a function that is kept as a value and gives a number or NIL,
or takes one in a parameter that it does not declare one: what calls it
knows only its type."
  (loop for (fn form definition place) in (reverse (program-kept *program*))
        do (guarded
            (let ((*definition* definition) (*place* place))
              (when (or (and (null-p (fn-result-null fn))
                             (number-type-p (fn-result fn))
                             ;; Kept only where a function that gives
                             ;; nothing is wanted, what it gives is
                             ;; never looked at.
                             (let ((given (remove fn (program-given *program*)
                                                  :key #'car :test-not #'eq)))
                               (or (null given)
                                   (notevery (lambda (each)
                                               (eq :void (prune (cdr each))))
                                             given))))
                        (some (lambda (var)
                                (and (null-p (var-null var))
                                     (number-type-p (var-type var))))
                              (fn-parameters fn)))
                (refuse 'not-built form
                        "A function that is kept as a value can't give or ~
                         take a number or NIL yet: the type of a function ~
                         can't say so.")))))
  (setf (program-kept *program*) '()))

(defun as-number-or-nil (type form)
  "The type of a number or NIL whose number is of TYPE."
  (unless (byte-or-nil-p type)
    (let ((origin (as-written (wide-origin type) t)))
      (refuse 'not-built form
              "This is a number or NIL, and the number is one of 16 bits~
               ~:[, by what it is or by how it is used elsewhere in the ~
               program~;~:*~A~]. Only a number of 8 bits or NIL can be ~
               held yet: (unsigned-byte 8) or (signed-byte 8)."
              (said-of-origin origin) :origin origin)))
  (list :maybe type))

(defun settle-var (var form)
  (when (and (null-p (var-null var)) (number-type-p (var-type var)))
    (setf (var-type var) (as-number-or-nil (var-type var) form))))

(defun settle-node (node)
  "NODE as SETTLE-NODE-1 leaves it, looked at as the program runs if it
gives a number or NIL where a number is wanted."
  (let ((settled (settle-node-1 node)))
    (if (and (gethash node (program-checked *program*))
             (maybe-type-p (node-type settled)))
        (make-primitive :name "%NUMBER" :arguments (list settled)
                        :type (second (node-type settled))
                        :form (node-form node))
        settled)))

(defun settle-node-1 (node)
  "NODE with the type of a number or NIL wherever that is what it gives,
and each of its variables with what it holds, and without the %FLOW,
%VALUE and %NUMBER in it that do nothing."
  ;; A SETQ of a variable that holds a number or NIL, where what is given
  ;; is a number, gives that number.
  (when (and (assignment-p node)
             (not (null-p (null-of node)))
             (number-or-nil-p (var-type (assignment-var node))
                              (place-null (assignment-var node)))
             (number-type-p (node-type node)))
    (let ((type (node-type node)))
      (map-children #'settle-node node)
      (setf (node-type node) (as-number-or-nil type (node-form node)))
      (return-from settle-node-1
        (make-primitive :name "%VALUE" :arguments (list node) :type type
                        :form (node-form node)))))
  (map-children #'settle-node node)
  (when (binding-p node)
    (dolist (var (binding-vars node)) (settle-var var (node-form node))))
  (let ((flow-p (and (primitive-p node) (string= "%FLOW" (primitive-name node))))
        (value-p (and (primitive-p node)
                      (member (primitive-name node) '("%VALUE" "%NUMBER")
                              :test #'string=))))
    (when (and (not value-p)
               (null-p (null-of node))
               (number-type-p (node-type node)))
      (setf (node-type node) (as-number-or-nil (node-type node) (node-form node))))
    (cond (flow-p
           (let ((argument (first (primitive-arguments node))))
             (cond ((not (maybe-type-p (node-type node)))
                    ;; NIL given to a place that holds what NIL is one of.
                    (cond ((maybe-type-p (node-type argument))
                           ;; A number or NIL given to what is declared a
                           ;; number: the number, or the program stops.
                           (make-primitive :name "%NUMBER" :arguments (list argument)
                                           :type (second (node-type argument))
                                           :form (node-form node)))
                          ((not (nil-type-p (node-type argument))) argument)
                          ;; NIL as the arm of an IF that gives a number,
                          ;; whose test is never false: it is never come
                          ;; to, and stands as nought. See SETTLE-TESTED.
                          ((number-type-p (node-type node))
                           (constant 0 (node-type node) (node-form node)))
                          (t (unify (node-type node) (node-type argument)
                                    (node-form node))
                             argument)))
                   ((maybe-type-p (node-type argument)) argument)
                   (t (setf (primitive-data node)
                            (if (nil-type-p (node-type argument)) :none :some))
                      node))))
          (value-p
           (let ((argument (first (primitive-arguments node)))
                 (null (primitive-data node)))
             ;; The number of what holds a number or NIL, where a test
             ;; found it one and that holds: else what it holds, as it is.
             (if (and (maybe-type-p (node-type argument))
                      (not (and (nvar-p null) (null-p null))))
                 node
                 argument)))
          (t node))))

(defun settle-tested ()
  "Have each IF give NIL where its second arm may and its test may be
false. A test that is a number never is, so (and a b) of two numbers is a
number, and not a number or NIL. Whether a test is a number, and whether
it may be NIL, is only known of the whole program, and one IF's answer
may be another's test, so they are gone through until nothing changes."
  (let ((left (program-tested *program*)))
    (loop
      (let ((before (length left)))
        (setf left
              (loop for entry in left
                    for (test other null) = entry
                    if (and (nvar-state other)
                            (not (and (number-type-p (node-type test))
                                      (not (null-p (null-of test)))
                                      ;; The first of an empty list is NIL.
                                      (not (may-end-in-empty-read-p test)))))
                      do (may-be-nil null)
                    else collect entry))
        (when (= before (length left)) (return))))
    ;; What is left may be told yet, by a test that turns out not to hold.
    (setf (program-tested *program*) left)))

(defun settle-firsts ()
  "A place given the first of a list of numbers, or what is popped from
one, holds NIL if the list was empty: as Common Lisp has it. So it holds
a number or NIL, and is looked at where it is used as a number, as the
program runs. Not a number of 16 bits, nor a place that is declared a
number or takes only numbers (see SETTLE-NUMBER-PLACES): those are
numbers, and the program stops where one is given the first of an empty
list."
  (loop for (null type) in (program-firsts *program*)
        do (when (and (not (nvar-declared-p null))
                      (let ((type (prune type)))
                        (and (number-type-p type)
                             (= 1 (type-size (resolve type))))))
             (may-be-nil null)))
  (setf (program-firsts *program*) '()))

(defun settle-numbers-or-nil (fns)
  "When the whole program has been converted: refuse what does not hold,
and make each place that holds a number or NIL one of that type."
  (settle-number-places)
  (settle-firsts)
  ;; What an IF gives may be a test that is read, and a reading that may
  ;; be NIL after all may be what an IF gives.
  (loop (settle-tested)
        (unless (check-narrowed) (return)))
  (setf (program-tested *program*) '()
        (program-narrowed *program*) '())
  (refuse-declared)
  (refuse-asm)
  (check-obliged)
  (refuse-kept)
  (dolist (var (program-global-order *program*))
    (guarded (let ((*definition* (var-name var))) (settle-var var (var-name var)))))
  (dolist (fn fns)
    (when (fn-body fn)
      (guarded
       (let ((*definition* (fn-name fn)) (*place* (fn-place fn)))
         (dolist (var (fn-parameters fn)) (settle-var var (fn-name fn)))
         (if (fn-start-p fn)
             ;; Each form of the start of the program where it was
             ;; written, and then the series of them, as SETTLE-NODE-1
             ;; leaves one whose parts are settled.
             (let ((body (fn-body fn)))
               (setf (series-forms body)
                     (map-start-forms (lambda (each last-p)
                                        (declare (ignore last-p))
                                        (settle-node each))
                                      fn body))
               (when (and (null-p (null-of body)) (number-type-p (node-type body)))
                 (setf (node-type body)
                       (as-number-or-nil (node-type body) (node-form body)))))
             (setf (fn-body fn) (settle-node (fn-body fn))))
         (when (and (null-p (fn-result-null fn)) (number-type-p (fn-result fn)))
           (setf (fn-result fn) (as-number-or-nil (fn-result fn) (fn-name fn)))))))))
