;;;; Load this to be able to load any of the project's systems. Libraries come
;;;; from ocicl, at the versions pinned in ocicl.csv. Lumen, which draws the
;;;; emulator and takes its keys, is one of them: ocicl fetches it from
;;;; https://github.com/anthonyf/lumen at the commit named there. To use a
;;;; checkout of your own instead, set the environment variable LUMEN to
;;;; where it is.
(require :asdf)
(let* ((here (uiop:pathname-directory-pathname *load-truename*))
       (named (uiop:getenv "LUMEN"))
       (lumen (and named (string/= named "")
                   ;; A relative one is taken from where the command was
                   ;; given.
                   (uiop:ensure-directory-pathname
                    (merge-pathnames named (uiop:getcwd))))))
  (when (and lumen (not (probe-file (merge-pathnames "lumen.asd" lumen))))
    (format *error-output*
            "~&Can't find lumen at ~A, where LUMEN says it is. Leave LUMEN~@
             unset to have ocicl fetch it.~%"
            (uiop:native-namestring lumen))
    (uiop:quit 1))
  ;; ocicl looks for ocicl.csv from the current directory upward, once.
  (uiop:chdir here)
  (setf *default-pathname-defaults* here)
  (unless (member :ocicl *features*)
    (let ((runtime (uiop:xdg-data-home "ocicl/" "ocicl-runtime.lisp")))
      (unless (probe-file runtime)
        (format *error-output*
                "~&Can't find ocicl. Install it (https://github.com/ocicl/ocicl),~@
                 then run \"ocicl setup\" once.~%")
        (uiop:quit 1))
      (load runtime)))
  ;; ASDF looks here before it asks ocicl. Without this, ocicl would look for
  ;; a published system called "chip8"; and a lumen of your own, if LUMEN
  ;; names one, is found before the one that ocicl fetches.
  (asdf:initialize-source-registry
   `(:source-registry (:directory ,here)
                      ,@(and lumen `((:directory ,(truename lumen))))
                      :inherit-configuration)))
