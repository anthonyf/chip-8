;;;; Load this to be able to load any of the project's systems. Libraries come
;;;; from ocicl, at the versions pinned in ocicl.csv. Lumen, which draws the
;;;; emulator and takes its keys, is not one of them: it is a checkout of
;;;; https://github.com/anthonyf/lumen, beside this directory as ../lumen/,
;;;; or wherever the environment variable LUMEN says.
(require :asdf)
(let* ((here (uiop:pathname-directory-pathname *load-truename*))
       (named (uiop:getenv "LUMEN"))
       (lumen (if (and named (string/= named ""))
                  ;; A relative one is taken from where the command was given.
                  (uiop:ensure-directory-pathname
                   (merge-pathnames named (uiop:getcwd)))
                  (merge-pathnames "../lumen/" here))))
  (unless (probe-file (merge-pathnames "lumen.asd" lumen))
    (format *error-output*
            "~&Can't find lumen at ~A. Check it out there, from~@
             https://github.com/anthonyf/lumen, or set LUMEN to where it is.~%"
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
  ;; published systems called "chip8" and "lumen".
  (asdf:initialize-source-registry
   `(:source-registry (:directory ,here)
                      (:directory ,(truename lumen))
                      :inherit-configuration)))
