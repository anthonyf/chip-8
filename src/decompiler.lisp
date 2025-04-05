(uiop:define-package #:chip-8/decompiler
  (:use #:cl)
  (:mix #:chip-8/utils
	#:chip-8/core)
  (:shadowing-import-from #:chip-8/core #:step)
  (:export
   #:decompile-file))

(in-package #:chip-8/decompiler)

(defun decompile-file (rom-file)
  (with-open-file (in rom-file :direction :input :element-type 'uint8)
    (let ((bytes (loop for byte = (read-byte in nil nil)
		       for i from #x200
		       while byte
		       collect byte)))
      (loop for addr from #x200
	    for (b1 b2) on bytes by #'cddr
	    for word = (uint8s->int b1 b2)
	    for decoded = (decode word)
	    unless decoded
	      do (format *error-output* "unknown opcode: ~X~%" word)
	    end
	    collect (list* :addr addr :inst (format nil "~4,'0X" word) decoded)))))
