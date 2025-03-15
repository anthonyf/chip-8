(uiop:define-package #:chip-8/decompiler
  (:use #:cl)
  (:shadowing-import-from #:chip-8/utils #:byte)
  (:mix #:chip-8/utils
	#:chip-8/core)
  (:export
   #:decompile-file))

(in-package #:chip-8/decompiler)



(defun decompile-file (rom-file)
  (with-open-file (in rom-file :direction :input :element-type 'byte)
    (let ((bytes (loop for byte = (read-byte in nil nil)
		       for i from #x200
		       while byte
		       collect byte)))
      (loop for addr from #x200
	    for (b1 b2) on bytes by #'cddr
	    for word = (bytes->int b1 b2)
	    for decoded = (decode word)
	    unless decoded
	      do (format t "unknown opcode: ~X~%" word)
	    collect (list* :addr addr decoded)))))
