(uiop:define-package #:chip-8/utils
  (:use #:cl)
  (:export
   #:hex-digit
   #:bytes->int
   #:nibbles->int
   #:nibbles
   #:nibble-at))

(in-package #:chip-8/utils)

(defun nibble-at (word i)
  (check-type word (unsigned-byte 16))
  (logand #b1111 (ash word (- (* 4 (- 3 i))))))

(defun nibbles (word)
  (check-type word (unsigned-byte 16))
  (list (nibble-at word 0)
	(nibble-at word 1)
	(nibble-at word 2)
	(nibble-at word 3)))


(defun nibbles->int (&rest nibbles)
  (loop with result = 0
	for n in (reverse nibbles)
	for i from 0 by 4
	do (check-type n (unsigned-byte 4))
	do (setf result (logior result
				(ash n i)))
	finally (return result)))

(defun bytes->int (&rest bytes)
  (loop with result = 0
	for n in (reverse bytes)
	for i from 0 by 8
	do (check-type n (unsigned-byte 8))
	do (setf result (logior result
				(ash n i)))
	finally (return result)))

(defun hex-digit (digit-char)
  (check-type digit-char standard-char)
  (parse-integer (string digit-char) :radix 16 :junk-allowed t))

