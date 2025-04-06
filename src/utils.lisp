(uiop:define-package #:chip-8/utils
  (:use #:cl)
  (:export
   #:hex-digit
   #:uint8s->int
   #:uint2
   #:uint4
   #:uint8
   #:uint16
   #:uint4s->int
   #:uint4s
   #:uint4-at
   #:uint2s
   #:uint2-at))

(in-package #:chip-8/utils)

(deftype uint16 () '(unsigned-byte 16))
(deftype uint8 () '(unsigned-byte 8))
(deftype uint4 () '(unsigned-byte 4))
(deftype uint2 () '(unsigned-byte 2))

(defun uint2-at (uint8 i)
  (check-type uint8 uint8)
  (logand #b1 (ash uint8 (- (- 7 i)))))

(defun uint2s(uint8)
  (check-type uint8 uint8)
  (list (uint2-at uint8 0)
	(uint2-at uint8 1)
	(uint2-at uint8 2)
	(uint2-at uint8 3)
	(uint2-at uint8 4)
	(uint2-at uint8 5)
	(uint2-at uint8 6)
	(uint2-at uint8 7)))

(defun uint4-at (uint16 i)
  (check-type uint16 uint16)
  (logand #b1111 (ash uint16 (- (* 4 (- 3 i))))))

(defun uint4s (uint16)
  (check-type uint16 uint16)
  (list (uint4-at uint16 0)
	(uint4-at uint16 1)
	(uint4-at uint16 2)
	(uint4-at uint16 3)))


(defun uint4s->int (&rest uint4s)
  (loop with result = 0
	for n in (reverse uint4s)
	for i from 0 by 4
	do (check-type n uint4)
	do (setf result (logior result
				(ash n i)))
	finally (return result)))

(defun uint8s->int (&rest uint8s)
  (loop with result = 0
	for n in (reverse uint8s)
	for i from 0 by 8
	do (check-type n uint8)
	do (setf result (logior result
				(ash n i)))
	finally (return result)))

(defun hex-digit (digit-char)
  (check-type digit-char standard-char)
  (parse-integer (string digit-char) :radix 16 :junk-allowed t))

