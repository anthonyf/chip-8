(uiop:define-package #:chip-8
  (:use #:cl)
  (:local-nicknames (#:a #:alexandria)
		    (#:s #:serapeum))
  (:shadow #:step)
  (:export #:chip-8
	   #:init-memory
	   #:load-rom))

(uiop:define-package #:chip-8-user
  (:use #:cl)
  (:mix #:chip-8))

(in-package #:chip-8)

(a:define-constant +program-start+ #x200)

(defclass chip-8 ()
  ((memory :initform (make-array 4096 :element-type '(unsigned-byte 8) :fill-pointer 0 :initial-element 0))
   (display :initform (make-array '(64 32) :element-type 'bit))
   (pc :accessor pc
       :initform 0
       :type (unsigned-byte 12))
   (i :type (unsigned-byte 12)
      :accessor i
      :initform 0)
   (stack :initform (make-array 16 :element-type '(unsigned-byte 16) :fill-pointer 0 :initial-element 0))
   (delay-timer :type (unsigned-byte 8))
   (sound-timer :type (unsigned-byte 8))
   (vx :initform (make-array 16 :element-type '(unsigned-byte 8) :fill-pointer 0 :initial-element 0))
   (vy :initform (make-array 16 :element-type '(unsigned-byte 8) :fill-pointer 0 :initial-element 0))))

(defmethod display ((chip-8 chip-8) x y)
  (with-slots (display) chip-8
    (aref display x y)))

(defmethod (setf display) (b (chip-8 chip-8) x y)
  (with-slots (display) chip-8
    (setf (aref display x y) b)))

(defun clear-display (chip-8)
  (loop for x from 0 to 64
	do (loop for y from 0 to 32
		 do (setf (display chip-8 x y) 0))))

(defmethod (setf memory-byte) (byte (chip-8 chip-8) index)
  "puts a byte into memory at index"
  (check-type index (unsigned-byte 12))
  (check-type byte (unsigned-byte 8))
  (with-slots (memory) chip-8
    (setf (aref memory index) byte)))

(defmethod memory-byte ((chip-8 chip-8) index)
  (check-type index (unsigned-byte 12))
  (with-slots (memory) chip-8
    (aref memory index)))

(defmethod vx ((chip-8 chip-8) i)
  (check-type i (unsigned-byte 12))
  (with-slots (vx) chip-8
    (aref vx i)))

(defmethod (setf vx) (value (chip-8 chip-8) i)
  (check-type i (unsigned-byte 12))
  (with-slots (vx) chip-8
    (setf (aref vx i) value)))

(defmethod vy ((chip-8 chip-8) i)
  (check-type i (unsigned-byte 12))
  (with-slots (vy) chip-8
    (aref vy i)))

(defmethod (setf vy) (value (chip-8 chip-8) i)
  (with-slots (vy) chip-8
    (setf (aref vy i) value)))

(defun reset-pc (chip-8)
  (setf (pc chip-8) #x200))

(defun init-font-memory (chip-8 start-index)
  (let ((font-bytes (list #xF0 #x90 #x90 #x90 #xF0 ;; 0
			  #x20 #x60 #x20 #x20 #x70 ;; 1
			  #xF0 #x10 #xF0 #x80 #xF0 ;; 2
			  #xF0 #x10 #xF0 #x10 #xF0 ;; 3
			  #x90 #x90 #xF0 #x10 #x10 ;; 4
			  #xF0 #x80 #xF0 #x10 #xF0 ;; 5
			  #xF0 #x80 #xF0 #x90 #xF0 ;; 6
			  #xF0 #x10 #x20 #x40 #x40 ;; 7
			  #xF0 #x90 #xF0 #x90 #xF0 ;; 8
			  #xF0 #x90 #xF0 #x10 #xF0 ;; 9
			  #xF0 #x90 #xF0 #x90 #x90 ;; A
			  #xE0 #x90 #xE0 #x90 #xE0 ;; B
			  #xF0 #x80 #x80 #x80 #xF0 ;; C
			  #xE0 #x90 #x90 #x90 #xE0 ;; D
			  #xF0 #x80 #xF0 #x80 #xF0 ;; E
			  #xF0 #x80 #xF0 #x80 #x80 ;; F
			  )))
    (loop for b in font-bytes
	  for i from start-index
	  do (setf (memory-byte chip-8 i) b))))

(defun init-memory (chip-8)
  ;; FONT data is stored 050–09F
  (init-font-memory chip-8 #x050)

  ;; 200 and above is for programs
  )

(defun load-rom (chip-8 rom-file)
  (with-slots (memory) chip-8
    (with-open-file (in rom-file :direction :input :element-type '(unsigned-byte 8))
      (loop for byte = (read-byte in nil nil)
	    for i from #x200
	    while byte
	    do (setf (memory-byte chip-8 i) byte)))))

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

(defun fetch-word (chip-8)
  (let ((b1 (memory-byte chip-8 (pc chip-8)))
	(b2 (memory-byte chip-8 (1+ (pc chip-8)))))
    (incf (pc chip-8) 2)
    (bytes->int b1 b2)))

(defun match-opcode (opcode word)
  (loop
    with nnn = nil
    with x = nil
    with y = nil
    for c across opcode
    for nib in (nibbles word)
    for d = (hex-digit c)
    if (and d (= d nib))
      do (progn)
    else if (equal c #\X)
	   do (setf x nib)
    else if (equal c #\Y)
	   do (setf y nib)
    else if (equal c #\N)
	   do (push nib nnn)
    else
      do (return nil)
    end
    finally (return (list :opcode opcode :vx x :vy y
			  :nnn (and nnn
				    (apply #'nibbles->int (reverse nnn)))))))

(defparameter *opcodes* (list "0NNN" "00E0" "00EE" "1NNN" "2NNN"
			      "3XNN" "4XNN" "5XY0" "6XNN" "7XNN"
			      "8XY0" "8XY1" "8XY2" "8XY3" "8XY4"
			      "8XY5" "8XY6" "8XY7" "8XYE" "9XY0"
			      "ANNN" "BNNN" "CXNN" "DXYN" "EX9E"
			      "EXA1" "FX07" "FX0A" "FX15" "FX18"
			      "FX1E" "FX29" "FX33" "FX55" "FX65"))

(defun decode (word)
  (loop for opcode in *opcodes*
	for m = (match-opcode opcode word)
	when m
	  do (return m)))

(defun op-00E0 (chip-8 &key &allow-other-keys)
  (clear-display chip-8))

(defun op-1NNN (chip-8 &key nnn &allow-other-keys)
  (setf (pc chip-8) nnn))

(defun op-6XNN (chip-8 &key vx nnn)
  (setf (vx chip-8 vx) nnn))

(defun op-DXYN (chip-8 &key vx vy nnn)
  ( (vx chip-8 vx)
	       (vy chip-8 vy)
	       nnn))

(defun execute (chip-8 dins)
  (destructuring-bind (&key opcode vx vy nnn) dins
    (funcall (intern (concatenate 'string "OP-" opcode))
	     chip-8
	     :vx vx
	     :vy vy
	     :nnn nnn)))

(defun step (chip-8)
  (let* ((ins (fetch-word chip-8))
	 (dins (decode ins)))
    (execute chip-8 dins)))
