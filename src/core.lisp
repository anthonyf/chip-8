(uiop:define-package #:chip-8/core
  (:use #:cl)
  (:mix #:chip-8/utils
	#:chip-8/display)
  (:local-nicknames (#:a #:alexandria)
		    (#:s #:serapeum))
  (:shadow #:step)
  (:export
   #:chip-8
   #:init-memory
   #:load-rom
   #:decode
   #:run-program
   #:step))

(in-package #:chip-8/core)

(a:define-constant +program-start+ #x200)

(deftype uint12 () '(unsigned-byte 12))

(defclass chip-8 ()
  ((display :accessor display
	    :initarg :display)
   (memory :initform (make-array 4096 :element-type 'uint8 :fill-pointer 0 :initial-element 0)
	   :accessor memory)
   (pc :accessor pc
       :initform 0
       :type uint12)
   (i :type uint12
      :accessor i
      :initform 0)
   (stack :initform (make-array 16 :element-type 'uint16 :fill-pointer 0 :initial-element 0))
   (delay-timer :type uint8)
   (sound-timer :type uint8)
   (vx :initform (make-array 16 :element-type 'uint8 :fill-pointer 0 :initial-element 0))
   (vy :initform (make-array 16 :element-type 'uint8 :fill-pointer 0 :initial-element 0))))


(defmethod (setf memory-at) (uint8 (chip-8 chip-8) index)
  "puts a uint8 into memory at index"
  (check-type index uint12)
  (check-type uint8 uint8)
  (with-slots (memory) chip-8
    (setf (aref memory index) uint8)))

(defmethod memory-at ((chip-8 chip-8) index)
  (check-type index uint12)
  (with-slots (memory) chip-8
    (aref memory index)))

(defmethod vx ((chip-8 chip-8) i)
  (check-type i uint12)
  (with-slots (vx) chip-8
    (aref vx i)))

(defmethod (setf vx) (value (chip-8 chip-8) i)
  (check-type i uint12)
  (with-slots (vx) chip-8
    (setf (aref vx i) value)))

(defmethod vy ((chip-8 chip-8) i)
  (check-type i uint12)
  (with-slots (vy) chip-8
    (aref vy i)))

(defmethod (setf vy) (value (chip-8 chip-8) i)
  (with-slots (vy) chip-8
    (setf (aref vy i) value)))

(defun reset-pc (chip-8)
  (setf (pc chip-8) #x200))

(defun init-font-memory (chip-8 start-index)
  (let ((font-uint8s #(#xF0 #x90 #x90 #x90 #xF0	   ;; 0
		      #x20 #x60 #x20 #x20 #x70	   ;; 1
		      #xF0 #x10 #xF0 #x80 #xF0	   ;; 2
		      #xF0 #x10 #xF0 #x10 #xF0	   ;; 3
		      #x90 #x90 #xF0 #x10 #x10	   ;; 4
		      #xF0 #x80 #xF0 #x10 #xF0	   ;; 5
		      #xF0 #x80 #xF0 #x90 #xF0	   ;; 6
		      #xF0 #x10 #x20 #x40 #x40	   ;; 7
		      #xF0 #x90 #xF0 #x90 #xF0	   ;; 8
		      #xF0 #x90 #xF0 #x10 #xF0	   ;; 9
		      #xF0 #x90 #xF0 #x90 #x90	   ;; A
		      #xE0 #x90 #xE0 #x90 #xE0	   ;; B
		      #xF0 #x80 #x80 #x80 #xF0	   ;; C
		      #xE0 #x90 #x90 #x90 #xE0	   ;; D
		      #xF0 #x80 #xF0 #x80 #xF0	   ;; E
		      #xF0 #x80 #xF0 #x80 #x80	   ;; F
		      )))
    (replace (memory chip-8) font-uint8s :start1 start-index)))

(defun init-memory (chip-8)
  ;; FONT data is stored 050–09F
  (init-font-memory chip-8 #x050)

  ;; 200 and above is for programs
  )

(defun load-rom (chip-8 rom-file)
  (with-slots (memory) chip-8
    (with-open-file (in rom-file :direction :input :element-type 'uint8)
      (loop for uint8 = (read-byte in nil nil)
	    for i from #x200
	    while uint8
	    do (setf (memory-at chip-8 i) uint8)))))

(defun fetch-instruction (chip-8)
  (let ((b1 (memory-at chip-8 (pc chip-8)))
	(b2 (memory-at chip-8 (1+ (pc chip-8)))))
    (incf (pc chip-8) 2)
    (uint8s->int b1 b2)))

(defun match-opcode (opcode uint16)
  (loop
    with nnn = nil
    with x = nil
    with y = nil
    for c across opcode
    for nib in (uint4s uint16)
    for d = (hex-digit c)
    if (and d (= d nib))
      do (progn)
    else
      if (equal c #\X)
	do (setf x nib)
    else
      if (equal c #\Y)
	do (setf y nib)
    else
      if (equal c #\N)
	do (push nib nnn)
    else
      do (return nil)
    end
    finally (return (list :opcode opcode :vx x :vy y
			  :nnn (and nnn
				    (apply #'uint4s->int (reverse nnn)))))))

(defparameter *opcodes* (reverse (list "0NNN" "00E0" "00EE" "1NNN" "2NNN"
				       "3XNN" "4XNN" "5XY0" "6XNN" "7XNN"
				       "8XY0" "8XY1" "8XY2" "8XY3" "8XY4"
				       "8XY5" "8XY6" "8XY7" "8XYE" "9XY0"
				       "ANNN" "BNNN" "CXNN" "DXYN" "EX9E"
				       "EXA1" "FX07" "FX0A" "FX15" "FX18"
				       "FX1E" "FX29" "FX33" "FX55" "FX65")))

(defun decode (uint16)
  (loop for opcode in *opcodes*
	for m = (match-opcode opcode uint16)
	when m
	  do (return m)))

;; Set index
(defun op-ANNN (chip-8 &key nnn &allow-other-keys)
  (setf (i chip-8) nnn))

(defun op-00E0 (chip-8 &key &allow-other-keys)
  (clear-display (display chip-8)))

(defun op-1NNN (chip-8 &key nnn &allow-other-keys)
  (setf (pc chip-8) nnn))

;; SET vx
(defun op-6XNN (chip-8 &key vx nnn &allow-other-keys)
  (setf (vx chip-8 vx) nnn))

;; ADD
(defun op-7XNN (chip-8 &key vx nnn &allow-other-keys)
  (incf (vx chip-8 vx) nnn))

(defun op-DXYN (chip-8 &key vx vy nnn &allow-other-keys)
  ;; todo handle wrapping appropriately
  (loop with vf = 0
	for y from 0 below nnn
	for byte = (memory-at chip-8 (+ y (i chip-8)))
	do (loop for x from 0 below 8
		 for b in (uint2s byte)
		 do (when (= 1 (draw-pixel (display chip-8)
					   (+ (vx chip-8 vx) x)
					   (+ (vy chip-8 vy) y)
					   b))
		      (setf vf 1)))
	finally (setf (vx chip-8 #xf) vf)))

(defun execute (chip-8 uint16)
  (let ((dins (decode uint16)))
    (destructuring-bind (&key opcode vx vy nnn) dins
      (funcall (intern (concatenate 'string "OP-" opcode) :chip-8/core)
		chip-8
		:vx vx
		:vy vy
		:nnn nnn))))

(defun step (chip-8)
  (let* ((uint16 (fetch-instruction chip-8)))
    (format t "inst:~d ~s ~%" uint16 (decode uint16))
    (execute chip-8 uint16)
    (print-display (display chip-8))))

(defun run-program (chip-8 rom-file)
  (load-rom chip-8 rom-file)
  (reset-pc chip-8)
  (step chip-8))
