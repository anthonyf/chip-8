(uiop:define-package #:chip-8/core
  (:use #:cl)
  (:mix-reexport #:chip-8/utils)
  (:local-nicknames (#:a #:alexandria)
		    (#:s #:serapeum))
  (:shadow #:step)
  (:export
   #:chip-8
   #:pixels
   #:clear-display
   #:print-display
   #:init-memory
   #:load-rom
   #:reset-pc
   #:reset-state
   #:decode
   #:run-program
   #:step
   #:step-program
   ;; Accessors for registers
   #:vx
   #:pc
   #:index
   #:sp
   #:stack
   #:delay-timer
   #:sound-timer
   #:memory-at))

(in-package #:chip-8/core)

(a:define-constant +program-start+ #x200)

(deftype uint12 () '(unsigned-byte 12))

(defgeneric draw-screen (display chip-8))
(defgeneric pixels (chip-8 x y))
(defgeneric (setf pixels)(value chip-8 x y))

(defclass chip-8 ()
  ((display :accessor display
	    :initarg :display)
   (pixels :initform (make-array '(64 32) :element-type 'bit))
   (memory :initform (make-array 4096 :element-type 'uint8 :initial-element 0)
	   :accessor memory)
   (pc :accessor pc
       :initform 0
       :type uint12)
   (index :type uint12
      :accessor index
      :initform 0)
   (stack :initform (make-array 16 :element-type 'uint16 :initial-element 0)
	  :accessor stack)
   (sp :initform -1 :accessor sp)
   (delay-timer :type uint8 :initform 0 :accessor delay-timer)
   (sound-timer :type uint8 :initform 0 :accessor sound-timer)
   (vx :initform (make-array 16 :element-type 'uint8 :initial-element 0))))

(defmethod pixels ((chip-8 chip-8) x y)
  (with-slots (pixels) chip-8
    (aref pixels x y)))

(defmethod (setf pixels) (b (chip-8 chip-8) x y)
  (with-slots (pixels) chip-8
    (setf (aref pixels x y) b)))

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

(defun clear-display (chip-8)
  (loop for x from 0 below 64
	do (loop for y from 0 below 32
		 do (setf (pixels chip-8 x y) 0))))

(defun print-display (chip-8)
  (loop for y from 0 below 32
	do (progn
	     (loop for x from 0 below 64
		   if (= 1 (pixels chip-8 x y))
		     do (princ "#")
		   else
		     do (princ "_")
		   end)
	     (terpri))))

(defun draw-pixel (chip-8 x y pixel)
  (logior pixel (if (and (>= x 0)
			 (>= y 0)
			 (< x 64)
			 (< y 32))
		    (let ((bit (logxor pixel (pixels chip-8 x y))))
		      (setf (pixels chip-8 x y) bit)
		      bit)
		    0)))


(defun reset-pc (chip-8)
  (setf (pc chip-8) #x200))

(defun reset-state (chip-8)
  "Reset registers, stack, and timers to initial values."
  (with-slots (vx stack sp index delay-timer sound-timer) chip-8
    ;; Clear V0-VF registers
    (fill vx 0)
    ;; Clear stack and reset stack pointer
    (fill stack 0)
    (setf sp -1)
    ;; Clear index register
    (setf index 0)
    ;; Clear timers
    (setf delay-timer 0)
    (setf sound-timer 0)))

(defun init-font-memory (chip-8 start-index)
  (let ((font-uint8s #(#xF0 #x90 #x90 #x90 #xF0	;; 0
		       #x20 #x60 #x20 #x20 #x70	;; 1
		       #xF0 #x10 #xF0 #x80 #xF0	;; 2
		       #xF0 #x10 #xF0 #x10 #xF0	;; 3
		       #x90 #x90 #xF0 #x10 #x10	;; 4
		       #xF0 #x80 #xF0 #x10 #xF0	;; 5
		       #xF0 #x80 #xF0 #x90 #xF0	;; 6
		       #xF0 #x10 #x20 #x40 #x40	;; 7
		       #xF0 #x90 #xF0 #x90 #xF0	;; 8
		       #xF0 #x90 #xF0 #x10 #xF0	;; 9
		       #xF0 #x90 #xF0 #x90 #x90	;; A
		       #xE0 #x90 #xE0 #x90 #xE0	;; B
		       #xF0 #x80 #x80 #x80 #xF0	;; C
		       #xE0 #x90 #x90 #x90 #xE0	;; D
		       #xF0 #x80 #xF0 #x80 #xF0	;; E
		       #xF0 #x80 #xF0 #x80 #x80	;; F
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

(defparameter *opcodes*
  (reverse
   (list '("0NNN" "SYS addr"      "call machine code routine")
         '("00E0" "CLS"           "clear display")
         '("00EE" "RET"           "return from subroutine")
         '("1NNN" "JP addr"       "jump to address")
         '("2NNN" "CALL addr"     "call subroutine")
         '("3XNN" "SE Vx, byte"   "skip if Vx = nn")
         '("4XNN" "SNE Vx, byte"  "skip if Vx != nn")
         '("5XY0" "SE Vx, Vy"     "skip if Vx = Vy")
         '("6XNN" "LD Vx, byte"   "set Vx = nn")
         '("7XNN" "ADD Vx, byte"  "set Vx = Vx + nn")
         '("8XY0" "LD Vx, Vy"     "set Vx = Vy")
         '("8XY1" "OR Vx, Vy"     "set Vx = Vx OR Vy")
         '("8XY2" "AND Vx, Vy"    "set Vx = Vx AND Vy")
         '("8XY3" "XOR Vx, Vy"    "set Vx = Vx XOR Vy")
         '("8XY4" "ADD Vx, Vy"    "set Vx = Vx + Vy, VF = carry")
         '("8XY5" "SUB Vx, Vy"    "set Vx = Vx - Vy, VF = NOT borrow")
         '("8XY6" "SHR Vx {, Vy}" "set Vx = Vx SHR 1, VF = lsb")
         '("8XY7" "SUBN Vx, Vy"   "set Vx = Vy - Vx, VF = NOT borrow")
         '("8XYE" "SHL Vx {, Vy}" "set Vx = Vx SHL 1, VF = msb")
         '("9XY0" "SNE Vx, Vy"    "skip if Vx != Vy")
         '("ANNN" "LD I, addr"    "set I = nnn")
         '("BNNN" "JP V0, addr"   "jump to nnn + V0")
         '("CXNN" "RND Vx, byte"  "set Vx = random AND nn")
         '("DXYN" "DRW Vx, Vy, n" "draw sprite at (Vx, Vy)")
         '("EX9E" "SKP Vx"        "skip if key Vx pressed")
         '("EXA1" "SKNP Vx"       "skip if key Vx not pressed")
         '("FX07" "LD Vx, DT"     "set Vx = delay timer")
         '("FX0A" "LD Vx, K"      "wait for key, store in Vx")
         '("FX15" "LD DT, Vx"     "set delay timer = Vx")
         '("FX18" "LD ST, Vx"     "set sound timer = Vx")
         '("FX1E" "ADD I, Vx"     "set I = I + Vx")
         '("FX29" "LD F, Vx"      "set I = sprite addr for digit Vx")
         '("FX33" "LD B, Vx"      "store BCD of Vx at I, I+1, I+2")
         '("FX55" "LD [I], Vx"    "store V0..Vx at I")
         '("FX65" "LD Vx, [I]"    "load V0..Vx from I"))))

(defun replace-all (string old new)
  "Replace all occurrences of OLD with NEW in STRING."
  (let ((pos (search old string)))
    (if pos
        (concatenate 'string
                     (subseq string 0 pos)
                     new
                     (replace-all (subseq string (+ pos (length old))) old new))
        string)))

(defun disassembly-string (disassembly-str code)
  "Replace placeholders in disassembly string with actual values from CODE.
Vx -> V0-VF, Vy -> V0-VF, addr -> #nnn, byte -> #nn, n -> nibble"
  (let* ((vx (getf code :vx))
         (vy (getf code :vy))
         (nnn (getf code :nnn))
         (result disassembly-str))
    ;; Replace Vx with actual register (e.g., "V5")
    (when vx
      (setf result (replace-all result "Vx" (format nil "V~X" vx))))
    ;; Replace Vy with actual register (e.g., "VA")
    (when vy
      (setf result (replace-all result "Vy" (format nil "V~X" vy))))
    ;; Replace addr with 3-digit hex address (e.g., "#200")
    (when nnn
      (setf result (replace-all result "addr" (format nil "#~3,'0X" nnn))))
    ;; Replace byte with 2-digit hex (e.g., "#42")
    (when nnn
      (setf result (replace-all result "byte" (format nil "#~2,'0X" (logand nnn #xFF)))))
    ;; Replace standalone "n" (nibble) at end for DRW instruction
    (when (and nnn (search ", n" result))
      (setf result (replace-all result ", n" (format nil ", ~X" (logand nnn #xF)))))
    result))

(defun decode (uint16)
  (loop for (opcode-pattern disassembly-str description) in *opcodes*
	for m = (match-opcode opcode-pattern uint16)
	when m
	  do (return (append m
			     (list :desc description)
			     (list :diss (disassembly-string disassembly-str m))))))

;; Set index
(defun op-ANNN (chip-8 &key nnn &allow-other-keys)
  (setf (index chip-8) nnn))

(defun op-00E0 (chip-8 &key &allow-other-keys)
  (clear-display chip-8))

;; 00EE - RET
;; Return from a subroutine.
;; The interpreter sets the program counter to the address at the top of the stack, then subtracts 1 from the stack pointer.
(defun op-00EE (chip-8 &key &allow-other-keys)
  (setf (pc chip-8)
	(aref (stack chip-8) (sp chip-8)))
  (decf (sp chip-8)))

;; jump
(defun op-1NNN (chip-8 &key nnn &allow-other-keys)
  (setf (pc chip-8) nnn))

;; 2nnn - CALL addr
;; Call subroutine at nnn.
;; The interpreter increments the stack pointer, then puts the current PC on the top of the stack. The PC is then set to nnn.
(defun op-2NNN (chip-8 &key nnn &allow-other-keys)
  (incf (sp chip-8))
  (setf (aref (stack chip-8) (sp chip-8))
	(pc chip-8))
  (setf (pc chip-8) nnn))


;; 3xkk - SE Vx, byte
;; Skip next instruction if Vx = kk.
;; The interpreter compares register Vx to kk, and if they are equal, increments the program counter by 2.
(defun op-3XNN (chip-8 &key vx nnn &allow-other-keys)
  (when (= (vx chip-8 vx) nnn)
    (incf (pc chip-8) 2)))


;; 4xkk - SNE Vx, byte
;; Skip next instruction if Vx != kk.
;; The interpreter compares register Vx to kk, and if they are not equal, increments the program counter by 2.
(defun op-4XNN (chip-8 &key vx nnn &allow-other-keys)
  (when (/= (vx chip-8 vx) nnn)
    (incf (pc chip-8) 2)))


;; 5xy0 - SE Vx, Vy
;; Skip next instruction if Vx = Vy.
;; The interpreter compares register Vx to register Vy, and if they are equal, increments the program counter by 2.
(defun op-5XY0 (chip-8 &key vx vy &allow-other-keys)
  (when (= (vx chip-8 vx)
	   (vx chip-8 vy))
    (incf (pc chip-8) 2)))

;; SET vx
(defun op-6XNN (chip-8 &key vx nnn &allow-other-keys)
  (setf (vx chip-8 vx) nnn))

;; 7xkk - ADD Vx, byte
;; Set Vx = Vx + kk.
;; Adds the value kk to the value of register Vx, then stores the result in Vx.
(defun op-7XNN (chip-8 &key vx nnn &allow-other-keys)
  (setf (vx chip-8 vx)
	(mod (+ (vx chip-8 vx)
		nnn)
	     256)))

;; 8xy0 - LD Vx, Vy
;; Set Vx = Vy.
;; Stores the value of register Vy in register Vx.
(defun op-8XY0 (chip-8 &key vx vy &allow-other-keys)
  (setf (vx chip-8 vx)
	(vx chip-8 vy)))

;; 8xy1 - OR Vx, Vy
;; Set Vx = Vx OR Vy.
;; Performs a bitwise OR on the values of Vx and Vy, then stores the result in Vx. A bitwise OR compares the corrseponding bits from two values, and if either bit is 1, then the same bit in the result is also 1. Otherwise, it is 0. 
(defun op-8XY1 (chip-8 &key vx vy &allow-other-keys)
  (setf (vx chip-8 vx)
	(logior (vx chip-8 vx)
		(vx chip-8 vy))))


;; 8xy2 - AND Vx, Vy
;; Set Vx = Vx AND Vy.
;; Performs a bitwise AND on the values of Vx and Vy, then stores the result in Vx. A bitwise AND compares the corrseponding bits from two values, and if both bits are 1, then the same bit in the result is also 1. Otherwise, it is 0. 
(defun op-8XY2 (chip-8 &key vx vy &allow-other-keys)
  (setf (vx chip-8 vx)
	(logand (vx chip-8 vx)
		(vx chip-8 vy))))

;; 8xy3 - XOR Vx, Vy
;; Set Vx = Vx XOR Vy.
;; Performs a bitwise exclusive OR on the values of Vx and Vy, then stores the result in Vx. An exclusive OR compares the corrseponding bits from two values, and if the bits are not both the same, then the corresponding bit in the result is set to 1. Otherwise, it is 0.
(defun op-8XY3 (chip-8 &key vx vy &allow-other-keys)
  (setf (vx chip-8 vx)
	(logxor (vx chip-8 vx)
		(vx chip-8 vy))))

;; 8xy4 - ADD Vx, Vy
;; Set Vx = Vx + Vy, set VF = carry.
;; The values of Vx and Vy are added together. If the result is greater than 8 bits (i.e., > 255,) VF is set to 1, otherwise 0. Only the lowest 8 bits of the result are kept, and stored in Vx.
(defun op-8XY4 (chip-8 &key vx vy &allow-other-keys)
  (let ((sum (+ (vx chip-8 vx)
		(vx chip-8 vy))))
    (setf (vx chip-8 vx)
	  (logand #x00ff sum))
    (setf (vx chip-8 #xf) (if (> sum 255)
			      1
			      0))))

;; 8xy5 - SUB Vx, Vy
;; Set Vx = Vx - Vy, set VF = NOT borrow.
;; If Vx > Vy, then VF is set to 1, otherwise 0. Then Vy is subtracted from Vx, and the results stored in Vx.
(defun op-8XY5 (chip-8 &key vx vy &allow-other-keys)
  (let ((s (- (vx chip-8 vx)
	      (vx chip-8 vy))))
    (setf (vx chip-8 #xf)
	  (if (> (vx chip-8 vx)
		 (vx chip-8 vy))
	      1
	      0))
    (setf (vx chip-8 vx)
	  (mod s 256))))


;; 8xy6 - SHR Vx {, Vy}
;; Set Vx = Vx SHR 1.
;; If the least-significant bit of Vx is 1, then VF is set to 1, otherwise 0. Then Vx is divided by 2.
(defun op-8XY6 (chip-8 &key vx &allow-other-keys)
  (setf (vx chip-8 vx)
	(truncate (/ (vx chip-8 vx) 2)))
  (setf (vx chip-8 #xf)
	(if (= #b00000001 (logand #b00000001 (vx chip-8 vx)))
	    1
	    0)))

;; 8xy7 - SUBN Vx, Vy
;; Set Vx = Vy - Vx, set VF = NOT borrow.
;; If Vy > Vx, then VF is set to 1, otherwise 0. Then Vx is subtracted from Vy, and the results stored in Vx.
(defun op-8XY7 (chip-8 &key vx vy &allow-other-keys)
  (let ((s (- (vx chip-8 vy)
	      (vx chip-8 vx))))
    (setf (vx chip-8 vx)
	  (mod s 256))
    (setf (vx chip-8 #xf) (if (> (vx chip-8 vy)
				 (vx chip-8 vx))
			      1
			      0))))

;; 8xyE - SHL Vx {, Vy}
;; Set Vx = Vx SHL 1.
;; If the most-significant bit of Vx is 1, then VF is set to 1, otherwise to 0. Then Vx is multiplied by 2.
(defun op-8XYE (chip-8 &key vx &allow-other-keys)
  (setf (vx chip-8 vx)
	(mod (* (vx chip-8 vx) 2) 256))
  (setf (vx chip-8 #xf)
	(logand #b10000000 (vx chip-8 vx))))

;; 9xy0 - SNE Vx, Vy
;; Skip next instruction if Vx != Vy.
;; The values of Vx and Vy are compared, and if they are not equal, the program counter is increased by 2.
(defun op-9XY0 (chip-8 &key vx vy &allow-other-keys)
  (when (/= (vx chip-8 vx)
	    (vx chip-8 vy))
    (incf (pc chip-8) 2)))

(defun op-DXYN (chip-8 &key vx vy nnn &allow-other-keys)
  ;; todo handle wrapping appropriately
  (loop with vf = 0
	for y from 0 below nnn
	for byte = (memory-at chip-8 (+ y (index chip-8)))
	do (loop for x from 0 below 8
		 for b in (uint2s byte)
		 do (when (= 1 (draw-pixel chip-8
					   (+ (vx chip-8 vx) x)
					   (+ (vx chip-8 vy) y)
					   b))
		      (setf vf 1)))
	finally (setf (vx chip-8 #xf) vf)))

;; Fx1E - ADD I, Vx
;; Set I = I + Vx.
;; The values of I and Vx are added, and the results are stored in I.
(defun op-FX1E (chip-8 &key vx &allow-other-keys)
  (setf (index chip-8)
	(+ (index chip-8)
	   (vx chip-8 vx))))

;; Fx33 - LD B, Vx
;; Store BCD representation of Vx in memory locations I, I+1, and I+2.
;; The interpreter takes the decimal value of Vx, and places the hundreds digit in memory at location in I, the tens digit at location I+1, and the ones digit at location I+2.
(defun op-FX33 (chip-8 &key vx &allow-other-keys)
  (let* ((n (vx chip-8 vx))
	 (digits (reverse
		  (loop repeat 3
			collect (mod n 10)
			do (setf n (truncate (/ n 10)))))))
    (loop for digit in digits
	  for i from 0
	  do (setf (memory-at chip-8 (+ i (index chip-8)))
		   digit))))

;; Fx55 - LD [I], Vx
;; Store registers V0 through Vx in memory starting at location I.
;; The interpreter copies the values of registers V0 through Vx into memory, starting at the address in I.
(defun op-FX55 (chip-8 &key vx &allow-other-keys)
  (loop for o from 0 to vx
	do (setf (memory-at chip-8 (+ (index chip-8) o))
		 (vx chip-8 o))))

;; Fx65 - LD Vx, [I]
;; Read registers V0 through Vx from memory starting at location I.
;; The interpreter reads values from memory starting at location I into registers V0 through Vx.
(defun op-FX65 (chip-8 &key vx &allow-other-keys)
  (loop for o from 0 to vx
	do (setf (vx chip-8 o)
		 (memory-at chip-8 (+ (index chip-8) o)))))

(defun execute (chip-8 uint16)
  (let ((dins (decode uint16)))
    (destructuring-bind (&key opcode vx vy nnn &allow-other-keys) dins
      (funcall (intern (concatenate 'string "OP-" opcode) :chip-8/core)
		chip-8
		:vx vx
		:vy vy
		:nnn nnn))))

(defun step-program (rom-file &key chip-8)
  (load-rom chip-8 rom-file)
  (reset-pc chip-8)
  (step chip-8))

(defun step (chip-8)
  (let* ((uint16 (fetch-instruction chip-8)))
    ;;(format t "instruction: 0x~4,'0X ~s ~%" uint16 (decode uint16))
    (execute chip-8 uint16)
    ;;(print-display (display chip-8))
    ))

(defun run-program (rom-file &key chip-8)
  (load-rom chip-8 rom-file)
  (reset-pc chip-8)
  (loop do (step chip-8)))

