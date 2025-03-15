(uiop:define-package #:chip-8/tests/core
  (:use #:cl)
  (:shadow #:byte)
  (:mix #:rove
	#:chip-8/utils
	#:chip-8/core))

(in-package #:chip-8/tests/core)

(defun test-decode (inst expected-opcode expected-vx expected-vy expected-nnn)
  (testing expected-opcode
    (destructuring-bind (&key opcode vx vy nnn)
	(decode inst)
      (ok (equal expected-opcode opcode))
      (ok (equal expected-vx vx))
      (ok (equal expected-vy vy))
      (ok (equal expected-nnn nnn)))))

(deftest core
  (test-decode #xA1AF "ANNN" nil nil #x1AF)
  (test-decode #x00E0 "00E0" nil nil nil))
