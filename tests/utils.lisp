(uiop:define-package #:chip-8/tests/utils
  (:use #:cl)
  (:shadow #:byte)
  (:mix #:rove
	#:chip-8/utils))

(in-package #:chip-8/tests/utils)

(deftest utils
  (testing "uint4s"
    (let ((uint4 #b1010111100000101))
      (ok (= #b1010 (uint4-at uint4 0)))
      (ok (= #b1111 (uint4-at uint4 1)))
      (ok (= #b0000 (uint4-at uint4 2)))
      (ok (= #b0101 (uint4-at uint4 3)))))


  (testing "uint2s"
    (ok (equal (uint2s #b10101010)
	       (list 1 0 1 0 1 0 1 0)))
    (ok (equal (uint2s #b01010101)
	       (list 0 1 0 1 0 1 0 1)))
    (ng (equal (uint2s #b10101010)
	       (list 0 1 0 1 0 1 0 1)))))
