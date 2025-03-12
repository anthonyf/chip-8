(uiop:define-package #:chip-8/tests/utils
  (:use #:cl)
  (:mix #:rove
	#:chip-8/utils))

(in-package #:chip-8/tests/utils)

(deftest utils
  (testing "nibbles"
    (let ((nibble #b1010111100000101))
      (ok (= #b1010 (nibble-at nibble 0)))
      (ok (= #b1111 (nibble-at nibble 1)))
      (ok (= #b0000 (nibble-at nibble 2)))
      (ok (= #b0101 (nibble-at nibble 3)))))
  )
