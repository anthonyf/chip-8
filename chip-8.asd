(defsystem "chip-8"
  :version "0.0.1"
  :author ""
  :license ""
  :depends-on (;;#:sdl2
	       #:alexandria
	       #:serapeum)
  :serial t
  :components ((:module "src"
                :components
                ((:file "utils")
		 (:file "core")
		 (:file "disassembler")
		 (:file "main"))))
  :description ""
  :in-order-to ((test-op (test-op "chip-8/tests"))))


(defsystem "chip-8/clog"
  :depends-on (:chip-8
	       :clog)
  :serial t
  :components ((:module "src"
		:components
		((:module "clog"
		  :components
		  ((:file "main")))))))

(defsystem "chip-8/ncurses"
  :depends-on (:chip-8
	       :cl-charms)
  :serial t
  :components ((:module "src"
		:components
		((:module "ncurses"
		  :components ((:file "display")
			       (:file "main")))))))

(defsystem "chip-8/tests"
  :author ""
  :license ""
  :depends-on ("chip-8"
               "rove")
  :serial t
  :components ((:module "tests"
                :components
                ((:file "utils")
		 (:file "core")
		 (:file "main"))))
  :description "Test system for chip-8"
  :perform (test-op (op c) (symbol-call :rove :run c)))
