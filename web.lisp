
(sb-ext:restrict-compiler-policy 'debug 3)
(load "../jscl/jscl.lisp")
(jscl:bootstrap)
(jscl:compile-application '("src/utils.lisp"
			    "src/core.lisp"
			    "src/disassembler.lisp"
			    "src/main.lisp")
			  "web/chip-8.js")
