# chip8

A CHIP-8, SUPER-CHIP and XO-CHIP emulator with a debugger, written in Common
Lisp. It comes with XO-Lisp, a small Lisp that compiles to XO-CHIP programs.
The same code runs in a desktop window and in a browser.

- **[Play in the browser](https://anthonyf.github.io/chip-8/)**: a gallery
  of games and test ROMs. You can also open a ROM file of your own.
- **[Write a program](https://anthonyf.github.io/chip-8/edit.html)**: an
  XO-Lisp editor beside the emulator. The compiler runs in the page.
  [Snake](https://anthonyf.github.io/chip-8/edit.html?example=snake),
  [Swarm](https://anthonyf.github.io/chip-8/edit.html?example=swarm) and
  [Text](https://anthonyf.github.io/chip-8/edit.html?example=text) are
  there to read and change.
- **[The ROMs](roms/)**: eight [test ROMs](roms/README.md) and 22
  [XO-CHIP games and demos](roms/xo-chip/).

![Chicken Scratch](web/shots/chickenScratch.png)
![Skyward](web/shots/skyward.png)
![Super NeatBoy](web/shots/superneatboy.png)

## Setup

You need [SBCL](https://www.sbcl.org) and
[ocicl](https://github.com/ocicl/ocicl) (run `ocicl setup` once). The
desktop window also needs GLFW and OpenAL.

The window, input and sound come from
[lumen](https://github.com/anthonyf/lumen), which ocicl fetches with the
other libraries, at the commit `ocicl.csv` names. To use a checkout of
your own instead, set `LUMEN` to its path. The machine, the
assembler and the XO-Lisp compiler don't use it.

## Run

    sbcl --load run.lisp roms/3-corax+.ch8
    sbcl --load run.lisp roms/8-scrolling.ch8 xo-chip

The second argument is the machine: `chip-8` (the default), `super-chip` or
`xo-chip`.

| Key | What it does |
| --- | --- |
| `1234` `QWER` `ASDF` `ZXCV` | The keypad. It can also be clicked or tapped. |
| Space | Keypad 6, as in Octo |
| Arrows | Keypad 5, 7, 8 and 9, the same as W, A, S and D |
| P | Pause and continue |
| Enter | Run one instruction |
| Backspace | Restart the program |
| L | Show or hide the debugger |
| K | Show or hide the keypad |
| Esc | Quit |

With the debugger and keypad both hidden, the game fills the window.

The debugger shows the registers, the top of the stack, the sprite that `I`
points at, and the program around `PC`. Each row of the listing is two
bytes, drawn as two rows of pixels as well, so sprites stand out from
instructions.

Scrolling the listing pauses the program. Use the wheel, drag it, or press
Page Up and Page Down. It jumps back to `PC` when you continue, step or
reset.

From a REPL:

```lisp
(load "setup.lisp")
(asdf:load-system "chip8/desktop")
(chip8/desktop:run "roms/2-ibm-logo.ch8" :platform :xo-chip :speed 15 :paused t)
```

`:speed` is instructions per sixtieth of a second. Without it, the program
runs at a speed that suits the platform.

## XO-Lisp

XO-Lisp looks like Common Lisp and compiles straight to XO-CHIP
instructions, with no interpreter in the ROM. Two things set it apart from
other Lisps:

- **Static type inference.** The compiler works out the type of every
  variable and expression, so you rarely have to write one.
- **A Rust-style borrow checker.** Every value on the heap has one owner.
  The compiler checks ownership and borrowing, and puts in the code that
  frees each value.

Together they make it a Lisp with no garbage collector, which is what lets
it fit a machine this small.

Try it in the [editor](https://anthonyf.github.io/chip-8/edit.html), or
build a file from the command line:

    sbcl --load tools/xo-lisp.lisp examples/snake.lisp
    sbcl --load run.lisp examples/snake.ch8 xo-chip

### A small program

A dot that the arrow keys move:

```lisp
(in-package #:xo-lisp-user)

(defprogram dot)

(defsprite dot
  "##......"
  "##......")

(defvar *x* 31)
(defvar *y* 15)

(defun draw-dot () (draw dot *x* *y*))

(defun main ()
  (draw-dot)
  (loop
    (draw-dot)                          ; drawing it again erases it
    (cond ((key-down-p 7) (when (> *x* 0) (decf *x*)))
          ((key-down-p 9) (when (< *x* 62) (incf *x*)))
          ((key-down-p 5) (when (> *y* 0) (decf *y*)))
          ((key-down-p 8) (when (< *y* 30) (incf *y*))))
    (draw-dot)
    (wait 1)))

(build-rom "dot.ch8")
```

A program is what is written between `defprogram` and `build-rom`. It has
no function that is called by itself: what is written outside a function
is what the program does, in order, as when Common Lisp loads a file, and
a program read as text ends with a call such as `(main)`. In a file like
this one, which Lisp itself compiles, `build-rom` is that call: it calls
`main`, or the function it is given the name of, so `(main)` is not
written as well. Sprites are written as pictures. `draw`, `key-down-p` and
`wait` are some of the built-in functions for the screen, keys, timers and
sound.

### What the language has

- `defun`, `defvar`, `defconstant`, `defmacro`, `defstruct`, `defsprite`
  and `deffont`
- `let`, `setq`, `if`, `cond`, `case`, `when`, `unless`, `loop`, `dolist`,
  `return-from`, `incf`, `push`, `pop` and the rest of the usual macros
- Integers of 8 and 16 bits, signed and unsigned. Arithmetic that overflows
  its inferred type stops the program, unless you ask it to wrap.
- Lists, structures and arrays on a heap
- Characters and strings. A string is kept in the ROM, and `draw-string`
  draws one in a font that the program defines with `deffont`.
- Functions as values, with `#'name`, `lambda` and `funcall`, and `mapc`,
  `mapcar` and `reduce`
- `asm`, for writing instructions directly
- Tail calls compiled as jumps

There is no recursion. The machine's call stack is sixteen deep, so the
compiler refuses a function that can call itself and shows the loop of
calls.

A program that goes wrong while it runs stops and draws what happened:
out of memory, an index outside its array, a division by zero.

### Ownership

A value on the heap is freed when its owner goes out of scope. Passing a
value to a function lends it. Giving it away is written `(move x)`.

This is from [Swarm](examples/swarm.lisp). Each bug is a structure, kept in
a list:

```lisp
(defstruct bug
  (x 0 :type (unsigned-byte 8))
  (y 0 :type (unsigned-byte 8)))

(defun hatch ()
  "A new bug, somewhere on an edge of the field."
  (let ((bug (if (= 0 (random 2))
                 (make-bug :x (random 92) :y (if (= 0 (random 2)) 0 59))
                 (make-bug :x (if (= 0 (random 2)) 0 91) :y (random 60)))))
    (draw-bug bug)
    (push (move bug) *bugs*)))

(defun step-bug (bug)
  "Move BUG one pixel nearer the ship."
  (declare (mutable bug))
  (draw-bug bug)
  (cond ((< (bug-x bug) *x*) (incf (bug-x bug)))
        ((> (bug-x bug) *x*) (decf (bug-x bug))))
  ...)
```

`hatch` makes a bug, lends it to `draw-bug`, then moves it into the list,
which owns it from then on. `step-bug` borrows a bug and declares that it
will change it. When a shot hits a bug, the code pops it off the list and
doesn't put it back, and it is freed there.

Using a value after moving it is a compile error:

```lisp
(defun hatch ()
  (let ((bug (make-bug :x (random 64) :y 0)))
    (push (move bug) *bugs*)
    (bug-x bug)))
```

```
BUG was moved, and holds nothing now. It was given up at (MOVE BUG).
Use it before that, or put something new in it.
```

### In your own editor

The compiler is an ordinary Common Lisp system:

```lisp
(asdf:load-system "chip8/lisp")
(xo-lisp:compile-program '((defun main () (+ 1 2)) (main)))   ; the ROM, compiled
(xo-lisp:compile-rom "examples/snake.lisp")            ; writes snake.ch8
(xo-lisp:check-text "(defun main () (+ 1 2)) (main)")  ; problems, with lines and columns,
                                                       ; and where the code was made from
```

With that system loaded, compiling an XO-Lisp file or a single definition
in Emacs checks the program, and errors are reported at the form that is
wrong. Loading the file writes the ROM.

[docs/lisp-design.md](docs/lisp-design.md) is the full design, and ends
with what is built and what isn't. [docs/roadmap.md](docs/roadmap.md) is
what comes next.

## Assembler

`chip8:assemble` makes a ROM from a program written as a list:

```lisp
(chip8/desktop:run
 (chip8:assemble
  '((ld v0 10)              ; x
    (ld v1 12)              ; y
    (ld i ball)             ; a label can be used before it is defined
    (ld v2 6)
    (drw v0 v1 4)           ; show the ball
    wait                    ; a symbol by itself is a label
    (sknp v2)               ; skip the next unless key 6 is down
    (jp move)
    (jp wait)
    move
    (drw v0 v1 4)           ; erase it
    (add v0 1)
    (drw v0 v1 4)           ; draw it one to the right
    (jp wait)
    ball
    (bytes #b01100000 #b11110000 #b11110000 #b01100000))))
```

Instructions are written as the debugger shows them, without the commas:
`LD V0, #0A` is `(ld v0 10)` and `DRW V0, V1, 4` is `(drw v0 v1 4)`.
`(bytes ...)` puts bytes in as they are, for sprites and sounds. XO-CHIP's
four-byte load is `(ld i (long address))`.

Pass `:platform` for a SUPER-CHIP or XO-CHIP program. An instruction the
platform lacks is refused, and errors name the form that is wrong.
`chip8:instruction-form` goes the other way, from an instruction's number
to its form.

The assembler, the interpreter and the disassembler all read one table of
instructions, `define-instructions` in `src/machine.lisp`. Since a program
is a list, Lisp is its macro language.

## What it emulates

Three machines, chosen when a program starts:

- `chip-8`: the original, as on the COSMAC VIP, including behaviour that
  later interpreters changed.
- `super-chip`: adds the 128 by 64 screen, scrolling, 16 by 16 sprites, a
  big font and saved flags. It behaves as modern SUPER-CHIP interpreters
  do, not as the HP 48 calculators did.
- `xo-chip`: adds 64 KB of memory, a second drawing plane for four colors,
  scrolling up, saving ranges of registers, and sound patterns with pitch.

A ROM doesn't say which machine it was written for. If a program uses an
instruction that only a later machine has, the emulator stops, names the
machine it needs, and offers to switch and restart. A program too big for
anything but XO-CHIP runs as XO-CHIP. Neither check catches a program that
uses nothing new but expects a later machine's behaviour, so sometimes you
have to choose.

`*platforms*` and the `:on` entries of the instruction table in
`src/machine.lisp` say which instructions each machine has and how the
shared ones differ.

### The XO-CHIP programs

[roms/xo-chip/](roms/xo-chip/) has 22 games and demos from the
[CHIP-8 Community Archive](https://github.com/JohnEarnest/chip8Archive).
`programs.json` there lists each one's speed, quirks and four screen colors,
and the browser gallery uses all three.

On the desktop, give `xo-chip` as the machine. Three programs (Skyward,
Super NeatBoy and Super Octo Track XO) need a quirk changed with
`chip8:set-quirk`. Colors go in `:colors`, a list of four like `"#c7f0d8"`:
dark, first plane, second plane, both.

One difference from Octo: a new sound pattern plays from its first bit
here, where Octo carries on from the bit it had reached. A tune made by
changing the pattern can sound slightly different.

## Build the web pages

    ./build-web.sh

This builds into `build/web/`. It needs
[Clysm](https://github.com/cxxxr/clysm), which compiles Common Lisp to
WebAssembly, cloned as `../clysm` or at the path in `CLYSM`.

There are three pages, in `web/`:

- `index.html`: the gallery.
- `play.html`: the emulator, with buttons for the keypad, the debugger, the
  machine and the speed. Games start with only the game; test ROMs and your
  own files start with the debugger.
- `edit.html`: the editor and the emulator side by side. It checks the
  program as you type and underlines what is wrong. One button compiles and
  runs, another downloads the ROM. Your program is saved in the browser.
  With the debugger shown and the program paused, the form that the
  machine is at is marked in the text, and "Next form" runs to the next
  one.

The editor is [CodeMirror](https://codemirror.net/5/), in
`web/vendor/codemirror/`. `web/xo-lisp-mode.js` adds Lisp indentation.

`sbcl --script tools/shots.lisp` remakes the gallery's pictures in
`web/shots/` by running each program for ten seconds with no window.

`tools/check-clysm.sh` checks that the compiler built by Clysm makes the
same ROMs as it does in SBCL.

## Test

```lisp
(load "setup.lisp")
(asdf:test-system "chip8")
```

This runs the test ROMs without a window and compares the screen with the
pictures in `tests/expected/`, then runs the compiler's tests. After a
change that is meant to alter a picture, call `(chip8/tests:record)` and
look at the difference.

## Layout

- `src/machine.lisp`: the machine. No dependencies.
- `src/assembler.lisp`: the assembler.
- `src/lisp/`: the XO-Lisp compiler.
- `src/game.lisp`: the emulator's screen, debugger and keypad, on lumen.
- `src/desktop.lisp`, `src/web.lisp`: the two ways to start it.
- `examples/`: Snake, Swarm and Text, in XO-Lisp.
- `roms/`: programs other people wrote, under their own licenses.
- `web/`: the browser pages.
- `docs/`: the XO-Lisp design and roadmap.

## License

MIT, in [LICENSE](LICENSE), except:

- `roms/`: the test ROMs are GPL 3 and the XO-CHIP programs are CC0. See
  the READMEs there.
- `web/vendor/codemirror/`: CodeMirror's own MIT license.
