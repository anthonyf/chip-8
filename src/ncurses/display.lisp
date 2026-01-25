(uiop:define-package #:chip-8/ncurses/display
  (:use #:cl)
  (:shadowing-import-from #:chip-8 #:step)
  (:mix #:chip-8
	#:charms)
  (:local-nicknames (#:ll #:charms/ll))
  (:export #:run-with-ncurses
	   #:ncurses-display))

(in-package #:chip-8/ncurses/display)

;; Primary dimensions (content areas, not including borders)
(defparameter +graphics-width+ 64)
(defparameter +graphics-height+ 32)
(defparameter +right-panel-width+ 28)
(defparameter +registers-height+ 8)
(defparameter +stack-height+ 5)
(defparameter +menu-bar-height+ 1)
(defparameter +border-width+ 1)

;; Derived positions (accounting for borders)
(defparameter +graphics-x+ +border-width+)
(defparameter +graphics-y+ +border-width+)
(defparameter +right-panel-x+ (+ +border-width+ +graphics-width+ +border-width+))
(defparameter +registers-y+ +border-width+)
(defparameter +stack-y+ (+ +registers-y+ +registers-height+ +border-width+))
(defparameter +disassembly-y+ (+ +stack-y+ +stack-height+ +border-width+))
(defparameter +disassembly-height+ (- +graphics-height+ +registers-height+ +stack-height+ 2))
(defparameter +menu-bar-y+ (+ +border-width+ +graphics-height+ +border-width+))
(defparameter +menu-bar-x+ +border-width+)

;; Total dimensions (including borders)
(defparameter +min-width+ (+ +border-width+ +graphics-width+ +border-width+
                             +right-panel-width+ +border-width+))
(defparameter +min-height+ (+ +border-width+ +graphics-height+ +border-width+
                              +menu-bar-height+ +border-width+))
(defparameter +menu-bar-width+ (- +min-width+ (* 2 +border-width+)))

;; Box-drawing characters (ASCII for compatibility)
(defparameter +box-horizontal+ #\-)
(defparameter +box-vertical+ #\|)
(defparameter +box-top-left+ #\+)
(defparameter +box-top-right+ #\+)
(defparameter +box-bottom-left+ #\+)
(defparameter +box-bottom-right+ #\+)
(defparameter +box-tee-right+ #\+)
(defparameter +box-tee-left+ #\+)
(defparameter +box-tee-down+ #\+)
(defparameter +box-tee-up+ #\+)
(defparameter +box-cross+ #\+)

;; Color pair IDs
(defconstant +color-pair-foreground+ 1)
(defconstant +color-pair-background+ 2)
(defconstant +color-pair-text+ 3)

;; Configurable colors (use ncurses color constants)
;; Available: COLOR_BLACK, COLOR_RED, COLOR_GREEN, COLOR_YELLOW,
;;            COLOR_BLUE, COLOR_MAGENTA, COLOR_CYAN, COLOR_WHITE
(defparameter *foreground-color* ll:COLOR_WHITE)
(defparameter *background-color* ll:COLOR_BLACK)

(defclass ncurses-display ()
  ())

;; Window for the main 64x32 graphics display
(defvar *graphics-window* nil)

;; Window for the menu bar
(defvar *menu-window* nil)

;; Window for the registers panel
(defvar *registers-window* nil)

;; Window for the stack panel
(defvar *stack-window* nil)

;; Window for the disassembly panel
(defvar *disassembly-window* nil)

;; Emulator running state (nil = paused, t = running)
(defvar *running-p* nil)

(defun init-colors ()
  "Initialize color pairs for display."
  (ll:start-color)
  ;; Foreground pair: foreground color on foreground color (solid block)
  (ll:init-pair +color-pair-foreground+ *foreground-color* *foreground-color*)
  ;; Background pair: background color on background color (solid block)
  (ll:init-pair +color-pair-background+ *background-color* *background-color*)
  ;; Text pair: foreground text on background (for text panels)
  (ll:init-pair +color-pair-text+ *foreground-color* *background-color*))

(defun draw-frame ()
  "Draw the frame around all windows using box-drawing characters."
  (let ((right-edge (1- +min-width+))
        (bottom-edge (1- +min-height+))
        (separator-x (+ +graphics-width+ +border-width+))
        (menu-separator-y (+ +graphics-height+ +border-width+))
        (stack-separator-y (1- +stack-y+))
        (disassembly-separator-y (1- +disassembly-y+)))
    ;; Top border
    (ll:mvaddstr 0 0 (string +box-top-left+))
    (loop for x from 1 below separator-x
          do (ll:mvaddstr 0 x (string +box-horizontal+)))
    (ll:mvaddstr 0 separator-x (string +box-tee-down+))
    (loop for x from (1+ separator-x) below right-edge
          do (ll:mvaddstr 0 x (string +box-horizontal+)))
    (ll:mvaddstr 0 right-edge (string +box-top-right+))
    ;; Left and right borders for graphics/panels area
    (loop for y from 1 below menu-separator-y
          do (ll:mvaddstr y 0 (string +box-vertical+))
             (ll:mvaddstr y separator-x (string +box-vertical+))
             (ll:mvaddstr y right-edge (string +box-vertical+)))
    ;; Horizontal separator between registers and stack (right panel only)
    (ll:mvaddstr stack-separator-y separator-x (string +box-tee-right+))
    (loop for x from (1+ separator-x) below right-edge
          do (ll:mvaddstr stack-separator-y x (string +box-horizontal+)))
    (ll:mvaddstr stack-separator-y right-edge (string +box-tee-left+))
    ;; Horizontal separator between stack and disassembly (right panel only)
    (ll:mvaddstr disassembly-separator-y separator-x (string +box-tee-right+))
    (loop for x from (1+ separator-x) below right-edge
          do (ll:mvaddstr disassembly-separator-y x (string +box-horizontal+)))
    (ll:mvaddstr disassembly-separator-y right-edge (string +box-tee-left+))
    ;; Menu bar separator (with tee-up where vertical divider ends)
    (ll:mvaddstr menu-separator-y 0 (string +box-tee-right+))
    (loop for x from 1 below separator-x
          do (ll:mvaddstr menu-separator-y x (string +box-horizontal+)))
    (ll:mvaddstr menu-separator-y separator-x (string +box-tee-up+))
    (loop for x from (1+ separator-x) below right-edge
          do (ll:mvaddstr menu-separator-y x (string +box-horizontal+)))
    (ll:mvaddstr menu-separator-y right-edge (string +box-tee-left+))
    ;; Left and right borders for menu bar area
    (loop for y from (1+ menu-separator-y) below bottom-edge
          do (ll:mvaddstr y 0 (string +box-vertical+))
             (ll:mvaddstr y right-edge (string +box-vertical+)))
    ;; Bottom border
    (ll:mvaddstr bottom-edge 0 (string +box-bottom-left+))
    (loop for x from 1 below right-edge
          do (ll:mvaddstr bottom-edge x (string +box-horizontal+)))
    (ll:mvaddstr bottom-edge right-edge (string +box-bottom-right+))
    (ll:wnoutrefresh ll:*stdscr*)))

(defun terminal-size-ok-p ()
  "Returns T if terminal is at least 64x32, NIL otherwise."
  (and (>= (ll:getmaxx ll:*stdscr*) +min-width+)
       (>= (ll:getmaxy ll:*stdscr*) +min-height+)))

(defun display-size-warning ()
  "Display terminal size warning message."
  (let ((width (ll:getmaxx ll:*stdscr*))
        (height (ll:getmaxy ll:*stdscr*)))
    (clear-window *standard-window*)
    (move-cursor *standard-window* 0 0)
    (write-string-at-cursor *standard-window*
                            (format nil "Terminal too small: ~dx~d (need ~dx~d)"
                                    width height +min-width+ +min-height+))
    (refresh-window *standard-window*)))

(defun check-terminal-size ()
  "Check if terminal is at least 64x32. Returns T if OK, NIL if too small.
   Displays error and waits for keypress before returning NIL."
  (if (terminal-size-ok-p)
      t
      (progn
        (display-size-warning)
        (move-cursor *standard-window* 0 1)
        (write-string-at-cursor *standard-window* "Press any key to exit.")
        (refresh-window *standard-window*)
        (disable-non-blocking-mode *standard-window*)
        (get-char *standard-window*)
        nil)))

(defun run-with-ncurses (rom-file)
  (let* ((display (make-instance 'ncurses-display))
	 (chip-8 (make-instance 'chip-8 :display display)))
    (with-curses ()
      (disable-echoing)
      (enable-raw-input :interpret-control-characters t)
      (init-colors)
      ;; Set background color for the entire screen
      (ll:wbkgd ll:*stdscr* (ll:color-pair +color-pair-text+))
      (ll:clear)
      (unless (check-terminal-size)
        (return-from run-with-ncurses))
      ;; Draw the frame first
      (draw-frame)
      ;; Create graphics window (height, width, y, x) inside the frame
      (setf *graphics-window* (ll:newwin +graphics-height+ +graphics-width+ +graphics-y+ +graphics-x+))
      ;; Create registers window inside the frame
      (setf *registers-window* (ll:newwin +registers-height+ +right-panel-width+ +registers-y+ +right-panel-x+))
      (ll:wbkgd *registers-window* (ll:color-pair +color-pair-text+))
      ;; Create stack window inside the frame
      (setf *stack-window* (ll:newwin +stack-height+ +right-panel-width+ +stack-y+ +right-panel-x+))
      (ll:wbkgd *stack-window* (ll:color-pair +color-pair-text+))
      ;; Create disassembly window inside the frame
      (setf *disassembly-window* (ll:newwin +disassembly-height+ +right-panel-width+ +disassembly-y+ +right-panel-x+))
      (ll:wbkgd *disassembly-window* (ll:color-pair +color-pair-text+))
      ;; Create menu bar window inside the frame
      (setf *menu-window* (ll:newwin +menu-bar-height+ +menu-bar-width+ +menu-bar-y+ +menu-bar-x+))
      (ll:wbkgd *menu-window* (ll:color-pair +color-pair-text+))
      (enable-non-blocking-mode *standard-window*)
      ;; Start running
      (setf *running-p* t)
      (unwind-protect
           (progn
             ;; Load ROM and initialize
             (load-rom chip-8 rom-file)
             (reset-pc chip-8)
             ;; Draw initial UI
             (draw-ui display chip-8)
             ;; Main loop
             (loop :named driver-loop
                   :for c := (get-char *standard-window* :ignore-error t)
                   :do (progn
                         (case c
                           ((nil) nil)
                           ((#\q #\Q) (return-from driver-loop))
                           ((#\s #\S) (setf *running-p* nil)
                                      (step chip-8))
                           ((#\c #\C) (setf *running-p* t))
                           ((#\p #\P) (setf *running-p* nil))
                           ((#\r #\R) (setf *running-p* nil)
                                      (load-rom chip-8 rom-file)
                                      (reset-pc chip-8)
                                      (reset-state chip-8)
                                      (clear-display chip-8)))
                         (when *running-p*
                           (step chip-8))
			 (draw-ui display chip-8))))
        ;; Cleanup
        (when *registers-window*
          (ll:delwin *registers-window*)
          (setf *registers-window* nil))
        (when *stack-window*
          (ll:delwin *stack-window*)
          (setf *stack-window* nil))
        (when *disassembly-window*
          (ll:delwin *disassembly-window*)
          (setf *disassembly-window* nil))
        (when *menu-window*
          (ll:delwin *menu-window*)
          (setf *menu-window* nil))
        (when *graphics-window*
          (ll:delwin *graphics-window*)
          (setf *graphics-window* nil))))))

(defun draw-ui (display chip-8)
  "Draw the entire UI: graphics, registers, stack, disassembly, and menu bar."
  (draw-screen display chip-8)
  (draw-registers chip-8)
  (draw-stack chip-8)
  (draw-disassembly chip-8)
  (draw-menu-bar)
  ;; Single screen update for all windows
  (ll:doupdate))

(defun draw-menu-bar ()
  "Draw the menu bar with keyboard shortcuts."
  (ll:werase *menu-window*)
  (ll:wmove *menu-window* 0 0)
  (ll:waddstr *menu-window*
              (format nil " [q]uit  ~a  [s]tep  [r]eset"
                      (if *running-p* "[p]ause" "[c]ontinue")))
  ;; Right-justified status
  (let ((status (if *running-p* "Running" "Paused")))
    (ll:wmove *menu-window* 0 (- +menu-bar-width+ (length status) 1))
    (ll:waddstr *menu-window* status))
  (ll:wnoutrefresh *menu-window*))

(defun draw-registers (chip-8)
  "Draw the registers panel."
  ;; Header
  (ll:wmove *registers-window* 0 0)
  (ll:waddstr *registers-window* " == Registers =============")
  ;; V registers in 4 columns
  (loop for row from 0 below 4
        do (ll:wmove *registers-window* (1+ row) 0)
           (ll:waddstr *registers-window*
                       (format nil " V~X:~2,'0X  V~X:~2,'0X  V~X:~2,'0X  V~X:~2,'0X"
                               row (vx chip-8 row)
                               (+ row 4) (vx chip-8 (+ row 4))
                               (+ row 8) (vx chip-8 (+ row 8))
                               (+ row 12) (vx chip-8 (+ row 12)))))
  ;; Blank line
  (ll:wmove *registers-window* 5 0)
  (ll:waddstr *registers-window* "")
  ;; I and PC
  (ll:wmove *registers-window* 6 0)
  (ll:waddstr *registers-window*
              (format nil " I:~4,'0X   PC:~4,'0X" (index chip-8) (pc chip-8)))
  ;; DT and ST
  (ll:wmove *registers-window* 7 0)
  (ll:waddstr *registers-window*
              (format nil " DT:~2,'0X    ST:~2,'0X" (delay-timer chip-8) (sound-timer chip-8)))
  (ll:wnoutrefresh *registers-window*))

(defun draw-stack (chip-8)
  "Draw the stack panel."
  ;; Header with current SP
  (ll:wmove *stack-window* 0 0)
  (ll:waddstr *stack-window* (format nil " == Stack (SP:~X) ==========" (sp chip-8)))
  ;; Stack entries in 4 columns, 4 rows
  ;; Format: 0:0000 4:0000 8:0000 C:0000
  ;;         1:0000 5:0000 9:0000 D:0000
  ;;         2:0000 6:0000 A:0000 E:0000
  ;;         3:0000 7:0000 B:0000 F:0000
  (loop for row from 0 below 4
        do (ll:wmove *stack-window* (1+ row) 0)
           (ll:waddstr *stack-window*
                       (format nil "~A~X:~4,'0X~A~X:~4,'0X~A~X:~4,'0X~A~X:~4,'0X"
                               (if (= (sp chip-8) row) ">" " ")
                               row (aref (stack chip-8) row)
                               (if (= (sp chip-8) (+ row 4)) ">" " ")
                               (+ row 4) (aref (stack chip-8) (+ row 4))
                               (if (= (sp chip-8) (+ row 8)) ">" " ")
                               (+ row 8) (aref (stack chip-8) (+ row 8))
                               (if (= (sp chip-8) (+ row 12)) ">" " ")
                               (+ row 12) (aref (stack chip-8) (+ row 12)))))
  (ll:wnoutrefresh *stack-window*))

(defun draw-disassembly (chip-8)
  "Draw the disassembly panel showing instructions around PC."
  (ll:werase *disassembly-window*)
  ;; Header
  (ll:wmove *disassembly-window* 0 0)
  (ll:waddstr *disassembly-window* " == Disassembly =========")
  ;; Show instructions around PC
  (let* ((current-pc (pc chip-8))
         (display-lines (1- +disassembly-height+))
         (start-addr (max +program-start+ (- current-pc 4))))
    (loop for row from 0 below display-lines
          for addr = (+ start-addr (* row 2))
          while (< addr #x1000)
          do (ll:wmove *disassembly-window* (1+ row) 0)
             (let* ((uint16 (logior (ash (memory-at chip-8 addr) 8)
                                    (memory-at chip-8 (1+ addr))))
                    (decoded (decode uint16))
                    (diss (or (getf decoded :diss) "???"))
                    (marker (if (= addr current-pc) ">" " ")))
               (ll:waddstr *disassembly-window*
                           (format nil "~A~3,'0X: ~4,'0X ~A" marker addr uint16 diss)))))
  (ll:wnoutrefresh *disassembly-window*))

(defun draw-pixel (x y color)
  (let ((color-pair (if (= 1 color)
                        +color-pair-foreground+
                        +color-pair-background+)))
    (ll:wattron *graphics-window* (ll:color-pair color-pair))
    (ll:wmove *graphics-window* y x)
    (ll:waddch *graphics-window* (char-code #\Space))
    (ll:wattroff *graphics-window* (ll:color-pair color-pair))))

(defmethod draw-screen ((display ncurses-display) chip-8)
  (loop for y from 0 below 32
        do (loop for x from 0 below 64
                 do (draw-pixel x y (pixels chip-8 x y))))
  (ll:wnoutrefresh *graphics-window*))
