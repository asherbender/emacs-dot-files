;; early-init.el --- Early init file -*- lexical-binding: t; -*-

;; -----------------------------------------------------------------------------
;; Garbage Collection & Memory
;; -----------------------------------------------------------------------------

;; Reduce the amount of garbage collection during startup. See:
;;
;;     https://www.gnu.org/software/emacs/manual/html_node/elisp/Garbage-Collection.html
;;
(setq gc-cons-threshold most-positive-fixnum)
(setq gc-cons-percentage 0.6)

;; Reinstate garbage collection after startup
(add-hook 'emacs-startup-hook
          (lambda ()
            (setq gc-cons-threshold (* 16 1000 1000)) ; 16MB
            (setq gc-cons-percentage 0.1)))

;; Defer garbage collection when the minibuffer is active. This prevents GC
;; stutters while actively typing commands or searching.
(defun defer-garbage-collection-h ()
  (setq gc-cons-threshold most-positive-fixnum))

(defun restore-garbage-collection-h ()
  ;; Defer it so that cleaning up the minibuffer or its results doesn't happen
  ;; immediately after the user has finished typing.
  (run-at-time
   1 nil (lambda () (setq gc-cons-threshold (* 16 1000 1000)))))

(add-hook 'minibuffer-setup-hook #'defer-garbage-collection-h)
(add-hook 'minibuffer-exit-hook #'restore-garbage-collection-h)


;; -----------------------------------------------------------------------------
;; File I/O & Package Loading
;; -----------------------------------------------------------------------------

;; Prevent Emacs from evaluating regexes for compressed files during
;; startup. Docs:
;;
;;     Alist of elements (REGEXP . HANDLER) for file names handled specially.
;;     If a file name matches REGEXP, all I/O on that file is done by calling
;;     HANDLER.  If a file name matches more than one handler, the handler whose
;;     match starts last in the file name gets precedence. The function
;;     ‘find-file-name-handler’ checks this list for a handler for its argument.
;;
;;     HANDLER should be a function.  The first argument given to it is the name
;;     of the I/O primitive to be handled; the remaining arguments are the
;;     arguments that were passed to that primitive.  For example, if you do
;;     (file-exists-p FILENAME) and FILENAME is handled by HANDLER, then HANDLER
;;     is called like this:
;;
;;       (funcall HANDLER 'file-exists-p FILENAME)
;;
;;     Note that HANDLER must be able to handle all I/O primitives; if it has
;;     nothing special to do for a primitive, it should reinvoke the primitive
;;     to handle the operation "the usual way".  See Info node ‘(elisp)Magic
;;     File Names’ for more details.
;;
(defvar my-saved-file-name-handler-alist file-name-handler-alist)
(setq file-name-handler-alist nil)

;; Skip loading system-wide site-lisp files to save disk reads. Docs:
;;
;;     File containing site-wide run-time initializations.  This file is loaded
;;     at run-time before ‘user-init-file’.  It contains inits that need to be
;;     in place for the entire site, but which, due to their higher incidence of
;;     change, don’t make sense to put into Emacs’s dump file.  Thus, the
;;     run-time load order is: 1. file described in this variable, if non-nil;
;;     2. ‘early-init-file’, 3. ‘user-init-file’; 4. ‘default.el’.
;;
;;     Don’t use the ‘site-start.el’ file for things some users may not like.
;;     Put them in ‘default.el’ instead, so that users can more easily override
;;     them.  Users can prevent loading ‘default.el’ with the ‘-q’ option or by
;;     setting ‘inhibit-default-init’ in their own init files, but inhibiting
;;     ‘site-start.el’ requires ‘--no-site-file’, which is less convenient.
;;
(setq site-run-file nil)

;; Restrict load suffixes to speed up package searches during startup. Docs:
;;
;;     List of suffixes for Emacs Lisp files and dynamic modules. This list
;;     includes suffixes for both compiled and source Emacs Lisp files. This
;;     list should not include the empty string.  ‘load’ and related functions
;;     try to append these suffixes, in order, to the specified file name if a
;;     suffix is allowed or required.
;;
(defvar default-load-suffixes load-suffixes)
(setq load-suffixes '(".elc" ".el"))

;; Prefer newer compiled files to avoid unnecessary timestamp checks and loading
;; stale files. Docs:
;;
;;     Non-nil means ‘load’ prefers the newest version of a file. This applies
;;     when a filename suffix is not explicitly specified and ‘load’ is trying
;;     various possible suffixes (see ‘load-suffixes’ and
;;     ‘load-file-rep-suffixes’).  Normally, it stops at the first file that
;;     exists unless you explicitly specify one or the other.  If this option is
;;     non-nil, it checks all suffixes and uses whichever file is newest.
;;
(setq load-prefer-newer t)

;; Disable package.el in favor of use-package or straight.el
;; Prevent Emacs from automatically making packages available at startup. See:
;;
;;     https://www.gnu.org/software/emacs/manual/html_node/emacs/Package-Installation.html
;;
;; Docs:
;;
;;     Whether to make installed packages available when Emacs starts.  If
;;     non-nil, packages are made available before reading the init file (but
;;     after reading the early init file).  This means that if you wish to set
;;     this variable, you must do so in the early init file.  Regardless of the
;;     value of this variable, packages are not made available if
;;     ‘user-init-file’ is nil (e.g. Emacs was started with "-q").
;;
;;     Even if the value is nil, you can type M-x package-initialize to make
;;     installed packages available at any time, or you can call
;;     (package-activate-all) in your init-file.
;;
;;     Note that this variable must be set to a non-default value in your
;;     early-init file, as the variable’s value is used before loading the
;;     regular init file.  Therefore, if you customize it via Customize, you
;;     should save your customized setting into your ‘early-init-file’.
;;
(setq package-enable-at-startup nil)
(setq package-quickstart nil)


;; -----------------------------------------------------------------------------
;; User Interface & Frames
;; -----------------------------------------------------------------------------

;; Disable UI elements early to reduce load time and prevent flashing.
;; Modifying default-frame-alist prevents them from being created in the first
;; place.
(push '(menu-bar-lines . 0) default-frame-alist)
(push '(tool-bar-lines . 0) default-frame-alist)
(push '(vertical-scroll-bars . nil) default-frame-alist)
(menu-bar-mode -1)
(tool-bar-mode -1)
(scroll-bar-mode -1)
(tooltip-mode -1)

;; Disable implied frame resizing for simpler rendering. See:
;;
;;     https://www.gnu.org/software/emacs/manual/html_node/elisp/Implied-Frame-Resizing.html
;;
(setq frame-inhibit-implied-resize t)

;; Turn off cursors in non-selected windows to reduce rendering. See:
;;
;;     https://www.gnu.org/software/emacs/manual/html_node/emacs/Cursor-Display.html
;;
(setq-default cursor-in-non-selected-windows nil)


;; -----------------------------------------------------------------------------
;; Rendering, Display & Scrolling
;; -----------------------------------------------------------------------------

;; Speed up rendering by disabling bidirectional text reordering for
;; left-to-right code. Docs:
;;
;;     Non-nil means inhibit the Bidirectional Parentheses Algorithm.  Disabling
;;     the BPA makes redisplay faster, but might produce incorrect display
;;     reordering of bidirectional text with embedded parentheses and other
;;     bracket characters whose ‘paired-bracket’ Unicode property is non-nil,
;;     see ‘get-char-code-property’.
;;
(setq-default bidi-display-reordering 'left-to-right
              bidi-paragraph-direction 'left-to-right)
(setq-default bidi-inhibit-bpa t)

;; Inhibit compacting font caches (prevents micro-stuttering during
;; scrolling/rendering). Docs:
;;
;;     If non-nil, don’t compact font caches during GC. Some large fonts cause
;;     lots of consing and trigger GC.  If they are removed from the font
;;     caches, they will need to be opened again during redisplay, which slows
;;     down redisplay.  If you see font-related delays in displaying some
;;     special characters, and cannot switch to a smaller font for those
;;     characters, set this variable non-nil.
;;
;;     Disabling compaction of font caches might enlarge the Emacs memory
;;     footprint in sessions that use lots of different fonts.
;;
(setq inhibit-compacting-font-caches t)

;; Prioritise scroll speed over precise display computations during rapid
;; scrolling. Docs:
;;
;;     When non-nil, accelerate scrolling operations.  This comes into play when
;;     scrolling rapidly over previously unfontified buffer regions.  Only those
;;     portions of the buffer which are actually going to be displayed get
;;     fontified.
;;
;;     Note that this optimization can cause the portion of the buffer displayed
;;     after a scrolling operation to be somewhat inaccurate.
;;
(setq-default fast-but-imprecise-scrolling t)

;; Don't waste time on syntax highlighting (fontification) if there is pending
;; user input. Docs:
;;
;;     Skip ‘fontification_functions‘ when there is input pending.  If non-nil
;;     and there was input pending at the beginning of the command, the
;;     ‘fontification_functions‘ hook is not run.  This usually does not affect
;;     the display because redisplay is completely skipped anyway if input was
;;     pending, but it can make scrolling smoother by avoiding unnecessary
;;     fontification.
;;
;;     It is similar to ‘fast-but-imprecise-scrolling’ with similar tradeoffs,
;;     but with the advantage that it should only affect the behavior when Emacs
;;     has trouble keeping up with the incoming input rate.
;;
(setq-default redisplay-skip-fontification-on-input t)

;; Scroll conservatively to avoid sudden "re-centering" frame jumps. Docs:
;;
;;     Scroll up to this many lines, to bring point back on screen.  If point
;;     moves off-screen, redisplay will scroll by up to ‘scroll-conservatively’
;;     lines in order to bring point just barely onto the screen again.  If that
;;     cannot be done, then redisplay recenters point as usual.
;;
;;     If the value is greater than 100, redisplay will never recenter point,
;;     but will always scroll just enough text to bring point into view, even if
;;     you move far away.
;;
;;     A value of zero means always recenter point if it moves off screen.
;;
(setq-default scroll-conservatively 101)

;; Delay idle redraws by 500ms to avoid constant, redundant redraw cycles during
;; fast typing.
(setq idle-update-delay 0.5)


;; -----------------------------------------------------------------------------
;; Processes, Compilation
;; -----------------------------------------------------------------------------

;; Increase the amount of data Emacs reads from processes.
;;
;;     Maximum number of bytes to read from subprocess in a single chunk.
;;     Enlarge the value only if the subprocess generates very large (megabytes)
;;     amounts of data in one go.
;;
(setq read-process-output-max (* 1024 1024)) ; 1MB

;; Silence async native compilation warnings during startup to avoid flashing
;; buffers. Docs:
;;
;;     Whether to report warnings and errors from asynchronous native
;;     compilation.
;;
;;     When native compilation happens asynchronously, it can produce warnings
;;     and errors, some of which might not be emitted by a byte-compilation.
;;     The typical case for that is native-compiling a file that is missing some
;;     ‘require’ of a necessary feature, while having it already loaded into the
;;     environment when byte-compiling.
;;
;;     As asynchronous native compilation always starts from a pristine
;;     environment, it is more sensitive to such omissions, and might be unable
;;     to compile such Lisp source files correctly.
;;
;;     Set this variable to nil to suppress warnings altogether, or to the
;;     symbol ‘silent’ to log warnings but not pop up the *Warnings* buffer.
;;
(setq native-comp-async-report-warnings-errors 'silent)

;; -----------------------------------------------------------------------------
;; Remote Files
;; -----------------------------------------------------------------------------

;; Inhibit locking and auto-saving of remote files (prevents TRAMP hangs over
;; SSH).
(setq remote-file-name-inhibit-locks t)
(setq remote-file-name-inhibit-auto-save t)


;; -----------------------------------------------------------------------------
;; Startup Buffers
;; -----------------------------------------------------------------------------

;; Disable *scratch* buffer message to reduce rendering. See:
;;
;;     https://www.gnu.org/software/emacs/manual/html_node/emacs/Lisp-Interaction.html
;;
(setq initial-scratch-message nil)

;; Make the initial buffer load faster by setting its mode to fundamental-mode
(customize-set-variable 'initial-major-mode 'fundamental-mode)


;; -----------------------------------------------------------------------------
;; macOS / Platform Specific
;; -----------------------------------------------------------------------------

;; Skip parsing NS-specific command line options on macOS to speed up boot.
(when (eq system-type 'darwin)
  (setq command-line-ns-option-alist nil))


;; -----------------------------------------------------------------------------
;; Backup and Auto-Save Redirection
;; -----------------------------------------------------------------------------

;; Define directories early (so they are active before any files are
;; tangled/written).
(defvar user-emacs-auto-directory (expand-file-name "auto/" user-emacs-directory))
(defvar user-emacs-auto-backup (expand-file-name "backup/" user-emacs-auto-directory))
(defvar user-emacs-auto-save (expand-file-name "auto-save/" user-emacs-auto-directory))

;; Ensure the directories exist.
(unless (file-directory-p user-emacs-auto-backup)
  (make-directory user-emacs-auto-backup t))
(unless (file-directory-p user-emacs-auto-save)
  (make-directory user-emacs-auto-save t))

;; Route ALL backups (using ".*" to match any file path recursively) to our
;; backup folder.
(setq backup-directory-alist `((".*" . ,user-emacs-auto-backup)))

;; Route ALL auto-saves recursively to our auto-save folder.
(setq auto-save-file-name-transforms `((".*" ,user-emacs-auto-save t)))

;; Consolidate the auto-save-list file index into the auto-save directory.
(setq auto-save-list-file-prefix (expand-file-name ".saves-" user-emacs-auto-save))
