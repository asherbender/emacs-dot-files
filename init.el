;; init.el --- Initialization file. -*- lexical-binding: t; -*-

(when (< emacs-major-version 30)
  (error "Configuration relies on Emacs 30. Detected version %s" emacs-major-version)
)

;; Set location for the asynchronous native compilation *.eln files. See:
;;
;;     https://www.gnu.org/software/emacs/manual/html_node/elisp/Native_002dCompilation-Functions.html
;;
(when (boundp 'native-comp-eln-load-path)
  (startup-redirect-eln-cache
   (expand-file-name (file-name-as-directory "cache/eln") user-emacs-directory)
  )
)

(defun message-center (str width)
  (let*
      (
       (str-length (length str))
       (remaining-width (- width str-length 2))
       (left-padding  (make-string (/ remaining-width 2) ?-))
       (right-padding (make-string (- remaining-width (/ remaining-width 2)) ?-))
       (padded (concat left-padding " " str " " right-padding))
      )
    (message padded)
  )
)

;; Enable debugging during initialisation (disable at end).
(setq debug-on-error t)
(setq debug-on-quit t)

;; Keep track of loading time.
(defconst emacs-start-time (current-time))

;;------------------------------------------------------------------------------
;;                              Initialise packages
;;------------------------------------------------------------------------------
(message-center "Initialising packages" 80)

(setq package-user-dir
      (locate-user-emacs-file
       (expand-file-name (concat (file-name-as-directory "cache/elpa") emacs-version)
                         user-emacs-directory)
      )
)

;; Package archives.
(require 'package)
(setq package-archives '(("melpa" . "https://melpa.org/packages/")
                         ("org"   . "https://orgmode.org/elpa/")
                         ("gnu"   . "https://elpa.gnu.org/packages/"))
)

;; Set archive priorities.
(setq package-archive-priorities
      '(("gnu"      . 100)
        ("nongnu"   . 50)
        ("melpa"    . 10))
)

;; Initialize the package system
(package-initialize)

;; Always ensure packages are installed if missing.
(setopt use-package-always-ensure t)

;; Load built-in `use-package` for configuring packages.
(require 'use-package)

;; Use `diminish` and `bind-key` for cleaner mode lines and keybinding
;; management.
(use-package diminish :ensure t)
(use-package bind-key :ensure t)

(let ((elapsed (float-time (time-subtract (current-time) emacs-start-time))))
     (message "Packages initialised in %.3fs" elapsed)
)

;;------------------------------------------------------------------------------
;;                              Load configurations
;;------------------------------------------------------------------------------
(message-center "Loading configurations" 80)

;; Define location of configuration directory.
(defconst config-directory (concat user-emacs-directory "config/"))

;; Define loading helper that avoids loading Org unless a .org file needs tangling.
(defvar load-configuration-verbose t
  "When non-nil, emit configuration load messages.")

(defun load-literate-file (org-file)
  "Load tangled .el for ORG-FILE, tangling with Org only if missing or stale."
  (let* ((abs-org (expand-file-name org-file))
         (el-file (concat (file-name-sans-extension abs-org) ".el")))
    (if (and (file-exists-p el-file)
             (not (file-newer-than-file-p abs-org el-file)))
        (load el-file nil (not load-configuration-verbose))
      (require 'org)
      (if load-configuration-verbose
          (org-babel-load-file abs-org)
        (let ((message-log-max nil))
          (org-babel-load-file abs-org))))))

;; Define loading function used in `README.org`.
(defun load-org-config (file)
  "Load org-babel configuration FILE from `config-directory'."
  (let ((load-start-time (current-time)))
    (load-literate-file (expand-file-name file config-directory))
    (let ((elapsed (float-time (time-subtract (current-time) load-start-time))))
      (message "Loaded: %s (%.3fs)" file elapsed))))

;; Automatically tangle literate config files when saved inside `user-emacs-directory'.
(defun tangle-config-on-save ()
  "Tangle current Org buffer on save if it belongs to `user-emacs-directory'."
  (when (and buffer-file-name
             (file-in-directory-p buffer-file-name user-emacs-directory))
    (org-babel-tangle)))

(add-hook 'org-mode-hook
          (lambda ()
            (add-hook 'after-save-hook #'tangle-config-on-save nil t)))

(defun reload-configuration ()
  "Reload the Emacs configuration file."
  (interactive)
  (load-file (expand-file-name user-init-file))
  (message "Configuration reloaded successfully!")
)

;; Add a post-tangle hook to ensure generated .el files contain a
;; lexical-binding cookie. This prevents warnings on Emacs 32+.
(add-hook 'org-babel-post-tangle-hook
          (lambda ()
            (when (and buffer-file-name (string-suffix-p ".el" buffer-file-name))
              (save-excursion
                (goto-char (point-min))
                (unless (looking-at ";; -\\*- lexical-binding: t; -\\*-")
                  (insert ";; -*- lexical-binding: t; -*-\n")
                  (save-buffer))))))

;; Load the configuration without loading Org unless README.el is missing/stale.
(load-literate-file (concat user-emacs-directory "README.org"))

;;------------------------------------------------------------------------------
;;                             Exit initialisation
;;------------------------------------------------------------------------------
(let ((elapsed (float-time (time-subtract (current-time) emacs-start-time))))
  (message (make-string 80 ?-))
  (message "Initialisation completed in %.3f seconds." elapsed)
  (message "Garbage collections performed: %d." gcs-done)
)

;; Turn off debugging after initialisation.
(setq debug-on-error nil)
(setq debug-on-quit nil)

;; Define a "First Input" hook to lazy-load packages.
;; Any heavy mode/package can be registered here to avoid delaying Emacs startup.
(defvar first-input-hook nil
  "Hook run once when the user first interacts with Emacs.")

(defun run-first-input-hook-h ()
  "Run `first-input-hook` and clean up the triggers."
  (let ((inhibit-read-only t))
    (run-hooks 'first-input-hook)
    ;; Clean up after ourselves so this only runs once
    (remove-hook 'pre-command-hook #'run-first-input-hook-h)
    (remove-hook 'focus-out-hook #'run-first-input-hook-h)
    (remove-hook 'mouse-leave-buffer-hook #'run-first-input-hook-h)))

(add-hook 'pre-command-hook #'run-first-input-hook-h)
(add-hook 'focus-out-hook #'run-first-input-hook-h)
(add-hook 'mouse-leave-buffer-hook #'run-first-input-hook-h)

;; Restore the file-name-handler-alist and load-suffixes that we disabled
;; in early-init.el to speed up startup.
(add-hook 'emacs-startup-hook
          (lambda ()
            (setq file-name-handler-alist my-saved-file-name-handler-alist
                  load-suffixes default-load-suffixes)))
