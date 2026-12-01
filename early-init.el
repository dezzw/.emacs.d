;;; early-init.el --- Emacs 29+ pre-initialisation config -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:

;; Emacs 29+ loads this file before (normally) calling
;; `package-initialize'.  We use this file to suppress that automatic
;; behaviour so that startup is consistent across Emacs versions.

;;; Code:
;; Adjust garbage collection thresholds during startup, and thereafter
(setq gc-cons-threshold most-positive-fixnum
      gc-cons-percentage 0.5)

;; Steady state: GC rarely during use, and do it while idle.
;; A GC pause scales with the live heap, not with the threshold, so a larger
;; threshold means fewer pauses at the cost of some memory.  The percentage is
;; back to Emacs' interactive default (0.1); the threshold dominates until the
;; live heap exceeds ~1.3GB.  `garbage-collect-maybe' with FACTOR 4 only runs a
;; GC once at least a quarter of the threshold (32MB) was allocated since the
;; last one, so idle time is not wasted on pointless collections.
(defconst *gc-cons-threshold* (* 128 1024 1024)
  "Value of `gc-cons-threshold' after startup.")

(add-hook 'emacs-startup-hook
          (lambda ()
            (setq gc-cons-threshold *gc-cons-threshold*
                  gc-cons-percentage 0.1)
            (run-with-idle-timer 10 t #'garbage-collect-maybe 4)))

;; These variables are owned by libraries that are not loaded yet; declare
;; them so assigning them below does not trigger compiler warnings.
(defvar ffap-machine-p-known)
(defvar which-func-update-delay)
(defvar package-quickstart)
(defvar package-archives)

;;; Performance

;; Prefer loading newer compiled files
(setq load-prefer-newer t)

;; Increase how much is read from processes in a single chunk (default is 4kb).
(setq read-process-output-max (* 1024 1024))  ; 1mb

;; Reduce rendering/line scan work by not rendering cursors or regions in
;; non-focused windows.
(setq-default cursor-in-non-selected-windows nil)
(setq highlight-nonselected-windows nil)

;; Disable warnings from the legacy advice API. They aren't useful.
(setq ad-redefinition-action 'accept)

;; Ignore warnings about "existing variables being aliased".
(setq warning-suppress-types '((defvaralias) (lexical-binding)))

;; Don't ping things that look like domain names.
(setq ffap-machine-p-known 'reject)

;; By default, Emacs "updates" its ui more often than it needs to
(setq which-func-update-delay 1.0)

;; Font compacting can be very resource-intensive, especially when rendering
;; icon fonts on Windows. This will increase memory usage.
(setq inhibit-compacting-font-caches t)

;; WSL: a PATH inherited from a Windows-integrated shell contains /mnt/c/...
;; entries (9p mounts).  A failed `executable-find' over them costs ~80ms versus
;; ~0.5ms for native directories, and loading `package'/`browse-url' alone does
;; dozens of such lookups (startup measured at ~1.1s with them, ~0.4s without).
;; The systemd-launched daemon already runs without them.
(when (getenv "WSL_DISTRO_NAME")
  (setq exec-path (seq-remove (lambda (dir) (string-prefix-p "/mnt/" dir))
                              exec-path)))

;; Emacs would otherwise "activate" all installed packages before reading the
;; user-init-file.  Disable that and activate them explicitly instead.
(setq package-enable-at-startup nil
      package-quickstart nil
      package-archives nil)

;; transient's own autoloads do not cover the `transient-define-prefix' macro,
;; but some modules (e.g. `init-bitstream') use it before `transient' is
;; loaded.  Keep this a plain (non-macro) autoload: `eval' loads the library on
;; first call, whereas a macro autoload would force-load transient at init.
(autoload 'transient-define-prefix "transient")

(package-activate-all)

;; Defined at top level (not inside the conditionals below) so the byte and
;; native compilers know about them when they are referenced.
(defvar minimal-emacs--default-mode-line-format)

(defun minimal-emacs--reset-inhibited-vars-h ()
  "Restore `inhibit-redisplay' and `inhibit-message' after a startup error."
  (setq-default inhibit-redisplay nil
                ;; Inhibiting `message' only prevents redraws and
                inhibit-message nil)
  (redraw-frame))

(defun my--startup-load-user-init-file (fn &rest args)
  "Around advice for startup--load-user-init-file to reset mode-line-format."
  (let (init)
    (unwind-protect
        (progn
          (apply fn args)  ; Start up as normal
          (setq init t))
      (unless init
        ;; If we don't undo inhibit-{message, redisplay} and there's an
        ;; error, we'll see nothing but a blank Emacs frame.
        (minimal-emacs--reset-inhibited-vars-h))
      (unless (default-toplevel-value 'mode-line-format)
        (setq-default mode-line-format
                      minimal-emacs--default-mode-line-format)))))

(unless (daemonp)
  (let ((old-value (default-toplevel-value 'file-name-handler-alist)))
    (set-default-toplevel-value
     'file-name-handler-alist
     ;; Determine the state of bundled libraries using calc-loaddefs.el.
     ;; If compressed, retain the gzip handler in `file-name-handler-alist`.
     ;; If compiled or neither, omit the gzip handler during startup for
     ;; improved startup and package load time.
     (if (eval-when-compile
           (locate-file-internal "calc-loaddefs.el" load-path))
         nil
       (list (rassq 'jka-compr-handler old-value))))
    ;; Ensure the new value persists through any current let-binding.
    (set-default-toplevel-value 'file-name-handler-alist
                                file-name-handler-alist)
    ;; Remember the old value to reset it as needed.
    (add-hook 'emacs-startup-hook
              (lambda ()
                (set-default-toplevel-value
                 'file-name-handler-alist
                 ;; Merge instead of overwrite to preserve any changes made
                 ;; since startup.
                 (delete-dups (append file-name-handler-alist old-value))))
              101)))

;; Hide the mode line while init loads; it is restored afterwards by
;; `my--startup-load-user-init-file'.  Not useful for daemons or batch runs.
(unless (or (daemonp) noninteractive)
  (defvar minimal-emacs--default-mode-line-format mode-line-format
    "Default value of `mode-line-format'.")
  (setq-default mode-line-format nil)

  (advice-add 'startup--load-user-init-file :around
              #'my--startup-load-user-init-file))

;; General startup/display tuning.  These are independent of whether Emacs is
;; a daemon, so they live outside the `daemonp' guard above.
(unless noninteractive
  ;; Without this, Emacs will try to resize itself to a specific column size
  (setq frame-inhibit-implied-resize t)

  ;; A second, case-insensitive pass over `auto-mode-alist' is time wasted.
  (setq auto-mode-case-fold nil)

  ;; Reduce *Message* noise at startup.  An empty scratch buffer (or the
  ;; dashboard) is more than enough, and faster to display.
  ;; (`inhibit-splash-screen' is just an alias of `inhibit-startup-screen'.)
  (setq inhibit-startup-screen t
        inhibit-startup-echo-area-message user-login-name)
  (setq initial-buffer-choice nil
        inhibit-startup-buffer-menu t
        inhibit-x-resources t)

  ;; Disable bidirectional text scanning for a modest performance boost.
  (setq-default bidi-display-reordering 'left-to-right
                bidi-paragraph-direction 'left-to-right)

  ;; Give up some bidirectional functionality for slightly faster re-display.
  (setq bidi-inhibit-bpa t)

  ;; Remove "For information about GNU Emacs..." message at startup
  (advice-add #'display-startup-echo-area-message :override #'ignore)

  ;; Suppress the vanilla startup screen completely.  We've disabled it with
  ;; `inhibit-startup-screen', but it would still initialize anyway.
  (advice-add #'display-startup-screen :override #'ignore)

  ;; Keep the scratch buffer in `lisp-interaction-mode' (the default) so it
  ;; stays usable for evaluating elisp, but start it empty.
  (setq initial-major-mode 'lisp-interaction-mode
        initial-scratch-message nil))

;;; Disable unneeded UI elements

;; I intentionally avoid calling `menu-bar-mode', `tool-bar-mode', and
;; `scroll-bar-mode' because manipulating frame parameters can trigger or queue
;; a superfluous and potentially expensive frame redraw at startup, depending
;; on the window system. The variables must also be set to `nil' so users don't
;; have to call the functions twice to re-enable them.
;; Keep the menu bar on macOS.  In the ns port a `menu-bar-lines' of 0 makes
;; `ns_set_menu_bar_lines' free the frame's menubar, leaving only the system
;; application menu without any of Emacs' own menus.
(unless (eq system-type 'darwin)
  (push '(menu-bar-lines . 0) default-frame-alist)
  (setq menu-bar-mode nil))
(push '(tool-bar-lines . 0)   default-frame-alist)
(push '(vertical-scroll-bars) default-frame-alist)
(push '(horizontal-scroll-bars) default-frame-alist)
(push '(undecorated-round . t) default-frame-alist)
(push '(fullscreen . fullscreen) default-frame-alist)

;; (setq initial-frame-alist '((width . 100) (height . 40)))

(setq tool-bar-mode nil
      scroll-bar-mode nil)

(when (bound-and-true-p tooltip-mode)
  (tooltip-mode -1))

;; Disable GUIs because they're are inconsistent across systems, desktop
;; environments, and themes, and they don't match the look of Emacs.
(setq use-file-dialog nil)
(setq use-dialog-box nil)

;; Enable the tab-bar (configured in `init-ui').
(setq tab-bar-mode t)

(provide 'early-init)
;;; early-init.el ends here
