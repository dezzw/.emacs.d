;;; fpga-manager.el --- Interactive FPGA management -*- lexical-binding: t; -*-

;; Copyright (C) 2024-2025
;; Author: Desmond Wang
;; Version: 3.0
;; Package-Requires: ((emacs "29.1") (consult "1.0"))
;; Keywords: tools, hardware

;;; Commentary:

;; Interactive FPGA lock manager using Consult.  Usage: M-x consult-fpga-manager
;;
;; Layout mirrors linuxPC_Lock.py section tables as Consult groups, with an
;; extra MY FPGAs group on top for hosts locked by you.  Selecting a row
;; toggles its lock state (unlocks if locked, locks if free; never force unlocks).

;;; Code:

(require 'consult)
(require 'project)
(require 'transient)
(require 'subr-x)
(require 'cl-lib)

;;; Customization

;; User-facing customization group so options show under M-x customize-group.
(defgroup fpga-manager nil
  "Interactive FPGA lock management."
  :group 'tools
  :prefix "fpga-manager-")

;; Username used for filtering "My FPGAs". We avoid forcing a default here so that
;; first-time usage can auto-detect via $USER or `user-login-name`.
(defcustom fpga-manager-current-user nil
  "Current user name for the top MY FPGAs table.
Should match the username as shown in the FPGA table,
e.g., \"DESMOND.WANG\" or just \"DESMOND\".
If nil, auto-detect from $USER / `user-login-name'."
  :type '(choice (const :tag "Auto-detect" nil)
                 (string :tag "Username"))
  :group 'fpga-manager)

;;; Internal Variables

;; Alist of (ENV . USER) from the last status fetch.
(defvar fpga-manager--entries nil
  "Alist of (ENV . USER) from the last status fetch.")

(defvar fpga-manager--annotations (make-hash-table :test #'equal)
  "Hash table mapping ENV to its Consult annotation string.")

(defvar fpga-manager--selected-env nil
  "Currently selected FPGA ENV (CLI*) from Consult.")

(defvar fpga-manager--history nil
  "Minibuffer history for `consult-fpga-manager'.")

(defvar fpga-manager-test-type 'bitstream
  "Current test type for `fpga-manager-test-menu' (`bitstream' or `playwright').")

(defvar fpga-manager-test-last-args nil
  "Last transient args used in `fpga-manager-test-menu'.")

(defvar fpga-manager--state nil
  "Shared plist state for fpga-manager and BSTT transient commands.")

(defconst fpga-manager--section-title-regexp
  "^-\\{10,\\}\\s-*\\(.+?\\)\\s-*-\\{10,\\}$"
  "Regexp matching linuxPC_Lock.py section banners.")

;;; Parsing Functions

(defun fpga-manager--split-pipe-line (line)
  "Split a prettytable LINE into trimmed column strings, or nil."
  (when (string-prefix-p "|" line)
    (mapcar #'string-trim (cl-subseq (split-string line "|") 1 -1))))

(defun fpga-manager--header-row-p (cols)
  "Return non-nil when COLS is a table header row."
  (when-let* ((first (car cols)))
    (member (downcase first) '("host" "env"))))

(defun fpga-manager--cli-row-p (cols)
  "Return non-nil when COLS is a CLI data row."
  (when-let* ((first (car cols)))
    (and (string-match-p "\\`CLI[0-9]+\\'" first) t)))

(defun fpga-manager--parse-section-title (line)
  "Return section title from a banner LINE, or nil."
  (when (string-match fpga-manager--section-title-regexp line)
    (string-trim (match-string 1 line))))

(defun fpga-manager--parse-output (output)
  "Parse linuxPC_Lock.py OUTPUT into a list of sections.
Each section is (TITLE COLUMNS ROWS) where COLUMNS is a list of header
names and ROWS is a list of cell lists.  Table shapes are kept per
section (not merged)."
  (let (sections
        current-title
        current-headers
        current-rows)
    (cl-labels
        ((flush ()
           (when (and current-title current-headers)
             (push (list current-title
                         current-headers
                         (nreverse current-rows))
                   sections))
           (setq current-headers nil
                 current-rows nil)))
      (dolist (line (split-string output "\n"))
        (let ((title (fpga-manager--parse-section-title line))
              (cols (fpga-manager--split-pipe-line line)))
          (cond
           (title
            (flush)
            (setq current-title title))
           ((and current-title (fpga-manager--header-row-p cols))
            (setq current-headers cols
                  current-rows nil))
           ((and current-headers (fpga-manager--cli-row-p cols))
            (push cols current-rows)))))
      (flush))
    (nreverse sections)))

(defun fpga-manager--column-index (columns name &optional default)
  "Return index of NAME in COLUMNS (case-insensitive), or DEFAULT."
  (or (cl-position name columns :test #'string-equal-ignore-case)
      default))

;;; Entry Accessors

(defun fpga-manager--entry-user (entry)
  "Get the user from ENTRY (ENV . USER)."
  (cdr entry))

(defun fpga-manager--entry-locked-p (entry)
  "Check if ENTRY is locked (has a user)."
  (and entry (not (string-empty-p (or (fpga-manager--entry-user entry) "")))))

(defun fpga-manager--entry-mine-p (entry)
  "Check if ENTRY belongs to current user."
  (when (and entry fpga-manager-current-user)
    (let ((user-field (downcase (string-trim (fpga-manager--entry-user entry))))
          (current-user (downcase (string-trim fpga-manager-current-user))))
      (and (not (string-empty-p user-field))
           (string-match-p (regexp-quote current-user) user-field)))))

(defun fpga-manager--merge-headers (columns headers)
  "Append any new names in HEADERS onto COLUMNS, preserving order."
  (let ((extra nil))
    (dolist (header headers)
      (unless (or (member header columns) (member header extra))
        (push header extra)))
    (if extra
        (append columns (nreverse extra))
      columns)))

(defun fpga-manager--align-row (headers columns values)
  "Map VALUES under HEADERS onto the global COLUMNS list."
  (let ((pairs (cl-mapcar #'cons headers values)))
    (mapcar (lambda (col)
              (or (cdr (assoc col pairs)) ""))
            columns)))

(defun fpga-manager--collect-mine-section (sections)
  "Build a MY FPGAs section from ROWS locked by the current user.
Uses the union of all section columns so every field remains visible.
Return (SECTION . MINE-ENVS), or nil when nothing is locked by you."
  (let (columns mine-rows mine-envs)
    (dolist (section sections)
      (cl-destructuring-bind (_title headers rows) section
        (setq columns (fpga-manager--merge-headers columns headers))
        (let ((user-idx (fpga-manager--column-index headers "User" 1)))
          (dolist (row rows)
            (let* ((env (car row))
                   (user (or (nth user-idx row) ""))
                   (entry (cons env user)))
              (when (and (fpga-manager--entry-mine-p entry)
                         (not (member env mine-envs)))
                (push env mine-envs)
                (push (fpga-manager--align-row headers columns row)
                      mine-rows)))))))
    (when mine-rows
      (cons (list "MY FPGAs" columns (nreverse mine-rows))
            (nreverse mine-envs)))))

(defun fpga-manager--sections-without-envs (sections envs)
  "Return SECTIONS with rows whose host is in ENVS removed.
Drops a section entirely when it has no remaining rows."
  (let (kept)
    (dolist (section sections (nreverse kept))
      (cl-destructuring-bind (title columns rows) section
        (let ((filtered (cl-remove-if (lambda (row)
                                        (member (car row) envs))
                                      rows)))
          (when filtered
            (push (list title columns filtered) kept)))))))

;;; Consult Sources

(defun fpga-manager--format-status-tag (entry)
  "Return a propertized status badge for ENTRY (ENV . USER)."
  (cond
   ((fpga-manager--entry-mine-p entry)
    (propertize "[MINE]  " 'face 'success))
   ((fpga-manager--entry-locked-p entry)
    (propertize "[LOCKED]" 'face 'warning))
   (t
    (propertize "[FREE]  " 'face 'shadow))))

(defun fpga-manager--format-annotation (columns row user-idx user-width)
  "Build a Consult annotation string for ROW under COLUMNS.
USER-IDX is the index of the User column; USER-WIDTH is the alignment width."
  (let* ((env (car row))
         (user (string-trim (or (nth user-idx row) "")))
         (entry (cons env user))
         (tag (fpga-manager--format-status-tag entry))
         (user-str (if (string-empty-p user)
                       (make-string user-width ?\s)
                     (concat (propertize user 'face 'font-lock-variable-name-face)
                             (make-string (max 0 (- user-width (string-width user))) ?\s))))
         (extras nil))
    (cl-loop for i from 1 below (length columns)
             unless (= i user-idx)
             do (let ((col (nth i columns))
                      (val (string-trim (or (nth i row) ""))))
                  (unless (string-empty-p val)
                    (push (concat (propertize (concat col ":") 'face 'shadow)
                                  " "
                                  val)
                          extras))))
    (concat "  " tag "  " user-str
            (when extras
              (concat "  " (mapconcat #'identity (nreverse extras) "  "))))))

(defun fpga-manager--annotate (cand)
  "Return Consult annotation for candidate CAND."
  (or (get-text-property 0 'fpga-annotation cand)
      (and (hash-table-p fpga-manager--annotations)
           (gethash cand fpga-manager--annotations))))

(defun fpga-manager--section-candidates (columns rows)
  "Build Consult candidate strings for COLUMNS and ROWS.
Each candidate is the host ENV with annotation and entry text properties."
  (let* ((user-idx (fpga-manager--column-index columns "User" 1))
         (user-width (max 8
                          (cl-loop for row in rows
                                   maximize (string-width
                                             (string-trim (or (nth user-idx row) "")))))))
    (mapcar
     (lambda (row)
       (let* ((env (car row))
              (user (string-trim (or (nth user-idx row) "")))
              (annot (fpga-manager--format-annotation
                      columns row user-idx user-width)))
         (puthash env annot fpga-manager--annotations)
         (propertize env
                     'fpga-env env
                     'fpga-user user
                     'fpga-entry (cons env user)
                     'fpga-annotation annot)))
     rows)))

(defun fpga-manager--build-consult-sources (sections)
  "Build `consult--multi' sources from parsed SECTIONS.
Prepends MY FPGAs and removes those hosts from the original sections.
Also updates `fpga-manager--entries' and `fpga-manager--annotations'."
  (let* ((entries nil)
         (mine-info (fpga-manager--collect-mine-section sections))
         (mine (car mine-info))
         (mine-envs (cdr mine-info))
         (rest (fpga-manager--sections-without-envs sections mine-envs))
         (display (if mine (cons mine rest) rest))
         (sources nil)
         (idx 1))
    (if (hash-table-p fpga-manager--annotations)
        (clrhash fpga-manager--annotations)
      (setq fpga-manager--annotations (make-hash-table :test #'equal)))
    (dolist (section display)
      (cl-destructuring-bind (title columns rows) section
        (let* ((candidates (fpga-manager--section-candidates columns rows))
               (narrow (cond
                        ((string= title "MY FPGAs") ?m)
                        ((<= idx 9) (+ ?0 idx)))))
          (unless (string= title "MY FPGAs")
            (setq idx (1+ idx)))
          (dolist (cand candidates)
            (let ((entry (get-text-property 0 'fpga-entry cand)))
              (unless (assoc (car entry) entries)
                (push entry entries))))
          (push (append
                 (list :name title
                       :category 'fpga-env
                       :annotate #'fpga-manager--annotate
                       :items candidates)
                 (when narrow (list :narrow narrow)))
                sources))))
    (setq fpga-manager--entries (nreverse entries))
    (nreverse sources)))

(defun fpga-manager--read-env ()
  "Fetch FPGA status and prompt for an FPGA via `consult--multi'.
Returns the selected ENV string, or nil if cancelled."
  (fpga-manager--detect-current-user)
  (message "Fetching FPGA status...")
  (let* ((sections (fpga-manager--parse-output
                    (fpga-manager--run-script-sync nil)))
         (sources (fpga-manager--build-consult-sources sections)))
    (unless sources
      (user-error "No FPGA entries found"))
    (let* ((match (consult--multi sources
                                  :prompt "FPGA: "
                                  :require-match t
                                  :sort nil
                                  :history 'fpga-manager--history))
           (cand (car match)))
      (when (and cand (cdr match))
        (or (get-text-property 0 'fpga-env cand) cand)))))

;;; Script Execution

;; Prefer project root so python scripts resolve relative paths consistently.
(defun fpga-manager--project-root ()
  "Get the current project root or `default-directory'."
  (if-let* ((proj (project-current)))
      (project-root proj)
    default-directory))

;; The FPGA scripts live under fpga/ relative to project root.
(defun fpga-manager--project-fpga-dir ()
  "Get the fpga directory path for the current project."
  (expand-file-name "fpga" (fpga-manager--project-root)))

(defun fpga-manager--lock-script-path ()
  "Return the absolute path to linuxPC_Lock.py in the current project."
  (expand-file-name "linuxPC_Lock.py" (fpga-manager--project-fpga-dir)))

;; Quote each part and re-join into a shell command string.
(defun fpga-manager--build-command (parts)
  "Build a shell command string from PARTS."
  (mapconcat #'shell-quote-argument parts " "))

(defun fpga-manager--ensure-list (value)
  "Return VALUE as a list."
  (if (listp value) value (list value)))

(defun fpga-manager--flatten-command-args (args)
  "Expand ARGS into shell-ready parts.
Each entry may already be a single argument or a short command fragment."
  (if (null args)
      nil
    (apply #'append
           (mapcar #'split-string-and-unquote
                   (let (parts)
                     (dolist (arg (fpga-manager--ensure-list args) (nreverse parts))
                       (unless (or (null arg) (string-empty-p arg))
                         (push arg parts))))))))

(defun fpga-manager--build-uv-run-command (parts &optional env-parts)
  "Build a `uv run` shell command from PARTS.
When ENV-PARTS is non-nil, run the full command under that environment."
  (let ((command (fpga-manager--build-command
                  (append '("uv" "run") parts))))
    (if env-parts
        (fpga-manager--build-command
         (append env-parts
                 (list (or shell-file-name "/bin/sh")
                       (or shell-command-switch "-c")
                       command)))
      command)))

(defun fpga-manager--join-shell-commands (&rest commands)
  "Join COMMANDS with `&&`, skipping any empty entries."
  (mapconcat #'identity
             (delq nil
                   (mapcar (lambda (command)
                             (unless (string-empty-p command)
                               command))
                           commands))
             " && "))

(defun fpga-manager--pipe-stdin-to-command (stdin command)
  "Wrap COMMAND so a shell reads STDIN from a printf of STDIN."
  (format "printf '%%s\\n' %s | %s"
          (shell-quote-argument stdin)
          command))

(defun fpga-manager--ensure-fpga-dir ()
  "Return the project `fpga/' directory, or signal `user-error'."
  (let ((dir (fpga-manager--project-fpga-dir)))
    (unless (file-directory-p dir)
      (user-error "No fpga/ directory under project root: %s"
                  (fpga-manager--project-root)))
    dir))

(defun fpga-manager--build-lock-state-command (env lock-value)
  "Build the lock command that sets ENV to LOCK-VALUE."
  (fpga-manager--build-uv-run-command
   (list (fpga-manager--lock-script-path)
         "-p" env
         "-l" lock-value)))

(defun fpga-manager--with-post-command (command post-command)
  "Run COMMAND, then POST-COMMAND, preserving useful failure status.
If COMMAND fails, return its status after POST-COMMAND runs. If COMMAND
succeeds, return POST-COMMAND's status."
  (format "{ %s; command_status=$?; %s; post_status=$?; if [ \"$command_status\" -ne 0 ]; then exit \"$command_status\"; fi; exit \"$post_status\"; }"
          command
          post-command))

(defun fpga-manager--build-webapp-session-command (env command &optional keep-locked)
  "Build a shell command that locks ENV, runs COMMAND, and maybe unlocks it.
When KEEP-LOCKED is non-nil, leave ENV locked after COMMAND exits."
  (fpga-manager--join-shell-commands
   (fpga-manager--build-lock-state-command env "1")
   (if keep-locked
       command
     (fpga-manager--with-post-command
      command
      (fpga-manager--build-lock-state-command env "0")))))

;; Buffer name for project-scoped compile output (tests/confirms).
(defun fpga-manager--compilation-buffer-name (project-root)
  "Return a compilation buffer name for PROJECT-ROOT."
  (format "*%s_compilation*"
          (file-name-nondirectory (directory-file-name project-root))))

;; Small helper to run a shell command with confirmation, routed to compile.
(defun fpga-manager--confirm-and-compile (default-dir cmd)
  "Confirm then compile CMD in DEFAULT-DIR."
  (let* ((project-root (fpga-manager--project-root))
         (compilation-buffer-name-function
          (lambda (_mode)
            (fpga-manager--compilation-buffer-name project-root))))
    (when (yes-or-no-p (format "Run command in %s: %s ?" default-dir cmd))
      (let ((default-directory default-dir))
        (compile cmd)))))

(defun fpga-manager--run-script-sync (args)
  "Run linuxPC_Lock.py with ARGS synchronously and return output.
Uses `call-process' (no shell) so arguments stay safely quoted."
  (let* ((default-directory (fpga-manager--ensure-fpga-dir))
         (parts (append (list "linuxPC_Lock.py")
                        (fpga-manager--flatten-command-args args))))
    (with-temp-buffer
      (let ((status (apply #'call-process "uv" nil t nil "run" parts)))
        (unless (eq status 0)
          (message "linuxPC_Lock.py exited with status %s" status))
        (buffer-string)))))

;; Asynchronous compile-based execution gives us clickable errors and output.
(defun fpga-manager--run-script-compile (args &optional stdin)
  "Run linuxPC_Lock.py with ARGS in compilation mode.
When STDIN is non-nil, feed it to the script (for interactive prompts).
ARGS should be a list of separate arguments (they are shell-quoted)."
  (let* ((default-directory (fpga-manager--ensure-fpga-dir))
         (parts (append (list "linuxPC_Lock.py")
                        (fpga-manager--flatten-command-args args)))
         (cmd (fpga-manager--build-uv-run-command parts))
         (compilation-buffer-name-function
          (lambda (_mode) "*FPGA Manager Output*")))
    (when stdin
      (setq cmd (fpga-manager--pipe-stdin-to-command stdin cmd)))
    (compile cmd)))

;;; Interactive Commands - Lock/Unlock

(defun fpga-manager--valid-env-p (env)
  "Return non-nil when ENV looks like a CLI host id."
  (and (stringp env)
       (string-match-p "\\`CLI[0-9]+\\'" env)
       t))

;; Helper wrapper so commands share "get selected env" error handling.
(defun fpga-manager--with-selected-env (action)
  "Execute ACTION with the currently selected ENV, prompting if needed.
ACTION is a function that takes ENV as argument."
  (let ((env (or fpga-manager--selected-env
                 (setq fpga-manager--selected-env (fpga-manager--read-env)))))
    (if env
        (if (fpga-manager--valid-env-p env)
            (funcall action env)
          (message "Invalid ENV: %S" env))
      (message "No FPGA selected"))))

(defun fpga-manager-lock ()
  "Lock the selected FPGA."
  (interactive)
  (fpga-manager--with-selected-env
   (lambda (env)
     (let ((entry (assoc env fpga-manager--entries)))
       ;; Guard against double-locking to avoid noisy errors.
       (if (fpga-manager--entry-locked-p entry)
           (message "%s is already locked" env)
         (message "Locking %s..." env)
         (fpga-manager--run-script-compile
          (list "-p" env "-l" "1")))))))

(defun fpga-manager-unlock ()
  "Unlock the selected FPGA."
  (interactive)
  (fpga-manager--with-selected-env
   (lambda (env)
     (let ((entry (assoc env fpga-manager--entries)))
       ;; Guard against unlocking an already-free device.
       (if (not (fpga-manager--entry-locked-p entry))
           (message "%s is not locked" env)
         (message "Unlocking %s..." env)
         (fpga-manager--run-script-compile
          (list "-p" env "-l" "0")))))))

(defun fpga-manager-force-unlock ()
  "Force unlock the selected FPGA."
  (interactive)
  (fpga-manager--with-selected-env
   (lambda (env)
     (let ((entry (assoc env fpga-manager--entries)))
       (if (not (fpga-manager--entry-locked-p entry))
           (message "%s is not locked" env)
         ;; linuxPC_Lock.py also prompts [Y/N]; answer here and pipe it through.
         (when (y-or-n-p (format "Force unlock %s? " env))
           (message "Force unlocking %s..." env)
           (fpga-manager--run-script-compile
            (list "-p" env "-l" "2")
            "y")))))))

;;; Interactive Commands - Settings

(defun fpga-manager-set-user ()
  "Set the current user for the top MY FPGAs group."
  (interactive)
  (let ((user (read-string "Enter your username (as shown in FPGA table): "
                           fpga-manager-current-user)))
    (setq fpga-manager-current-user (string-trim user))
    (message "Current user set to: %s" fpga-manager-current-user)))

;;; Transient Menus

;; The transient menu provides discoverability and keeps keybindings visible.
(transient-define-prefix fpga-manager-menu ()
  "Main transient menu for FPGA manager operations."
  [:description
   (lambda ()
     (if-let* ((env fpga-manager--selected-env))
         (let* ((entry (assoc env fpga-manager--entries))
                (user (and entry (fpga-manager--entry-user entry))))
           (format "FPGA Manager - %s (%s)"
                   (propertize env 'face 'success)
                   (if (fpga-manager--entry-locked-p entry)
                       (format "locked by %s" user)
                     "free")))
       (format "FPGA Manager - %s"
               (propertize "No CLI selected" 'face 'warning))))
   ["Lock Operations"
    ("l" "Lock FPGA" fpga-manager-lock)
    ("u" "Unlock FPGA" fpga-manager-unlock)
    ("f" "Force unlock FPGA" fpga-manager-force-unlock)]
   ["Select & Settings"
    ("g" "Pick / refresh FPGA" consult-fpga-manager)
    ("U" "Set current user" fpga-manager-set-user)
    ("q" "Quit" transient-quit-one)]
   ["Testing"
    ("t" "Test menu" fpga-manager-test-menu)]])

;;; Test Helper Functions

;; Locate helper scripts by walking up the directory tree.
;; This keeps the UI working from any subdirectory in the project.
(defun fpga-manager--find-script (subdir filename)
  "Find FILENAME in SUBDIR within the current directory tree."
  (if-let* ((search-path (locate-dominating-file default-directory subdir))
            (script-path (expand-file-name (concat subdir "/" filename) search-path)))
      (if (file-exists-p script-path)
          script-path
        (error "Could not find %s/%s in directory tree" subdir filename))
    (error "Could not find %s/%s in directory tree" subdir filename)))

(defun fpga-manager-find-toplevel-script ()
  "Find toplevel.py script in current directory tree."
  (fpga-manager--find-script "bitstreams" "toplevel.py"))

(defun fpga-manager-find-webapp-script ()
  "Find webapp/main.py script in current directory tree."
  (fpga-manager--find-script "webapp" "main.py"))

(defun fpga-manager-find-playwright-script ()
  "Find Playwright toplevel.ts runner in current directory tree."
  (if-let* ((dir (locate-dominating-file default-directory "toplevel.ts"))
            (script-path (expand-file-name "toplevel.ts" dir)))
      script-path
    (error "Could not find toplevel.ts in directory tree")))

(defun fpga-manager-toggle-test-type ()
  "Toggle between bitstream and playwright test types."
  (interactive)
  (setq fpga-manager-test-type
        (if (eq fpga-manager-test-type 'bitstream) 'playwright 'bitstream)
        fpga-manager-test-last-args nil)
  (message "Test type: %s" fpga-manager-test-type)
  ;; Reopen the transient to reflect updated options.
  (transient-setup 'fpga-manager-test-menu))

;;; Test Argument Parsing

(defun fpga-manager--convert-bitstream-args (args)
  "Convert transient ARGS to bitstream format.
Converts \\='-i\\=' to \\='--local\\=' for bitstream tests."
  (mapcar (lambda (arg)
            (if (string-prefix-p "-i " arg)
                (concat "--local " (substring arg 3))
              arg))
          (fpga-manager--ensure-list args)))

;; Build the command parts in a stable order so downstream scripts parse
;; positional arguments correctly.
(defun fpga-manager--build-webapp-command-parts (script-name env parsed-args)
  "Build webapp command parts from SCRIPT-NAME, ENV, and PARSED-ARGS."
  (let* ((protocol (alist-get 'protocol parsed-args))
         (debug (alist-get 'debug parsed-args))
         (repeat (alist-get 'repeat parsed-args))
         (browser (alist-get 'browser parsed-args))
         (test-ids (or (alist-get 'test-ids parsed-args) "webapp"))
         (remaining (alist-get 'remaining parsed-args)))
    (unless protocol
      (error "Protocol is required for webapp tests"))
    (let ((parts (list script-name protocol env test-ids)))
      ;; Positional arguments must come before optional flags.
      (when remaining
        (setq parts (append parts remaining)))
      ;; Now add optional flags
      (when debug
        (setq parts (append parts '("-d"))))
      (when repeat
        (setq parts (append parts (list "--repeat" repeat))))
      (when browser
        (setq parts (append parts (list "--browser" browser))))
      parts)))

(defun fpga-manager--build-webapp-main-command (script-path env parsed-args)
  "Build the main webapp command for SCRIPT-PATH, ENV, and PARSED-ARGS."
  (fpga-manager--build-uv-run-command
   (fpga-manager--build-webapp-command-parts
    (file-name-nondirectory script-path)
    env
    parsed-args)
   (when (alist-get 'headless parsed-args)
     '("env" "-u" "XDG_CURRENT_DESKTOP"))))

;;; Playwright Argument Parsing & Command Building

(defconst fpga-manager--playwright-env-vars
  '("EDGE_URLS" "MANAGER_URLS" "APP_EMAIL" "APP_PASSWORD"
    "SEED" "INPUT_TYPE" "ARCHIVE" "BOTTLE"
    "EDGE_LICENSE" "MANAGER_LICENSE" "DEMO_MODE"
    "DEMO_POOL_CONFIG" "EDGE_VIA_MANAGER" "RELEASE_PACKAGE")
  "Environment variable names supported by the Playwright test runner.")

(defun fpga-manager--parse-playwright-args (args)
  "Parse transient ARGS for Playwright tests into an alist."
  (let ((env-alist nil)
        (selector nil)
        (project nil)
        (repeat nil)
        (bypass nil)
        (remaining nil))
    (dolist (arg (fpga-manager--ensure-list args))
      (cond
       ((string-prefix-p "-i " arg)
        (setq selector (string-trim (substring arg 3))))
       ((string-prefix-p "-r " arg)
        (setq repeat (string-trim (substring arg 3))))
       ((string-prefix-p "--project=" arg)
        (setq project (string-trim (substring arg 10))))
       ((string= arg "--bypass-runner")
        (setq bypass t))
       ((and (string-match "\\`\\([A-Z0-9_]+\\)=\\(.*\\)\\'" arg)
             (member (match-string 1 arg) fpga-manager--playwright-env-vars))
        (let ((var (match-string 1 arg))
              (val (match-string 2 arg)))
          (unless (string-empty-p val)
            (push (cons var val) env-alist))))
       (t
        (push arg remaining))))
    `((env . ,(nreverse env-alist))
      (selector . ,selector)
      (project . ,project)
      (repeat . ,repeat)
      (bypass . ,bypass)
      (remaining . ,(nreverse remaining)))))

(defun fpga-manager--build-playwright-command (parsed-args &optional default-edge)
  "Build Playwright shell command from PARSED-ARGS.
When EDGE_URLS is not set in PARSED-ARGS and DEFAULT-EDGE is non-nil,
uses DEFAULT-EDGE as EDGE_URLS."
  (let* ((env-alist (copy-alist (alist-get 'env parsed-args)))
         (selector (alist-get 'selector parsed-args))
         (project (alist-get 'project parsed-args))
         (repeat (alist-get 'repeat parsed-args))
         (bypass (alist-get 'bypass parsed-args))
         (remaining (alist-get 'remaining parsed-args)))
    (when (and default-edge
               (not (assoc "EDGE_URLS" env-alist)))
      (setq env-alist (cons (cons "EDGE_URLS" default-edge) env-alist)))
    (let* ((env-parts
            (when env-alist
              (cons "env"
                    (mapcar (lambda (pair)
                              (format "%s=%s" (car pair) (cdr pair)))
                            env-alist))))
           (runner-parts
            (if bypass
                (append '("npx" "playwright" "test")
                        (when (and selector (not (string-empty-p selector)))
                          (list selector)))
              (list "./toplevel.ts"
                    (if (and selector (not (string-empty-p selector)))
                        selector
                      "bqe/"))))
           (flag-parts nil))
      (when (and project (not (string-empty-p project)))
        (setq flag-parts (append flag-parts (list (concat "--project=" project)))))
      (when (and repeat (not (string-empty-p repeat)))
        (setq flag-parts (append flag-parts (list "--repeat-each" repeat))))
      (when remaining
        (setq flag-parts (append flag-parts
                                 (fpga-manager--flatten-command-args remaining))))
      (fpga-manager--build-command
       (append env-parts runner-parts flag-parts)))))

;;; Test Execution

(defun fpga-manager-run-test (&optional args)
  "Run test (bitstream or playwright) with ARGS."
  (interactive (list (transient-args 'fpga-manager-test-menu)))
  ;; Save arguments so the next menu invocation can reuse them.
  (fpga-manager--remember-test-args fpga-manager-test-type args)
  (if (eq fpga-manager-test-type 'bitstream)
      (fpga-manager-run-bitstream-test args)
    (fpga-manager-run-playwright-test args)))

(defun fpga-manager-run-bitstream-test (args)
  "Run bitstream toplevel.py test with ARGS for the selected CLI."
  (fpga-manager--with-selected-env
   (lambda (env)
     (let* ((script-path (fpga-manager-find-toplevel-script))
            (default-directory (file-name-directory script-path))
            (converted-args (fpga-manager--convert-bitstream-args args))
            (cmd (fpga-manager--build-uv-run-command
                  (append (list (file-name-nondirectory script-path)
                                "-p" env)
                          (fpga-manager--flatten-command-args converted-args))))
            (compilation-buffer-name-function
             (lambda (_mode) "*FPGA Test Output*")))
       ;; Persist args into BSTT state so quick actions reuse them.
       (fpga-manager--bstt-sync-from-bitstream env args)
       (message "Running bitstream test: %s" cmd)
       (compile cmd)))))

(defun fpga-manager-run-playwright-test (args)
  "Run Playwright test with ARGS using `./toplevel.ts' or `npx playwright test'."
  (let* ((script-path (fpga-manager-find-playwright-script))
         (default-directory (file-name-directory script-path))
         (parsed (fpga-manager--parse-playwright-args args))
         (cmd (fpga-manager--build-playwright-command
               parsed fpga-manager--selected-env))
         (compilation-buffer-name-function
          (lambda (_mode) "*FPGA Test Output*")))
    (message "Running playwright test: %s" cmd)
    (compile cmd)))

;;; Transient Test Menu

;; The transient menu captures common flags and exposes richer options by
;; dynamically switching between bitstream and playwright sets.
(transient-define-prefix fpga-manager-test-menu ()
  "Transient menu for running FPGA tests."
  :value (lambda ()
           (or fpga-manager-test-last-args
               (if (eq fpga-manager-test-type 'playwright)
                   (fpga-manager--bstt-build-playwright-args)
                 (fpga-manager--bstt-build-bitstream-args))))
  [:description
   (lambda ()
     (let ((env fpga-manager--selected-env))
       (if env
           (format "FPGA Test Menu - CLI: %s"
                   (propertize env 'face 'success))
         (format "FPGA Test Menu - %s"
                 (propertize "No CLI selected" 'face 'warning)))))
   ["Test Type"
    ("t"
     (lambda ()
       (format "Type: %s"
               (propertize (symbol-name fpga-manager-test-type) 'face 'success)))
     fpga-manager-toggle-test-type
     :transient t)]]
  [["Common Options"
    ("-r" "Repeat count" "-r "
     :class transient-option
     :prompt "Repeat: "
     :reader (lambda (prompt _initial-input _history)
               (fpga-manager--state-read-string-into prompt :repeat)))
    ("-I" "Test ID / Selector" "-i "
     :class transient-option
     :prompt "Selector (e.g. bqe/, bsm/, P000001, BSTT-1234): "
     :always-read t
     :reader (lambda (prompt _initial-input _history)
               (fpga-manager--state-read-string-into prompt :test-case)))]
   ["Bitstream Options"
    :if (lambda () (eq fpga-manager-test-type 'bitstream))
    ("-d" "Debug mode" "-d")
    ("-a" "Admin mode (force restricted CLI)" "-a")
    ("-l" "Log level" "-l "
     :class transient-option
     :prompt "Level: "
     :choices ("20" "50")
     :reader (lambda (prompt _initial-input _history)
               (fpga-manager--state-read-choice-into prompt
                                                     '("20" "50")
                                                     :log-level)))
    ("-c" "Custom args" "-c "
     :class transient-option
     :prompt "Custom (key:value): "
     :reader (lambda (prompt _initial-input _history)
               (fpga-manager--state-read-string-into prompt :custom)))]
   ["Playwright Runner"
    :if (lambda () (eq fpga-manager-test-type 'playwright))
    ("-p" "Project (browser)" "--project="
     :class transient-option
     :prompt "Project: "
     :choices ("chromium" "firefox" "webkit" "edge" "chrome")
     :reader (lambda (prompt _initial-input _history)
               (fpga-manager--state-read-choice-into
                prompt
                '("chromium" "firefox" "webkit" "edge" "chrome")
                :pw-project)))
    ("-B" "Bypass runner (npx playwright test)" "--bypass-runner")
    ("-e" "EDGE_URLS" "EDGE_URLS="
     :class transient-option
     :prompt "EDGE_URLS (blank = selected CLI): "
     :reader (lambda (prompt _initial-input _history)
               (fpga-manager--state-read-string-into prompt :pw-edge-urls)))
    ("-m" "MANAGER_URLS" "MANAGER_URLS="
     :class transient-option
     :prompt "MANAGER_URLS: "
     :reader (lambda (prompt _initial-input _history)
               (fpga-manager--state-read-string-into prompt :pw-manager-urls)))
    ("-s" "SEED" "SEED="
     :class transient-option
     :prompt "SEED: "
     :reader (lambda (prompt _initial-input _history)
               (fpga-manager--state-read-string-into prompt :pw-seed)))
    ("-n" "INPUT_TYPE" "INPUT_TYPE="
     :class transient-option
     :prompt "INPUT_TYPE (e.g. local_loop): "
     :reader (lambda (prompt _initial-input _history)
               (fpga-manager--state-read-string-into prompt :pw-input-type)))
    ("-A" "ARCHIVE" "ARCHIVE="
     :class transient-option
     :prompt "ARCHIVE (Jenkins results folder): "
     :reader (lambda (prompt _initial-input _history)
               (fpga-manager--state-read-string-into prompt :pw-archive)))
    ("-R" "RELEASE_PACKAGE" "RELEASE_PACKAGE="
     :class transient-option
     :prompt "RELEASE_PACKAGE (X.Y.Z, no v prefix): "
     :reader (lambda (prompt _initial-input _history)
               (fpga-manager--state-read-string-into prompt :pw-release-package)))]]
  [["Playwright Flags & Advanced Env"
    :if (lambda () (eq fpga-manager-test-type 'playwright))
    ("-0" "Disable bottle (BOTTLE=0)" "BOTTLE=0")
    ("-D" "Demo mode (DEMO_MODE=1)" "DEMO_MODE=1")
    ("-V" "Edge via manager (EDGE_VIA_MANAGER=1)" "EDGE_VIA_MANAGER=1")
    ("-P" "DEMO_POOL_CONFIG" "DEMO_POOL_CONFIG="
     :class transient-option
     :prompt "DEMO_POOL_CONFIG: "
     :reader (lambda (prompt _initial-input _history)
               (fpga-manager--state-read-string-into prompt :pw-demo-pool-config)))
    ("-L" "EDGE_LICENSE" "EDGE_LICENSE="
     :class transient-option
     :prompt "EDGE_LICENSE (comma-separated PEMs): "
     :reader (lambda (prompt _initial-input _history)
               (fpga-manager--state-read-string-into prompt :pw-edge-license)))
    ("-M" "MANAGER_LICENSE" "MANAGER_LICENSE="
     :class transient-option
     :prompt "MANAGER_LICENSE (comma-separated PEMs): "
     :reader (lambda (prompt _initial-input _history)
               (fpga-manager--state-read-string-into prompt :pw-manager-license)))
    ("-E" "APP_EMAIL" "APP_EMAIL="
     :class transient-option
     :prompt "APP_EMAIL: "
     :reader (lambda (prompt _initial-input _history)
               (fpga-manager--state-read-string-into prompt :pw-app-email)))
    ("-W" "APP_PASSWORD" "APP_PASSWORD="
     :class transient-option
     :prompt "APP_PASSWORD: "
     :reader (lambda (prompt _initial-input _history)
               (fpga-manager--state-read-string-into prompt :pw-app-password)))]]
  [["Actions"
    ("RET" "Run test" fpga-manager-run-test)
    ("q" "Quit" transient-quit-one)]])

;;; Entry Point

;; Auto-detect the user once, unless explicitly set.
(defun fpga-manager--detect-current-user ()
  "Detect current user from $USER environment variable."
  (unless fpga-manager-current-user
    (setq fpga-manager-current-user
          (or (getenv "USER") (user-login-name)))))

(defvar embark-keymap-alist)
(defvar embark-general-map)

(defun fpga-manager-embark-lock (env)
  "Embark action to lock ENV."
  (interactive "sFPGA: ")
  (setq fpga-manager--selected-env env)
  (fpga-manager-lock))

(defun fpga-manager-embark-unlock (env)
  "Embark action to unlock ENV."
  (interactive "sFPGA: ")
  (setq fpga-manager--selected-env env)
  (fpga-manager-unlock))

(defun fpga-manager-embark-force-unlock (env)
  "Embark action to force unlock ENV."
  (interactive "sFPGA: ")
  (setq fpga-manager--selected-env env)
  (fpga-manager-force-unlock))

(defun fpga-manager-embark-test (env)
  "Embark action to open `fpga-manager-test-menu' for ENV."
  (interactive "sFPGA: ")
  (setq fpga-manager--selected-env env)
  (fpga-manager-test-menu))

(defvar-keymap fpga-manager-embark-map
  :doc "Embark actions for `fpga-env' candidates in `consult-fpga-manager'."
  "g" #'consult-fpga-manager
  "f" #'fpga-manager-embark-force-unlock
  "l" #'fpga-manager-embark-lock
  "u" #'fpga-manager-embark-unlock
  "t" #'fpga-manager-embark-test)

(with-eval-after-load 'embark
  (set-keymap-parent fpga-manager-embark-map embark-general-map)
  (add-to-list 'embark-keymap-alist '(fpga-env . fpga-manager-embark-map)))

;;;###autoload
(defun consult-fpga-manager ()
  "Select an FPGA from Consult grouped by section and toggle its lock state.
If locked, unlock it (`-l 0', never force unlock); if free, lock it (`-l 1')."
  (interactive)
  (when-let* ((env (fpga-manager--read-env)))
    (setq fpga-manager--selected-env env)
    (let ((entry (assoc env fpga-manager--entries)))
      (if (fpga-manager--entry-locked-p entry)
          (fpga-manager-unlock)
        (fpga-manager-lock)))))

;;; BSTT Helper Commands

(defun fpga-manager--state-get (key)
  "Get KEY from `fpga-manager--state'."
  (plist-get fpga-manager--state key))

(defun fpga-manager--state-set (key value)
  "Set KEY to VALUE in `fpga-manager--state'."
  (setq fpga-manager--state
        (plist-put fpga-manager--state key value))
  value)

(defun fpga-manager--state-get-string (key)
  "Get KEY from shared state when it is a non-empty string."
  (let ((value (fpga-manager--state-get key)))
    (when (and (stringp value)
               (not (string-empty-p value)))
      value)))

(defun fpga-manager--push-arg-if-value (args prefix value)
  "Push PREFIX plus VALUE onto ARGS when VALUE is non-empty."
  (if value
      (cons (concat prefix value) args)
    args))

(defun fpga-manager--remember-test-args (type args)
  "Remember transient TYPE and ARGS for the next test menu invocation."
  (setq fpga-manager-test-type type
        fpga-manager-test-last-args (fpga-manager--ensure-list args)))

(defun fpga-manager-state-get (key)
  "Get shared fpga-manager state value for KEY."
  (fpga-manager--state-get key))

(defun fpga-manager--bstt-build-bitstream-args ()
  "Build fpga-manager transient args from BSTT bitstream state."
  (let ((args '("-d")))
    (dolist (spec '(("-i " . :test-case)
                    ("-l " . :log-level)
                    ("-r " . :repeat)
                    ("-c " . :custom)))
      (setq args (fpga-manager--push-arg-if-value
                  args (car spec) (fpga-manager--state-get-string (cdr spec)))))
    (nreverse args)))

(defun fpga-manager--bstt-build-playwright-args ()
  "Build fpga-manager transient args from shared Playwright state."
  (let ((args (list (concat "--project="
                            (or (fpga-manager--state-get-string :pw-project)
                                "chromium")))))
    (dolist (spec '(("-i " . :test-case)
                    ("-r " . :repeat)
                    ("EDGE_URLS=" . :pw-edge-urls)
                    ("MANAGER_URLS=" . :pw-manager-urls)
                    ("SEED=" . :pw-seed)
                    ("INPUT_TYPE=" . :pw-input-type)
                    ("ARCHIVE=" . :pw-archive)
                    ("RELEASE_PACKAGE=" . :pw-release-package)))
      (setq args (fpga-manager--push-arg-if-value
                  args (car spec) (fpga-manager--state-get-string (cdr spec)))))
    (nreverse args)))

(defun fpga-manager--bstt-webapp-parsed-args ()
  "Build canonical parsed webapp args from shared BSTT state."
  `((protocol . ,(or (fpga-manager--state-get-string :protocol) "http"))
    (test-ids . ,(or (fpga-manager--state-get-string :test-case) "webapp"))
    (browser . ,(fpga-manager--state-get-string :webapp-browser))
    (repeat . ,(fpga-manager--state-get-string :repeat))
    (debug . nil)
    (headless . nil)
    (keep-locked . ,(fpga-manager--state-get :keep-locked))
    (remaining . nil)))

(defun fpga-manager--bstt-sync-test-menu (type)
  "Sync fpga-manager test menu defaults from BSTT state."
  (setq fpga-manager-test-type type
        fpga-manager-test-last-args
        (if (eq type 'playwright)
            (fpga-manager--bstt-build-playwright-args)
          (fpga-manager--bstt-build-bitstream-args))))

(defun fpga-manager--bstt-sync-from-bitstream (env args)
  "Update BSTT bitstream defaults from fpga-manager ENV and ARGS."
  (fpga-manager--state-set :port env)
  (dolist (arg (fpga-manager--ensure-list args))
    (cond
     ((string-prefix-p "-i " arg)
      (fpga-manager--state-set :test-case (substring arg 3)))
     ((string-prefix-p "-r " arg)
      (fpga-manager--state-set :repeat (substring arg 3)))
     ((string-prefix-p "-l " arg)
      (fpga-manager--state-set :log-level (substring arg 3)))
     ((string-prefix-p "-c " arg)
      (fpga-manager--state-set :custom (substring arg 3)))))
  (fpga-manager--remember-test-args 'bitstream args))

(defun fpga-manager--state-read-string-into (prompt key)
  "Prompt with PROMPT and store the entered value into KEY."
  ;; Use read-string to allow empty inputs (meaning "omit flag").
  (fpga-manager--state-set
   key
   (string-trim (read-string prompt (fpga-manager--state-get key)))))

(defun fpga-manager--state-read-choice-into (prompt choices key)
  "Prompt with PROMPT over CHOICES and store the selected value into KEY."
  ;; completing-read enforces a finite choice set when desired.
  (fpga-manager--state-set
   key
   (completing-read prompt choices nil t (fpga-manager--state-get key))))

;; BSTT Lock Command Helper Functions

(defun bstt/lock-set-port ()
  (interactive)
  (fpga-manager--state-read-string-into
   "Port (-p, blank to omit): " :port))

(defun bstt/lock-set-value ()
  (interactive)
  (fpga-manager--state-read-string-into
   "Lock (-l, blank to omit): " :lock-status))

(defun bstt/lock-build-cmd ()
  (let ((args nil)
        (port (fpga-manager--state-get :port))
        (lock (fpga-manager--state-get :lock-status)))
    ;; Only add flags if the user actually provided a value.
    (when (and port (not (string-empty-p port)))
      (setq args (append args (list "-p" port))))
    (when (and lock (not (string-empty-p lock)))
      (setq args (append args (list "-l" lock))))
    (fpga-manager--build-uv-run-command
     (append (list "linuxPC_Lock.py") args))))

(defun bstt/lock-run ()
  (interactive)
  (let* ((cmd (bstt/lock-build-cmd))
         (default-directory (fpga-manager--ensure-fpga-dir)))
    (fpga-manager--confirm-and-compile default-directory cmd)))

;; BSTT Webapp Compile Command Helper Functions

(defun bstt/webapp-compile-set-cli-code ()
  (interactive)
  (fpga-manager--state-read-string-into
   "CLI Code: " :port))

(defun bstt/webapp-compile-set-batch-code ()
  (interactive)
  (fpga-manager--state-read-string-into
   "Batch Code: " :test-case))

(defun bstt/webapp-compile-set-browser ()
  (interactive)
  (fpga-manager--state-read-choice-into
   "Browser: "
   '("chrome" "firefox" "safari" "edge")
   :webapp-browser))

(defun bstt/webapp-compile-set-repeat ()
  (interactive)
  (fpga-manager--state-read-string-into
   "Repeat count: " :repeat))

(defun bstt/webapp-compile-build-cmd ()
  (let* ((env (fpga-manager--state-get :port))
         (parsed-args (fpga-manager--bstt-webapp-parsed-args))
         (script-path (fpga-manager-find-webapp-script))
         (main-cmd (fpga-manager--build-webapp-main-command
                    script-path env parsed-args)))
    (fpga-manager--build-webapp-session-command
     env
     main-cmd
     (alist-get 'keep-locked parsed-args))))

(defun bstt/webapp-compile-run ()
  (interactive)
  (let* ((script-path (fpga-manager-find-webapp-script))
         (default-directory (file-name-directory script-path))
         (cmd (bstt/webapp-compile-build-cmd)))
    (fpga-manager--confirm-and-compile default-directory cmd)))

;; BSTT Toplevel Command Helper Functions

(defun bstt/toplevel-set-cli-code ()
  (interactive)
  (fpga-manager--state-read-string-into
   "CLI Code (-p): " :port)
  (fpga-manager--bstt-sync-test-menu 'bitstream))

(defun bstt/toplevel-set-local-code ()
  (interactive)
  (fpga-manager--state-read-string-into
   "Local Code (--local): " :test-case)
  (fpga-manager--bstt-sync-test-menu 'bitstream))

(defun bstt/toplevel-set-config ()
  (interactive)
  (fpga-manager--state-read-string-into
   "Config (-c, blank to omit): " :custom)
  (fpga-manager--bstt-sync-test-menu 'bitstream))

(defun bstt/toplevel-set-repeat ()
  (interactive)
  (fpga-manager--state-read-string-into
   "Repeat (-r): " :repeat)
  (fpga-manager--bstt-sync-test-menu 'bitstream))

(defun bstt/toplevel-build-cmd ()
  (let ((args (list "toplevel.py" "-d" "-p" (fpga-manager--state-get :port)
                    "--local" (fpga-manager--state-get :test-case)
                    "-r" (fpga-manager--state-get :repeat))))
    ;; Optional -c flag only if config was provided.
    (when-let* ((cfg (fpga-manager--state-get :custom)))
      (unless (string-empty-p cfg)
        (setq args (append args (list "-c" cfg)))))
    (fpga-manager--build-uv-run-command args)))

(defun bstt/toplevel-run ()
  (interactive)
  (let* ((script-path (fpga-manager-find-toplevel-script))
         (default-directory (file-name-directory script-path))
         (cmd (bstt/toplevel-build-cmd)))
    (fpga-manager--bstt-sync-test-menu 'bitstream)
    (fpga-manager--confirm-and-compile default-directory cmd)))

;; BSTT Code Submission Check Command Helper Functions
(defun bstt/code-check-run ()
  (interactive)
  (let* ((script-path (fpga-manager-find-webapp-script))
         (default-directory (file-name-directory script-path))
         (cmd (fpga-manager--build-uv-run-command
               (list "code_submission_check.py"))))
    (fpga-manager--confirm-and-compile default-directory cmd)))

(provide 'fpga-manager)
;;; fpga-manager.el ends here
