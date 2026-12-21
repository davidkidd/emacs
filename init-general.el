;;; init-general.el -*- lexical-binding: t; -*-
;;; Commentary:
;;; General setup for external packages.
;;; Includes window management, ace, rg, magit and so on.
;;; When any particular category grows large, it will be split off into
;;; its own .el file.
;;; Code:

(use-package solaire-mode
  :config
  (solaire-global-mode +1))

(defun disable-flycheck-in-scratch ()
  "Turn off flycheck (and potentionally others) in *scratch*."
  (when (string= (buffer-name) "*scratch*")
    (when (bound-and-true-p flycheck-mode)
      (flycheck-mode -1))
    ))

(add-hook 'lisp-interaction-mode-hook #'disable-flycheck-in-scratch)

;;; Line numbers

(require 'color)

(let* ((face 'line-number)
       (current (face-foreground face nil t))
       (dimmed (if current
                   (color-darken-name current 50)
                 "#707070")))
  (set-face-foreground face dimmed))

(let* ((face 'line-number-current-line)
       (current (face-foreground face nil t))
       (bright (if current
                   (color-lighten-name current 70)
                 "#707070")))
  (set-face-foreground face bright))


;;; Window management

(defun split-and-follow-horizontally ()
  "Split window below and focus the new one."
  (interactive)
  (split-window-below)
  (balance-windows)
  (other-window 1))

(defun split-and-follow-vertically ()
  "Split window right and focus the new one."
  (interactive)
  (split-window-right)
  (balance-windows)
  (other-window 1))

(global-set-key (kbd "C-x 2") #'split-and-follow-horizontally)
(global-set-key (kbd "C-x 3") #'split-and-follow-vertically)

;; Golden ratio (manual trigger)
(use-package golden-ratio
  :bind (("C-c =" . golden-ratio)))

;; Drag lines/regions with M-p / M-n
(use-package drag-stuff
  :hook ((text-mode . drag-stuff-mode)
         (prog-mode . drag-stuff-mode))
  :bind (:map drag-stuff-mode-map
              ("M-p" . drag-stuff-up)
              ("M-n" . drag-stuff-down)))

;; Visual undo
(declare-function vundo-backward "vundo")
(declare-function vundo-forward  "vundo")
(use-package vundo
  :bind (("C-c v" . vundo))
  :config
  (define-key vundo-mode-map (kbd ",") #'vundo-backward)
  (define-key vundo-mode-map (kbd ".") #'vundo-forward))

;; Ace window
(use-package ace-window)

(defun my/other-window-or-ace ()
  "Like `other-window`, but use `ace-window` when more than 3 windows exist instead of the default 2."
  (interactive)
  (if (> (count-windows) 3)
      (call-interactively #'ace-window)
    (other-window 1)))

;; Multiple cursors
(use-package multiple-cursors
  :bind (("C-M-]" . mc/unmark-next-like-this)
         ("C-]" . mc/mark-next-like-this)
         ("M-S-SPC"      . mc/mark-all-dwim)))

;; Expand
(use-package expand-region
  :ensure t
  :bind (("C-;"   . er/expand-region)
         ("C-M-;" . er/contract-region)))

;; Avy navigation
(use-package avy
  :bind (("C-'"   . avy-goto-char)
         ("C-M-'" . avy-goto-line)
         ("C-\""  . avy-zap-up-to-char)))

(custom-set-faces
 '(avy-lead-face   ((t (:foreground "black" :background "white"))))
 '(avy-lead-face-0 ((t (:foreground "white" :background "orange"))))
 '(avy-lead-face-1 ((t (:foreground "black" :background "green"))))
 '(avy-lead-face-2 ((t (:foreground "white" :background "blue")))))

;; Do not enable other minibuffer completion UIs alongside Vertico
;; (avoids conflicting behaviour / weird RET / *Completions* buffer surprises)
(fido-mode -1)
(icomplete-mode -1)
(icomplete-vertical-mode -1)

;; Minibuffer UI (candidates shown in minibuffer; RET accepts normally)
(use-package vertico
  :init
  (vertico-mode 1))

;; Optional but strongly recommended: richer annotations in minibuffer
;; (use-package marginalia
;;   :init
;;   (marginalia-mode 1))

;; Flexible matching: space-separated patterns in any order
(use-package orderless
  :init
  (setq completion-styles '(orderless basic)
        completion-category-defaults nil
        completion-category-overrides
        '((file (styles basic partial-completion))
          (command (styles orderless))
          (buffer (styles orderless)))))

(defun consult-fd-all (&optional dir initial)
  "Like `consult-fd', but include hidden and ignored files.
Adds --hidden and --no-ignore for this invocation only, leaving
`consult-fd-args' and `consult-fd' itself unchanged."
  (interactive)
  (let ((consult-fd-args
         (append (if (listp consult-fd-args)
                      consult-fd-args
                    (list consult-fd-args))
                 '("--hidden" "--no-ignore"))))
    (consult-fd dir initial)))

;; Consult commands
(use-package consult
  :bind (("C-S-s"   . consult-line-multi)
         ("C-c b"   . consult-buffer)
         ("C-c SPC" . consult-buffer)
         ("M-y"     . consult-yank-pop)
         ("C-c r"   . consult-ripgrep)
         ("C-c f"   . consult-fd-all)
         ("C-c i"   . consult-imenu)))

;; Isearch with Avy jumps and Consult for longer searches.
(use-package ace-isearch
  :demand t
  :bind (("C-s" . isearch-forward))
  :config
  (setq ace-isearch-function 'avy-goto-word-1
        ace-isearch-input-length 4
        ace-isearch-function-from-isearch 'ace-isearch-consult-line-from-isearch)
  (define-key isearch-mode-map (kbd "C-'") #'ace-isearch-jump-during-isearch)
  (global-ace-isearch-mode 1))

;; Context actions for minibuffer candidates / thing at point
(use-package embark
  :bind (("C-c ." . embark-act)
         ("C-c ;" . embark-dwim)
         ("C-h B" . embark-bindings))
  :init
  ;; Replace the default prefix-help-command with a contextual bindings view.
  (setq prefix-help-command #'embark-prefix-help-command)
  :config
  ;; Keep action buffers out of the way.
  (add-to-list 'display-buffer-alist
               '("\\`\\*Embark Collect \\(Live\\|Completions\\)\\*"
                 nil
                 (window-parameters (mode-line-format . none)))))

(use-package embark-consult
  :after (embark consult)
  :hook (embark-collect-mode . consult-preview-at-point-mode))

;; Autocomplete popup
(use-package company
  :defer t                            ; load only when needed
  :hook (prog-mode . company-mode)

  :init
  ;; safe settings — no lambdas, no maps here
  (setq company-minimum-prefix-length 1
        company-tooltip-limit 20
	company-format-margin-function nil
        company-selection-wrap-around t
        company-require-match nil)

  :config
  ;; this sets the delay to nil (ie off) when in an area
  ;; that emacs believes is a comment, and anywhere
  ;; else the delay is 0.05.
  (setq company-idle-delay
        (lambda () (if (nth 4 (syntax-ppss)) nil 0.05)))

  :bind
  (:map company-active-map
   ("TAB"   . company-complete-selection)
   ("<tab>" . company-complete-selection)))

;; AI
(use-package exec-path-from-shell
  :init
  (setq exec-path-from-shell-variables
        '("ANTHROPIC_API_KEY"
          "OPENAI_API_KEY"
          "OLLAMA_API_BASE"
          "OPENAI_API_URL"
          "ANTHROPIC_API_URL"
          "ECA_CONFIG"
          "XDG_CONFIG_HOME"
          "PATH"
          "MANPATH"))
  ;; For macOS and Linux GUI environments
  (when (memq window-system '(mac ns x))
    (exec-path-from-shell-initialize)))

;; When it uses the API key, it messes up my ECA
;; environment, because the API key does *not* have the
;; latest models. Instead, I have use ECA's 'pro' authentication flow
;; for my plus account. But if it has an API key, it always seems to use it,
;; even if I correctly use the 'pro' authentication.
(setenv "OPENAI_API_KEY" nil)

(use-package eca
  :after eca-chat
  :init
  ;; Force ECA to always use this model regardless of server defaultModel.
  :config
  (defun my/eca-chat--yank-considering-image-maybe (orig-fn &rest args)
    "In terminal Emacs, bypass ECA's clipboard probing and run the original yank func."
    (if (display-graphic-p)
        (apply orig-fn args)
      (apply (car args) (cdr args))))

  (advice-add
   'eca-chat--yank-considering-image
   :around
   #'my/eca-chat--yank-considering-image-maybe)

  ;; In ECA chat buffers, keep expandable-block navigation ergonomic.
  (defun my/eca-chat-buffer-bindings ()
    "Apply preferred local bindings in `eca-chat-mode` buffers."
    (interactive)
    ;; Preferred navigation keys.
    (local-set-key (kbd "C-M-n") #'eca-chat-go-to-next-expandable-block)
    (local-set-key (kbd "C-M-p") #'eca-chat-go-to-prev-expandable-block)
    ;; Drop the default C-c arrow bindings in this buffer.
    (local-set-key (kbd "C-c <down>") nil)
    (local-set-key (kbd "C-c <up>") nil)
    ;; In terminal Emacs, make TAB/C-i (and C-c variants) reliably toggle
    ;; expandable blocks in ECA chat.
    (unless (display-graphic-p)
      
      (local-set-key (kbd "TAB") #'eca-chat--key-pressed-tab)
      (local-set-key (kbd "<tab>") #'eca-chat--key-pressed-tab)
      ;; (local-set-key (kbd "<tab>") #'eca-chat-toggle-expandable-block)
      (local-set-key (kbd "C-i") #'eca-chat-toggle-expandable-block)
      (local-set-key (kbd "C-c TAB") #'eca-chat-toggle-expandable-block)
      (local-set-key (kbd "C-c C-i") #'eca-chat-toggle-expandable-block)))

  (add-hook 'eca-chat-mode-hook #'my/eca-chat-buffer-bindings))

(setq eca-chat-trust-use-icon-library nil)

;; Agent shell
(defvar launch-agent-on-startup nil)
(defvar-local my/agent-shell-resume-window nil
  "Window to reuse when this resumed shell is first displayed.")

(defun my/quick-launch-agent-shell ()
  "Start a fresh Codex shell with medium reasoning, without selection prompts."
  (interactive)
  (require 'agent-shell)
  (require 'agent-shell-openai)
  (let ((agent-shell-session-strategy 'new)
        (config (agent-shell-openai-make-codex-config)))
    (map-put! config :default-config-options
              (lambda () '(("reasoning_effort" . "medium"))))
    (agent-shell-start :config config)))

(defun my/resume-agent-shell ()
  "Pick a Codex conversation and reuse the existing Agent Shell pane."
  (interactive)
  (require 'agent-shell)
  (require 'agent-shell-openai)
  (let* ((agent-shell-session-strategy 'prompt)
         (window (if (derived-mode-p 'agent-shell-mode)
                     (selected-window)
                   (seq-some (lambda (buffer) (get-buffer-window buffer))
                             (agent-shell-buffers))))
         (buffer (agent-shell-start :config (agent-shell-openai-make-codex-config))))
    ;; The picker finishes asynchronously; remember the pane in the new buffer.
    (with-current-buffer buffer
      (setq-local my/agent-shell-resume-window window))))

(defcustom my/agent-shell-solo nil
  "When non-nil, Agent Shell takes over the sole window at startup.
Otherwise it opens to the right of the initial window."
  :type 'boolean
  :group 'my-init
  :initialize #'custom-initialize-default)

(defun my/launch-agent-on-startup ()
  "Open Agent Shell at startup when `launch-agent-on-startup' is non-nil.
With `my/agent-shell-solo' it replaces the initial window, so the
session starts in Agent Shell with no scratch buffer beside it."
  (when launch-agent-on-startup
    (require 'agent-shell)
    (if my/agent-shell-solo
        (progn
          (delete-other-windows)
          (with-current-buffer (my/quick-launch-agent-shell)
            (when-let* ((scratch (get-buffer "*scratch*")))
              (unless (get-buffer-window scratch)
                (kill-buffer scratch)))))
      (select-window (split-window-right))
      (my/quick-launch-agent-shell))))

(add-hook 'window-setup-hook #'my/launch-agent-on-startup)

(defun my/agent-shell-display-buffer (buffer alist)
  "Display BUFFER and dedicate its window, using display action ALIST."
  (when-let* ((window (or (let ((target (buffer-local-value
                                       'my/agent-shell-resume-window buffer)))
                           (when (window-live-p target)
                             (set-window-dedicated-p target nil)
                             (set-window-buffer target buffer)
                             (with-current-buffer buffer
                               (setq my/agent-shell-resume-window nil))
                             target))
                         (display-buffer-reuse-window buffer alist)
                         (display-buffer-same-window buffer alist)
                         (display-buffer-pop-up-window buffer alist))))
    (set-window-dedicated-p window t)
    window))

;; agent-shell requires transient itself; it is loaded via init-packages.el.
(use-package agent-shell
  :custom
  (agent-shell-show-welcome-message nil)
  (agent-shell-header-style 'text)
  ;; Keep other buffers from replacing the Agent Shell pane.
  (agent-shell-display-action
   '(my/agent-shell-display-buffer)))

;; Flyspell popup correction menu

(use-package flyspell
  :ensure nil)

(use-package flyspell-correct
  :after flyspell
  :bind (:map flyspell-mode-map
              ("C-c $" . flyspell-correct-wrapper)
              ("C-c 4" . flyspell-correct-wrapper)
              ))

;; Time converter
(defun my/unix-to-local-time (timestamp)
  "Convert a Unix TIMESTAMP string into a readable local date and time.
If TIMESTAMP is empty, displays the current local time.
If a timestamp is provided, appends the time difference from now."
  (interactive "sEnter Unix Timestamp (leave empty for current time): ")
  (if (string-empty-p timestamp)
      ;; Scenario A: Empty input -> Just print current time
      (message "Local time: %s" (format-time-string "%Y-%m-%d-%H:%M" (current-time)))
    
    ;; Scenario B: Timestamp provided -> Calculate differences
    (let* ((target-secs (string-to-number timestamp))
           (current-secs (float-time (current-time)))
           (diff-secs (abs (- target-secs current-secs)))
           
           ;; Proper math to break down total seconds
           (hours (truncate (/ diff-secs 3600)))
           (minutes (truncate (/ (mod diff-secs 3600) 60)))
           (remaining-secs (mod (truncate diff-secs) 60))
           
           ;; Determine if the target time is in the past or the future
           (direction (if (< target-secs current-secs) "ago" "from now"))
           
           (formatted-time (format-time-string "%Y-%m-%d %H:%M:%S" (seconds-to-time target-secs))))
      
      (message "Local time: %s (%d:%d:%d %s)" 
               formatted-time hours minutes remaining-secs direction))))


;; ---------------------------------------------------------------------
;; Dired QuickInstalledFromEmacs (GNU/Linux only)
;; ---------------------------------------------------------------------

(when (and (eq system-type 'gnu/linux)
           (not (file-remote-p user-emacs-directory)))
  (defconst my/quick-install-desktop-marker "X-QuickInstalledFromEmacs=true")

(defun my/quick-install--slug (text)
  "Convert TEXT to a lowercase command-safe slug."
  (let ((slug (downcase (replace-regexp-in-string "[^[:alnum:]]+" "-" text))))
    (replace-regexp-in-string "\\`-\\|-\\'" "" slug)))

(defun my/quick-install--desktop-escape (value)
  "Escape VALUE for a Desktop Entry string field."
  (replace-regexp-in-string
   "\n" "\\\\n"
   (replace-regexp-in-string "\\\\" "\\\\\\\\" value t t)
   t t))

(defun my/quick-install--exec-quote (path)
  "Format PATH as one argument in a Desktop Entry Exec field."
  (if (string-match-p "\\`[[:alnum:]_./+:-]+\\'" path)
      path
    (concat "\""
            (replace-regexp-in-string
             "[\\\\\"`$]" "\\\\\\&" path)
            "\"")))

(defun my/quick-install--yes-by-default-p (prompt)
  "Ask PROMPT as a yes-or-no question whose default is yes."
  (string-match-p
   "\\`[Yy]"
   (read-string (concat prompt " [Y/n] ") nil nil "y")))

(defun my/quick-install--find-icon (directory executable)
  "Return a likely icon in DIRECTORY for EXECUTABLE, or nil."
  (let* ((base (file-name-base executable))
         (names (list (concat base ".svg") (concat base ".png")
                      "icon.svg" "icon.png" "logo.svg" "logo.png")))
    (seq-find #'file-exists-p
              (mapcar (lambda (name) (expand-file-name name directory)) names))))

(defun my/quick-install--desktop-value (file key)
  "Read KEY from Desktop Entry FILE, returning nil when absent."
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    (when (re-search-forward
           (concat "^" (regexp-quote key) "=\\(.*\\)$") nil t)
      (match-string-no-properties 1))))

(defun my/quick-install--managed-p (desktop-file)
  "Return non-nil when DESKTOP-FILE was generated by this configuration."
  (string= (my/quick-install--desktop-value
            desktop-file "X-QuickInstalledFromEmacs")
           "true"))

(defun my/quick-install--refresh-desktop-database ()
  "Refresh the user desktop application database when supported."
  (when-let* ((program (executable-find "update-desktop-database")))
    (call-process program nil nil nil
                  (expand-file-name "~/.local/share/applications"))))

(defun my/dired-register-desktop-app ()
  "Register the executable at point for shell and desktop-menu launching."
  (interactive)
  (unless (derived-mode-p 'dired-mode)
    (user-error "This command can only be used in Dired"))
  (let* ((source (expand-file-name (dired-get-file-for-visit)))
         (directory (file-name-directory source)))
    (unless (and (file-regular-p source) (file-executable-p source))
      (user-error "File is not an executable regular file: %s" source))
    (let* ((default-name (file-name-base source))
           (display-name (read-string "Application name: " default-name))
           (default-command (my/quick-install--slug display-name))
           (command-name (read-string "Shell command name: " default-command))
           (command-name (my/quick-install--slug command-name))
           (use-symlink
            (my/quick-install--yes-by-default-p
             (format "Symlink as ~/.local/bin/%s?" command-name)))
           (bin-directory (expand-file-name "~/.local/bin"))
           (launcher (if use-symlink
                         (expand-file-name command-name bin-directory)
                       source))
           (applications-directory
            (expand-file-name "~/.local/share/applications"))
           (desktop-file
            (expand-file-name
             (format "quick-installed-%s.desktop" command-name)
             applications-directory))
           (found-icon (my/quick-install--find-icon directory source))
           (icon-default (or found-icon "applications-games"))
           (icon (read-string "Icon path or theme icon: " icon-default))
           (comment (read-string "Comment (optional): ")))
      (when (string-empty-p command-name)
        (user-error "The shell command name cannot be empty"))
      (when (and (file-exists-p desktop-file)
                 (not (my/quick-install--managed-p desktop-file)))
        (user-error "Refusing to overwrite unmanaged desktop entry: %s"
                    desktop-file))
      (when use-symlink
        (make-directory bin-directory t)
        (cond
         ((and (file-symlink-p launcher)
               (equal (file-truename launcher) (file-truename source))))
         ((file-symlink-p launcher)
          (unless (yes-or-no-p
                   (format "Replace symlink %s -> %s? "
                           launcher (file-symlink-p launcher)))
            (user-error "Registration cancelled"))
          (delete-file launcher)
          (make-symbolic-link source launcher))
         ((file-exists-p launcher)
          (user-error "Refusing to replace non-symlink command: %s" launcher))
         (t
          (make-symbolic-link source launcher))))
      (make-directory applications-directory t)
      (with-temp-file desktop-file
        (insert "[Desktop Entry]\n"
                "Type=Application\n"
                "Version=1.0\n"
                "Name=" (my/quick-install--desktop-escape display-name) "\n")
        (unless (string-empty-p comment)
          (insert "Comment=" (my/quick-install--desktop-escape comment) "\n"))
        (insert "Exec=" (my/quick-install--exec-quote launcher) "\n"
                "TryExec=" launcher "\n"
                "Path=" directory "\n"
                "Icon=" icon "\n"
                "Terminal=false\n"
                "Categories=Game;\n"
                my/quick-install-desktop-marker "\n"
                "X-QuickInstallSource=" source "\n"
                "X-QuickInstallLauncher=" launcher "\n"
                "X-QuickInstallUsesSymlink="
                (if use-symlink "true" "false") "\n"))
      (set-file-modes desktop-file #o644)
      (my/quick-install--refresh-desktop-database)
      (message "Registered %s as %s%s"
               display-name desktop-file
               (if use-symlink (format " and ~/.local/bin/%s" command-name) "")))))

(defun my/quick-install--orphan-p (desktop-file)
  "Return non-nil when managed DESKTOP-FILE has no valid launcher."
  (let* ((launcher (my/quick-install--desktop-value
                    desktop-file "X-QuickInstallLauncher"))
         (uses-symlink
          (string= (my/quick-install--desktop-value
                    desktop-file "X-QuickInstallUsesSymlink")
                   "true")))
    (or (not launcher)
        (if uses-symlink
            (not (and (file-symlink-p launcher)
                      (file-executable-p launcher)))
          (not (and (file-regular-p launcher)
                    (file-executable-p launcher)))))))

(defun my/quick-install--managed-desktop-files ()
  "Return desktop entries owned by the Dired quick installer."
  (let ((directory (expand-file-name "~/.local/share/applications")))
    (when (file-directory-p directory)
      (seq-filter
       #'my/quick-install--managed-p
       (directory-files directory t "\\.desktop\\'" t)))))

(defun my/quick-install--safe-managed-symlink-p (desktop-file launcher)
  "Return non-nil when LAUNCHER is a removable symlink for DESKTOP-FILE."
  (let ((bin-directory (file-name-as-directory
                        (expand-file-name "~/.local/bin"))))
    (and launcher
         (string= (my/quick-install--desktop-value
                   desktop-file "X-QuickInstallUsesSymlink")
                  "true")
         (file-symlink-p launcher)
         (equal (file-name-directory (expand-file-name launcher))
                bin-directory))))

(defun my/cleanup-orphan-desktop-apps ()
  "Remove orphaned desktop apps created by `my/dired-register-desktop-app'."
  (interactive)
  (let* ((managed (my/quick-install--managed-desktop-files))
         (orphans (seq-filter #'my/quick-install--orphan-p managed)))
    (if (null orphans)
        (message "No orphaned QuickInstalledFromEmacs desktop apps found")
      (let ((summary
             (mapconcat
              (lambda (file)
                (format "• %s (%s)"
                        (or (my/quick-install--desktop-value file "Name")
                            (file-name-base file))
                        (or (my/quick-install--desktop-value
                             file "X-QuickInstallLauncher")
                            "missing launcher metadata")))
              orphans "\n")))
        (unless (yes-or-no-p
                 (format "Remove these orphaned desktop apps:\n%s\nProceed? " summary))
          (user-error "Cleanup cancelled"))
        (dolist (desktop-file orphans)
          (let ((launcher (my/quick-install--desktop-value
                           desktop-file "X-QuickInstallLauncher")))
            (when (my/quick-install--safe-managed-symlink-p
                   desktop-file launcher)
              (delete-file launcher))
            (delete-file desktop-file)))
        (my/quick-install--refresh-desktop-database)
        (message "Removed %d orphaned desktop app%s"
                 (length orphans) (if (= (length orphans) 1) "" "s"))))))

(defun my/desktop-launch--desktop-directories ()
  "Return XDG application directories in user-precedence order."
  (let* ((data-home (or (getenv "XDG_DATA_HOME")
                        (expand-file-name "~/.local/share")))
         (data-dirs (split-string
                     (or (getenv "XDG_DATA_DIRS")
                         "/usr/local/share:/usr/share")
                     path-separator t))
         (directories
          (append
           (list (expand-file-name "applications" data-home)
                 (expand-file-name
                  "~/.local/share/flatpak/exports/share/applications"))
           (mapcar (lambda (dir) (expand-file-name "applications" dir))
                   data-dirs)
           (list "/var/lib/flatpak/exports/share/applications"))))
    (seq-uniq directories #'string=)))

(defun my/desktop-launch--desktop-id (file directory)
  "Return the desktop ID for FILE relative to DIRECTORY."
  (replace-regexp-in-string
   "/" "-" (file-relative-name file directory) t t))

(defun my/desktop-launch--desktop-boolean-p (file key)
  "Return non-nil when desktop entry FILE has boolean KEY set to true."
  (string-equal-ignore-case
   (or (my/quick-install--desktop-value file key) "") "true"))

(defun my/desktop-launch--desktop-visible-p (file)
  "Return non-nil when FILE describes a visible launchable application."
  (let ((type (my/quick-install--desktop-value file "Type"))
        (try-exec (my/quick-install--desktop-value file "TryExec")))
    (and (string= type "Application")
         (not (my/desktop-launch--desktop-boolean-p file "Hidden"))
         (not (my/desktop-launch--desktop-boolean-p file "NoDisplay"))
         (or (not try-exec)
             (if (file-name-absolute-p try-exec)
                 (file-executable-p try-exec)
               (executable-find try-exec))))))

(defun my/desktop-launch--unique-label (base identity used-labels)
  "Return a unique label from BASE and IDENTITY, recording it in USED-LABELS."
  (let ((label base))
    (when (gethash label used-labels)
      (setq label (format "%s — %s" base identity)))
    (let ((suffix 2)
          (candidate label))
      (while (gethash candidate used-labels)
        (setq candidate (format "%s (%d)" label suffix)
              suffix (1+ suffix)))
      (puthash candidate t used-labels)
      candidate)))

(defun my/desktop-launch--category-prefix (file)
  "Return the declared category prefix for desktop entry FILE."
  (let* ((raw (my/quick-install--desktop-value file "Categories"))
         (categories (and raw (split-string raw ";" t))))
    (if categories
        (format "[%s] " (string-join categories ", "))
      "")))

(defun my/desktop-launch--desktop-candidates (used-labels)
  "Return visible XDG apps, recording candidate labels in USED-LABELS."
  (let ((seen-ids (make-hash-table :test #'equal))
        candidates)
    (dolist (directory (my/desktop-launch--desktop-directories))
      (when (file-directory-p directory)
        (dolist (file (directory-files-recursively directory "\\.desktop\\'"))
          (let ((desktop-id (my/desktop-launch--desktop-id file directory)))
            (unless (gethash desktop-id seen-ids)
              (puthash desktop-id t seen-ids)
              (when (my/desktop-launch--desktop-visible-p file)
                (let* ((name (or (my/quick-install--desktop-value file "Name")
                                 (file-name-base file)))
                       (base-label
                        (concat (my/desktop-launch--category-prefix file) name))
                       (label (my/desktop-launch--unique-label
                               base-label desktop-id used-labels)))
                  (push (cons label
                              (list :kind 'desktop :path file :id desktop-id))
                        candidates))))))))
    candidates))

(defun my/desktop-launch--candidates ()
  "Return visible XDG desktop applications sorted by display name."
  (let* ((used-labels (make-hash-table :test #'equal))
         (candidates (my/desktop-launch--desktop-candidates used-labels)))
    (sort candidates (lambda (left right) (string-lessp (car left) (car right))))))

(defun my/desktop-launch--detached-command (entry)
  "Return the detached command list needed to launch desktop ENTRY."
  (unless (eq (plist-get entry :kind) 'desktop)
    (user-error "Not a desktop application entry"))
  (let ((path (plist-get entry :path)))
    (unless (and path (file-readable-p path))
      (user-error "Desktop entry no longer exists: %s" path))
    (unless (executable-find "gio")
      (user-error "Cannot launch desktop entries because gio is unavailable"))
    (let ((application-command (list "gio" "launch" path)))
      (if-let* ((uwsm-app (executable-find "uwsm-app")))
          (append (list uwsm-app "--") application-command)
        application-command))))

(defun my/desktop-launch--detached (entry)
  "Launch ENTRY independently from the Emacs process lifecycle."
  (let ((command (my/desktop-launch--detached-command entry)))
    (if-let* ((setsid (executable-find "setsid")))
        (let ((status (apply #'call-process
                             setsid nil nil nil "-f" command)))
          (unless (and (integerp status) (zerop status))
            (user-error "Unable to detach launcher (setsid status %S)" status)))
      (let ((process (make-process
                      :name "my-launch"
                      :command command
                      :connection-type 'pipe
                      :buffer nil
                      :noquery t)))
        (set-process-query-on-exit-flag process nil)))
    (message "Launched %s" (plist-get entry :path))))

(defun my/desktop-launch ()
  "Select and launch a visible XDG desktop application."
  (interactive)
  (let* ((candidates (my/desktop-launch--candidates))
         (choice (and candidates
                      (completing-read "Desktop app: " candidates nil t)))
         (entry (and choice (cdr (assoc choice candidates)))))
    (unless entry
      (user-error "No launchable desktop applications were found"))
    (my/desktop-launch--detached entry)))

(with-eval-after-load 'dired
  (define-key dired-mode-map (kbd "C-c d r") #'my/dired-register-desktop-app)
  (define-key dired-mode-map (kbd "C-c d c") #'my/cleanup-orphan-desktop-apps)
  (easy-menu-define my/dired-quick-install-menu dired-mode-map
    "Register and reconcile user-installed desktop applications."
    '("Quick Install"
      ["Register as Desktop App" my/dired-register-desktop-app t]
      ["Cleanup Orphan Desktop Apps" my/cleanup-orphan-desktop-apps t]))))


;;; Tools
(use-package rg
  :config
  (setq xref-search-program 'ripgrep))

(use-package flycheck
  :hook (prog-mode . flycheck-mode))

(use-package magit)
