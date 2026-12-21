;;;  -*- coding: utf-8; lexical-binding: t -*- 

;;; Intro:
;;; See https://github.com/patrickt/emacs for inspiration.
;;; See https://github.com/LionyxML/emacs-kick to build upon kickstarter config.

;;; Emacs Wiki:
;;; EmascForMacOS, https://www.emacswiki.org/emacs/EmacsForMacOS

;;; Magit: Essential Settings
;;; See https://docs.magit.vc/magit/Essential-Settings.html

;;; Commentary:
;;; - C-h f custom-file to see the function decl;
;;; - C-h v custom-file to see the variable decl and example of custom-file usage.

;;; TBD:
;;; - expand-region (C-=): add custom org block inner expansion to select only
;;;   content between #+begin_*/#+end_* without the delimiter lines; insert a
;;;   custom er/mark-org-block-inner step into er/try-expand-list before
;;;   er/mark-org-element via org-mode-hook.
;;;   NOTE: default Emacs workaround — `M-h` (org-mark-element) selects the
;;;   entire block incl. delimiters, then `M-w` copies it to the clipboard.

;; Package initialization first. In Emacs, a package is a collection of
;; Elisp code that extends the editor's functionality. Import this package
;; to add package archives. Then, add MELPA and nonGNU to the list of
;; package archives. By default, Emacs comes with ELPA configured.
(require 'package)
(add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/") t)
(add-to-list 'package-archives '("nongnu" . "https://elpa.nongnu.org/nongnu/") t)
(package-initialize)

;; The solution to auto-update Emacs built-in packages while
;; I am sitting on Emacs stable release, not building Emacs from source.
(setq package-install-upgrade-built-in t)

(defun delete-to-start-of-line ()
  "Delete all content from the cursor to the start of the line."
  (interactive)
  (delete-region (line-beginning-position) (point)))
(bind-key "s-<backspace>" 'delete-to-start-of-line)

;; reload emacs config
(defun reload-emacs-config ()
  "Reload emacs.el Emacs configuration file."
  (interactive)
  (load-file user-init-file))

;; create new empty *untitled* buffer
(defun create-empty-buffer () 
  "Create a new empty buffer."
  (interactive)
  (let ((buf (generate-new-buffer "untitled")))
    (switch-to-buffer buf)))

;; re-indent the entire emacs buffer
(defun indent-buffer ()
  "Indent an entire buffer."
  (interactive)
  (indent-region (point-min) (point-max)))

;; close the 2nd (split) window in the buffer
(defun close-current-window ()
  "Close the currently active split window."
  (interactive)
  (if (not (one-window-p))
      (delete-window)
    (message "Cannot close the only window")))

;; try to move right, fallback to down
(defun hamsternik/windmove-right-or-down ()
  "Switch focus on right or bottom window in buffer."
  (interactive)
  (unless (ignore-errors (windmove-right))
    (ignore-errors (windmove-down))))

(defun hamsternik/windmove-left-or-up ()
  "Switch focus on left or top window in buffer."
  (interactive)
  (unless (ignore-errors (windmove-left))
    (ignore-errors (windmove-up))))

(defvar hn/scratch-file
  (expand-file-name "scratch.txt" user-emacs-directory))
(defun hn/save-scratch ()
  "Save *scratch* buffer data in the local ~/.emacs.d file."
  (with-current-buffer "*scratch*"
    (write-region (point-min) (point-max) hn/scratch-file)))
(defun hn/restore-scratch ()
  "Restore *scratch* buffer from the local ~/.emacs.d file."
  (when (file-exists-p hn/scratch-file)
    (with-current-buffer "*scratch*"
      (delete-region (point-min) (point-max))
      (insert-file-contents hn/scratch-file))))

(defun hn/copy-line ()
  "Copy the current line including newline to the kill ring."
  (interactive)
  (kill-ring-save (line-beginning-position) (line-beginning-position 2))
  (message "Line copied"))

;; EMACS CONFIG
(use-package emacs
  :ensure nil
  :custom
  (display-line-numbers-type 'absolute)
  ;; global-visual-line mode.
  ;; Just wrap visually, keep normal line navigation. The mode both display and navigation,
  ;; e.g. navigation commands works on /logical lines/ (actual newlines in the buffer). That means
  ;; if the line is wrapped into a new line in visual-line-mode, C-a/C-e will not navigate to the end
  ;; of the /real/ line. Instead you will stop at the end of current /visual/ line.
  (global-visual-line-mode -1) ;; try out if you are OK to adapt with changed navigation behavior.
  ;; [!NOTE]: This code does not work for the *scratch* buffer specifically. Need to store *scratch* buffer content manually to a file.
  ;;(setq desktop-buffers-not-to-save (delete "\\*scratch\\*" desktop-buffers-not-to-save))
  (inhibit-startup-screen t)
  ;; disable the use of tabs for indentation (spaces instead)
  (indent-tabs-mode nil)
  ;; enable indentation+completion using the TAB key
  (tab-always-indent 'complete)
  ;; disable Ispell completion function in Emacs 30+ and try 'cape-dict as an alternative
  (text-mode-ispell-word-completion nil)
  (tab-width 4)
  (use-short-answers t)
  (visible-bell t)

  ;; M-! alternative to C-;
  :bind (("C-;" . async-shell-command)
         ;;; C-x KEYBINDS
         ("C-x r" . undo-redo)
         ("C-x C-/" . 'comment-or-uncomment-region)
         ;; Fix the indentation of an entire buffer.
	     ;; To indent a region, highlight the text and use C-i.
         ("C-x C-i" . 'indent-buffer)
         ;;; C-c KEYBINDS
         ("C-c C-r" . 'reload-emacs-config)         
         ("C-c o" . buffer-menu)
         ;; re-bind `eval-last-sexp` with `eval-buffer` to evaluate an entire buffer atm
         ;;("C-x C-e" . 'eval-buffer)
         ;; bind `eval-last-sexp` to a non-standard key bind
         ;;("C-c C-e" . 'eval-last-sexp)
         ("C-c n" . 'create-empty-buffer)
         ("C-c r" . 'rename-buffer)
         ("M-p" . yank)
         ("M-P" . yank-pop)
         ;; Bind =Yank from kill-ring=
         ("M-W" . 'hn/copy-line))

  :bind (:map minibuffer-local-map
              ("M-p" . yank)
              ("M-P" . yank-pop))
  
  :hook
  (fundamental-mode . outline-minor-mode)
  (text-mode . outline-minor-mode)
  (prog-mode . display-line-numbers-mode)
  (prog-mode . hs-minor-mode)

  :config
  ;;(auto-save-default nil) ;; disable automatic saving on buffers.
  ;; Restore the last session (open files, window layout) on startup.
  ;; *scratch* contents are not saved, see the note in :custom above.
  (desktop-save-mode 1)
  ;; Always save the session on quit, without the "Save desktop?" prompt
  ;; (the default `ask-if-new' asks until a desktop file exists).
  (setq desktop-save t)
  (delete-selection-mode 1)
  ;; enables `auto-revert-mode` globally, makes emacs automatically reload files if they are modified outside of emacs
  (global-auto-revert-mode 1)

  ;; Word wrapping settings.
  (setq-default word-wrap t) ;; wrap at word boundaries.
  (setq-default truncate-lines nil) ;; do not truncate long lines (only visually).

  ;; `load-theme' evaluates theme files in a temp buffer, and Emacs 31 warns
  ;; when one lacks a `lexical-binding' cookie (gruber-darker-theme does).
  ;; Suppress only the buffer variant; files loaded by name still warn.
  ;; TODO: drop this once https://github.com/rexim/gruber-darker-theme/pull/28
  ;; (adds the cookie) is merged and the theme is upgraded.
  (with-eval-after-load 'warnings
    (add-to-list 'warning-suppress-log-types
                 '(files missing-lexbind-cookie eval-buffer)))
  
  ;; Set custom filepath to keep all nongnu/melpa plugins.
  ;; macOS/Darwin: ~/.config/emacs/custom.init.el
  ;; Linux/WSL: ~/.emacs.d/custom.init.el
  (setq custom-file "~/.config/emacs/custom.init.el")
  (load custom-file)

  ;; disable all built-in panels in Emacs in GUI mode
  ;; A daemon has no GUI frame at startup, so check `daemonp' too.
  (when (or (window-system) (daemonp))
    (tool-bar-mode 0)
    (scroll-bar-mode 0)
    (menu-bar-mode 0))
  
  ;; macOS Command is a built-in Super key `s`
  (when (eq system-type 'darwin)
    (bind-key "s-Z" 'undo-redo)
    ;; to find a project-specific file, Xcode-related
    (bind-key "s-O" #'project-find-file)
    ;; to switch between emacs buffer
    (bind-key "s-S" #'switch-to-buffer)
    (bind-key "s-w" 'close-current-window)
    (bind-key "s-/" 'comment-line)
    (bind-key "s-\\" #'split-window-right)
    (bind-key "s-|" #'split-window-below)
    (bind-key "s-{" 'hamsternik/windmove-left-or-up)
    (bind-key "s-}" 'hamsternik/windmove-right-or-down)
    ;; In a daemon, Cmd-Q closes only this client's frames; the daemon keeps running.
    (when (daemonp)
      (bind-key "s-q" #'save-buffers-kill-terminal)))

  ;; macOS re-map all control keys
  (when (eq system-type 'darwin)
    ;; make Commnad key act as Meta
    (setq mac-command-modifier 'meta)
    ;; keep Option/Alt as Meta
    (setq mac-option-modifier 'meta)
    ;; make Control stay as Control
    (setq mac-control-modifier 'control)
    ;; optional: make right Command act as Super instead
    (setq mac-right-command-modifier 'super))

  (add-hook 'kill-emacs-hook 'hn/save-scratch)
  (add-hook 'after-init-hook 'hn/restore-scratch)

  ;; Share the kill ring with the macOS clipboard.
  (setq select-enable-clipboard t)
  ;; By default symlink extension is irrelevant, Emacs uses the target file's extension.
  ;; This tells Emacs to use the /symlink's name/ for mode detection instead of resolving
  ;; to the target. E.g. jjournal.org as symlink -> org-mode would work. 
  (setq find-file-visit-truename nil)
  ;; Silently follow synlinks to their real files (no prompt), where:
  ;; /ask/ - prompt every time (set by default)
  ;; /t/ - always follow silently
  ;; /nil/ - never follow, open the symlink as-is
  (setq vc-follow-symlinks t))

;; EMACS POST-CONFIG

;; keeping auto-save files enabled but moving files to a central dir:
(make-directory (expand-file-name "auto-save/" user-emacs-directory) t)
(setq auto-save-file-name-transforms
      `((".*" ,(expand-file-name "auto-save/" user-emacs-directory) t)))

;; EMACS FACE FONT
;; Font platform-specific platform configuration
(defun hn/setup-fonts ()
    "Set the default face font, its Latin fallbacks, weight and height."
    (cond
     ;; macOS: use preferred fonts: Fira Code, Iosevka, Roboto Mono
     ((eq system-type 'darwin)
      (setq mac-allow-anti-aliasing t)
      ;; Use only installed fonts: the first one becomes the default face,
      ;; the rest are Latin fallbacks. Missing fonts are skipped, not errors.
      (let ((fonts (seq-filter (lambda (name) (find-font (font-spec :name name)))
                               '("Roboto Mono" "Fira Code" "Iosevka"))))
        (when fonts
          (set-face-attribute 'default nil :font (car fonts))
          ;; Fontsets only exist with a window system; skip in `emacs --batch'.
          (when (fboundp 'set-fontset-font)
            (dolist (name (cdr fonts))
              (set-fontset-font t 'latin name nil 'append))))))
     (t ;; on Windows/WSL/Linux: use Fira Code, and fallback to monospace
      (if (find-font (font-spec :name "Fira Code"))
          (set-face-attribute 'default nil :font "Fira Code-14")
        (set-face-attribute 'default nil :font "monospace-14"))))
    (set-face-attribute 'default nil
                        :weight 'light
                        :height 140))

(defun hn/setup-fonts-on-first-gui-frame ()
    "Run `hn/setup-fonts' once, on the first GUI frame of a daemon."
    ;; `find-font' sees no GUI fonts from a terminal frame; wait for a GUI one.
    (when (display-graphic-p)
        (hn/setup-fonts)
        (remove-hook 'server-after-make-frame-hook #'hn/setup-fonts-on-first-gui-frame)))

;; A daemon has no GUI frame at startup, so `find-font' finds nothing yet.
(if (daemonp)
    (add-hook 'server-after-make-frame-hook #'hn/setup-fonts-on-first-gui-frame)
  (hn/setup-fonts))

;; buffer variable: line spacing, lives out of 'set-face-attribute
(setq-default line-spacing 0.175)

;;; ANSI-COLOR
;; enable ANSI color support in compilation buffers
;; based on https://github.com/anschwa/emacs.d?tab=readme-ov-file#ansi-color-codes
;; FIXME: broken ansi symbols in standard fish greeting message when run `C-x p s` shell
(use-package ansi-color
  :ensure nil  ;; built-in package
  :hook
  ;; Modren shell-mode ANSI color support (Emacs 28+)
  (shell-mode . hn/setup-shell-ansi-color)
  (compilation-filter . hn/colorize-compilation-buffer)
  
  :config
  (defun hn/setup-shell-ansi-color ()
    "Setup modern ANSI color handling for shell-mode."
    ;; Remove the old processor if present
    (setq-local comint-output-filter-functions
		        (remove 'ansi-color-process-output comint-output-filter-functions))
    ;; Add the new region-based processor
    (add-hook 'comint-output-filter-functions
	          #'ansi-color-apply-on-region nil t))
  
  (defun hn/ansi-color (&optional beg end)
    "Interpret ANSI color escape sequence by colorifying content.
Operate on selected region or whole buffer."
    (interactive
     (if (use-region-p)
	     (list (region-beginning) (region-end))
       (list (point-min) (point-max))))
    (let ((inhibit-read-only t))
      (ansi-color-apply-on-region beg end)))

  (defun hn/colorize-compilation-buffer ()
    "Colorize compilation buffer by interpreting ANSI color codes."
    (let ((inhibit-read-only t))
      (ansi-color-apply-on-region compilation-filter-start (point))))  
  )

;;; DIRED
;; the directory editor
;; https://www.gnu.org/software/emacs/manual/html_node/emacs/Dired.html
(use-package dired
  :ensure nil ; built-in, no need to install
  :bind (:map dired-mode-map) (";" . shell-command)
  :bind (:map dired-mode-map) ("-" . dired-up-directory)
  
  :config
  ;; When set to 't it does not leak buffers, killing previous opened one.
  (setq dired-kill-when-opening-new-dired-buffer t)
  (setq dired-dwim-target t))

(setq dired-use-ls-dired nil)
;; (setq initial-buffer-choice t)
(setq initial-buffer-choice (lambda () (dired "~")))

;; !TIP: use `g` to refresh the buffer to see the latest changed in the dir
;; auto-refresh dired buffers when files change
(add-hook 'dired-mode-hook 'auto-revert-mode)

;; DOC-VIEW
(use-package doc-view
  :ensure nil
  :mode ("\\.pdf\\'" . doc-view-mode)
  :custom
  (doc-view-resolution 300)
  (doc-view-continuous t))

;;; EDITORCONFIG
;; https://github.com/editorconfig/editorconfig-emacs
;; EditorConfig plugin for Emacs
;; If you're using Emacs≥30, then support for EditorConfig is bundled directly with Emacs and all you need to do is:
(use-package editorconfig
  :ensure t
  :config
  (editorconfig-mode 1))

;;; ELDOC
;; Eldoc provides helpful inline documentation for functions and variables
;; in the minibuffer, enhancing the development experience. It can be
;; particulary useful in programming modes, as it helps you to understand
;; the context of functions as you type. The following line enables Eldoc
;; globally for all files.
(use-package eldoc
  :ensure nil
  :config
  ;; automatically fetch doc help
  (setq eldoc-idle-delay 0.1)
  ;; use the "K" floating help instead
  (setq eldoc-echo-area-use-multiline-p nil)
  ;; FIXME: set to `t` if you want docs on the echo area
  (setq eldoc-echo-area-display-truncation-message nil)
  :init
  (global-eldoc-mode))

;; ELECTRIC-PAIR-MODE
;; A built-in minor mode that automatically insert matching closing delimeters
;; when you type an opening one. Also handles the reverse intelligently, e.g.
;; typing a delimeter when it is already exist, then elec-mode skips the duplicate.
(use-package elec-pair
  :ensure nil
  :hook (prog-mode . electric-pair-local-mode))

;; FLYCHECK, https://github.com/flycheck/flycheck
;; On the fly syntax checking for GNU Emacs.
(use-package flycheck
  :ensure t
  ;; flycheck + tidy -- spec-level HTML validation, catches attributes/tag typo
  ;; `sudo apt install tidy` on Linux, then `tidy -e index.html` to lint.
  :hook (mhtml-mode . flycheck-mode))

;; FLYMAKE
;; Flymake is an on-the-fly syntax checking extension that provides
;; real-time feedback about erros and warnings in your code as you write.
;; The configuration below activates Flymake mode in programming buffers.
(use-package flymake
  :ensure nil
  :defer t
  :hook (prog-mode . flymake-mode)
  :custom
  (flymake-margin-indicators-string
   '((error "!»" compilation-error)
     (warning "»" compilation-warning)
     (note "»" compilation-info))))

;;; FLYSPELL
(use-package flyspell
  :ensure nil
  :config
  (setq ispell-program-name "aspell")
  (define-key flyspell-mode-map (kbd "C-;") nil))

;; MODUS-THEMES
;; https://github.com/protesilaos/modus-themes
(use-package modus-themes
  :ensure nil
  :demand t
  :init
  ;; Built-in modus-themes.el lives in etc/themes, outside `load-path',
  ;; so plain `require' fails unless the GNU ELPA package is installed.
  (require-theme 'modus-themes t)
  :config
  (setq mode-line-compact nil)
  (setq modus-themes-common-palette-overrides
	    '((bg-mode-line-active bg-blue-subtle)
	      (fg-mode-line-active fg-main)
	      (border-mode-line-active bg-blue-subtle)
	      (border-mode-line-inactive bg-dim)
	      (bg-region bg-hl-line) ;; OR alternative 'bg-lavender color
	      (fg-region unsepcified)))

  ;; Finally, load your theme of choice:
  ;; - modus-operandi, the light theme
  ;; - modus-vivdendi, the dark theme
  ;; OR switch between them via: M-x modus-themes-toggle

  ;; Load theme 
  (load-theme 'modus-vivendi :no-confirm))
;; (load-theme 'gruber-darker' t)


;; ORG-MODE
;; Org mode is a powerful system for organizing and managing your notes,
;; tasks, and documents in plain text. It offers features like task
;; management, outlining, scheduling, and much mroe, making it a versatile
;; tool for productivity. The configuration below simply deferes loading
;; Org-mode until it is explicitly needed, which can help speed up Emacs
;; startup time.
(use-package org
  :ensure nil
  :custom
  (org-todo-keywords
   '((sequence "TODO(t)" "IN-PROGRESS(p)" "|" "CANCELED(c)" "DONE(d)")))
  (org-todo-keyword-faces
   '(("CANCELED" . (:foreground "yellow" :weight bold :underline nil))))
  ;; Format: (INACTIVE-FORMAT . ACTIVE FORMAT)
  ;; %a abbreviated day name
  ;; %b abbreviated month name
  ;; %d day of month
  ;; %Y year
  (org-time-stamp-custom-formats '("<%a, %b %d %Y>" . "<%a, %b %d %Y>"))
  ;; Optional: to turn on custom format by-default.
  (org-display-custom-times t)
  (browse-url-browser-function 'browse-url-default-browser)
  (org-startup-with-inline-images t) ;; Auto-display images on file open.
  (org-image-actual-width nil) ;; Use #+ATTR_ORG :width to control size.
  
  :custom-face
  (org-headline-done
   ;; To see available colors run M-x list-colors-display RET.
   ((t (:foreground "gray60"))))
  
  :config
  ;; TODO Review orgmode doc 17.2 Structure Templates
  ;; to insert empty structural blocks or to wrap existing text in such a block.
  (require 'org-tempo))

(use-package project
  :ensure nil
  ;; `project-switch-commands' only builds the `C-x p p' menu; bind the same
  ;; keys in `project-prefix-map' so that `C-x p <key>' works in a project too.
  :bind (("C-x p ;" . project-async-shell-command)
         :map project-prefix-map
         ("y" . ghostel-project))
  :custom
  (project-switch-commands
   '((project-find-file "Find file" ?f)
     (project-find-regexp "Find regexp" ?g)
     (project-find-dir "Find directory" ?d)
     ;;     (project-eshell "Eshell" ?s)
     (ghostel-project "Ghostel" ?y)
     (agent-shell-anthropic-start-claude-code "Start Claude Code" ?a))))

(use-package xref
  :ensure nil
  :custom
  (xref-search-program 'ripgrep))

;;; --- NONGNU / MELPA configuration.

;; https://github.com/magnars/expand-region.el
;; Emacs extension to increase selected region by semantic units.
(use-package expand-region
  :ensure t
  :bind ("C-=" . er/expand-region))

;; https://github.com/protesilaos/denote
;; efficient file-naming scheme to organise files and write notes with Emacs.
(use-package denote
  :ensure t
  :config
  (defun nnotes/denote-create-note-in-project ()
    "Create a denote note in the current project dir path."
    (interactive)
    (let ((denote-directory (project-root (project-current t))))
      (call-interactively #'denote)))
  :bind ("C-c d n" . nnotes/denote-create-note-in-project))

;; https://github.com/dgutov/diff-hl
;; Emacs package for highlighting uncommited changes.
;;
;; KNOWN ISSUE: bogus full-file diff for symlinked buffers (e.g. jjournal.org → README.txt).
;; Root cause: diff-hl resolves the VC baseline via `buffer-file-name`, which for a symlink
;; is the symlink path. `vc-find-revision` (or equivalent) calls `git show HEAD:<symlink>`,
;; which returns the symlink blob content (the 10-byte target string "README.txt"), NOT the
;; actual file content. diff-hl then diffs that 1-line blob against the full buffer → marks
;; every line as changed. Combined with `diff-hl-flydiff-mode` (0.3s idle timer), this
;; produces 87% CPU usage on every keystroke in the affected buffer.
;; The entry point to investigate is `diff-hl-diff-against-head` (diff-hl.el) and how it
;; calls into VC to retrieve the HEAD revision content for a symlinked file path.
;; NOTE: the fix site is either in `diff-hl-diff-against-head` itself (resolve the symlink
;; before passing the path to VC) or deeper in the VC layer (how VC resolves file identity).
(use-package diff-hl
  :ensure t
  :config
  (setq diff-hl-draw-borders nil)
  (global-diff-hl-mode)
  (diff-hl-flydiff-mode)
  (add-hook 'magit-post-refresh-hook 'diff-hl-magit-post-refresh t)
  (add-hook 'find-file-hook
            (lambda ()
              (when (and buffer-file-name
                         (file-symlink-p buffer-file-name))
                (diff-hl-mode -1)))))

;; Refresh VC state after M-! shell commands so diff-hl updates.
;; Without this, diff-hl fringe indicators remain stale after
;; git operations (add/commit/push) run via shell-command.
;; 
;; TODO: not working yet - need to investigate further.
(advice-add 'shell-command :around
            (lambda (orig-fun &rest args)
              (let ((buf (current-buffer)))
                (apply orig-fun args)
                (with-current-buffer buf
                  (when buffer-file-name
                    (vc-refresh-state)
                    (when (fboundp 'diff-hl-update)
                      (diff-hl-update)))))))

(use-package git-auto-commit-mode
  :ensure t
  :defer t
  :config
  (setq gac-automatically-push-p t))

;; org-transclusion
;; https://github.com/nobiot/org-transclusion
;;
;; basic syntax to embed .org file in another .org file is:
;; #+transclude: [[file:<filename>.org]]
(use-package org-transclusion
  :ensure t
  :after org)


;; EXEC-PATH-FROM-SHELL
;; https://github.com/purcell/exec-path-from-shell
;; Make Emacs use the $PATH set up by the user's shell, e.g. macOS.
(use-package exec-path-from-shell
  :ensure t
  ;; A daemon started by launchd has a minimal PATH, so load it there too.
  :if (or (memq window-system '(mac ns x)) (daemonp))
  :config (exec-path-from-shell-initialize))

;; https://github.com/dakra/ghostel
;; Terminal emulator powered by libghostty
(use-package ghostel
  :vc (:url "https://github.com/dakra/ghostel"
            ;; NOTE: `':lisp-dir "lisp"`' is only required on Emacs <31.1
            :lisp-dir "lisp"
            :rev :newest))

;; TODO: latest ghostel is installed via `package-vc-selected-packages' in custom.init.el config file, but `C-h P ghostel RET' returns error.
;; Error: Opening input file: No such file or directory, ~/.config/emacs/elpa/ghostel/ghostel.el file.
;; Why? `C-h P` documentation is a separate cosmetic issue. 'describe-package' tries to open ghostel.el at the package root for the "soure" link,
;; but with `:lisp-dir "lisp"` the actual file is at lisp/ghostel.el. The autoloads and pkg descriptor were generated at the root, do 'describe-package'
;; does not know to look in 'lisp/' dir. It's a known limitation of 'package-vc' and ':lisp-dir'.

;;; AGENT-SHELL
;; https://github.com/xenodium/agent-shell
;; Drive Claude Code from Emacs through the Agent Client Protocol (ACP).
;; Needs the `claude-agent-acp' adapter on PATH (npm package @agentclientprotocol/claude-agent-acp).
;; `acp' and `shell-maker' are installed from MELPA as dependencies.
;; NOTE: `agent-shell-mode' derives from `comint-mode', not `shell-mode', so the corfu hooks
;; do not enable corfu there. Keep it that way: agent-shell has its own `@' and `/' completion.
(use-package agent-shell
    :ensure t
    :bind (("C-c a" . agent-shell-anthropic-start-claude-code) ; global map
           :map project-prefix-map
           ("a" . agent-shell-anthropic-start-claude-code))
    :config
    ;; Use the subscription login of the `claude' CLI (the package default, set explicitly).
    (setq agent-shell-anthropic-authentication
          (agent-shell-anthropic-make-authentication :login t))
    ;; The agent process starts with a minimal environment; pass the Emacs one (PATH, HOME).
    (setq agent-shell-anthropic-claude-environment
          (agent-shell-make-environment-variables :inherit-env t))
    ;; On resume, replay the entire conversation (`session/load'), not an empty buffer.
    (setq agent-shell-session-restore-verbosity 'full))

;;; MODE-LINE
;; https://github.com/dbordak/telephone-line
(use-package telephone-line
  :ensure t
  :config
  (setq telephone-line-lhs
        '((accent . (telephone-line-vc-segment))
          (nil . (telephone-line-buffer-segment))))
  (telephone-line-mode 1))

;;; CAPE
;; https://github.com/minad/cape
;; Completion at point extension. Cape provides Completion At Point Extensions which
;; can be used in combination with Corfu, Company or the default completion UI,
;; e.g. 'dabbrev as dynamic abbreviation. The completion backends used by
;; `completion-at-point` are so called `completion-at-point-functions` (Capfs).
;; BTW no need to configure the 'dabbrev built-in package for auto-complete feature,
;; as cape-dabbrev is a thin wrapper around the build-in 'dabbrev functionality.
;; It uses 'dabbrev under the hood with its default settings, which work well for most cases.
(use-package cape
  :ensure t
  :init
  (add-to-list 'completion-at-point-functions #'cape-dabbrev)
  (add-to-list 'completion-at-point-functions #'cape-file)
  :config
  (add-hook 'makefile-mode-hook
            (lambda ()
              (add-to-list 'completion-at-point-functions #'cape-file)
              (add-to-list 'completion-at-point-functions #'cape-dabbrev))))

;;; CORFU
;; https://github.com/minad/corfu
;; Corfu mode provides a text completion framework for Emacs build upon
;; a core Emacs abstraction: Completion-At-Point-Functions (CAPF).
;; It enhances the editing experience by offering context-aware suggestions as you
;; type. Highly customizable and can be integrated with various modes and languages.
;;
;; TODO:
;; To diagnose whether corfu is actually the culprit:
;; M-x toggle-debug-on-quit
;; Then when Emacs feels slow, hit C-g to get a backtrace showing what was running.
;; If corfu/cape frames dominate, that confirms it.
;; Alternatively, temporary disable corfu globally:
;; M-x global-corfu-mode RET, then see if the slowness disappear.
(use-package corfu
  :ensure t
  :demand t
  :custom
  ;; completes when hitting TAB /only/ 
  (corfu-auto t)
  ;; delay before popup; enable if corfu-auto is t
  (corfu-auto-delay 0.2)
  ;; trigger completion after typing 2 characters
  (corfu-auto-prefix 2)
  ;; quit popup if no match
  (corfu-quit-no-match t)
  ;; margin when scrolling completions
  (corfu-scroll-margin 5)
  ;; delay before showing documentation popup
  (corfu-popupinfo-delay 0.5)

  ;; since all makefile modes derive from prog-mode, the explicit makefile hooks are /redundant/.
  :hook ((prog-mode . corfu-mode)
         (shell-mode . corfu-mode)
         (eshell-mode . corfu-mode)
         (org-mode . corfu-mode)
         (markdown-mode . corfu-mode)
         (LaTeX-mode . corfu-mode))
  
  :config
  (corfu-popupinfo-mode 1)
  (add-hook 'org-mode-hook (lambda () (setq-local corfu-auto nil)))
  (add-hook 'markdown-mode-hook (lambda () (setq-local corfu-auto nil))))

;;; MARGINALIA
;; https://github.com/minad/marginalia
;; The `marginalia package provides helpful annotations next to
;; completion candidates in the minibuffer. The information on display
;; depends on the type of content. If it is about files, it shows
;; file permissions and the last modified date. If it is a buffer,
;; it shows the buffer size, major mode and other things.
(use-package marginalia
  :ensure t
  :bind (:map minibuffer-local-map
              ("M-A" . marginalia-cycle))
  :init
  ;; marginalia must be activated in the :init section of use-package
  ;; such that the mode gets enabled right away. Note that this
  ;; forces loading the package.
  (marginalia-mode))

;;; Emacs completion style that matches multiple regexps in any order (orderless).
;;; https://github.com/oantolin/orderless
(use-package orderless
  :ensure t
  :custom
  (orderless-matching-styles '(orderless-prefixes orderless-regexp))
  (completion-styles '(basic substring initials partial-completion orderless))
  (completion-category-defaults nil)
  (completion-category-overrides '((file (styles partial-completion)))))

;;; Vertical interactive completion (vertico).
;;; https://github.com/minad/vertico
;;; Vertico enhances the completion experience in Emacs by providing a
;;; vertical selection interface for both buffer and minibuffers completions.
(use-package vertico
  :ensure t
  :custom
  ;; (vertico-scroll-margin 0) ;; Different scroll margin.
  ;; (vertico-count 20) ;; Show more candidates.
  (vertico-resize t) ;; Grow and shrink minibuffer size.
  (vertico-cycle t) ;; Enable cycling for `vertico-next/previous'.
  :init
  (vertico-mode))

(use-package rainbow-delimiters
  :ensure t
  :hook ((prog-mode . rainbow-delimiters-mode)))

;;; Perpectives for Emacs (perspective.el)
;;; https://github.com/nex3/perspective-el
;; (use-package perspective ... )
;; TBD to review before integrate in my workflow:
;; https://www.youtube.com/watch?v=OvyP3eQyRFo

;;; ULTRA SCROLL
;; https://github.com/jdtsmith/ultra-scroll
;; Scroll Emacs like lightning (macOS).
;; Based on https://maximzuriel.nl/physics-and-code/emacs-mac-smooth-scroll/article

;;; --- MELPA / LSP, Tree-Sitter configuration.

;; Emacs has 'mhtml-mode' available since Emacs 26 which is specifically
;; designed to support HTML syntax structure within embedded sub-languages,
;; embedding CSS and JS syntax highlighting without needing 'web-mode'.
(add-to-list 'auto-mode-alist '("\\.html\\'" . mhtml-mode))

;; a client for Language Server Protocol servers.
;; https://github.com/joaotavora/eglot
(use-package eglot
  :ensure t
  :bind
  (:map eglot-mode-map
	    ("C-." . 'xref-find-definitions)
	    ("C-," . 'xref-go-back)
	    ("C-c ?" . 'eglot-help-at-point)
	    ("C-c C-c" . 'eglot-code-actions)
	    ("C-c C-r" . 'eglot-rename))

  :hook ((python-mode . eglot-ensure)
         (typescript-mode . eglot-ensure)
         (js2-mode . eglot-ensure)
         (swift-mode . eglot-ensure)
         (web-mode . eglot-ensure)
         (mhtml-mode . eglot-ensure))
  
  :config
  ;; (fset #'jsonrpc--log-event #'ignore)

  ;; configure Eglot to link w/ sourcekit-lsp binary for both macOS/Linux
  (add-to-list 'eglot-server-programs
               '(swift-mode . dotfiles/sourcekit-lsp-command))

  ;; install to execute with Eglot
  ;; npm install -g typescript-language-server typescript
  ;; Optional: ESLint integration
  ;; npm install -g eslint
  (add-to-list 'eglot-server-programs
               '(web-mode . ("typescript-language-server" "--stdio")))

  ;; install to execute with Eglot
  ;; npm install -g vscode-langservers-extracted
  (add-to-list 'eglot-server-programs
               '(mhtml-mode . ("vscode-html-language-server" "--stdio")))
  
  ;; install to execute with Eglot
  ;; npm install -g vscode-langservers-extracted
  ;; Optional: Tailwind CSS intellisense
  ;; npm install -g @tailwindcss/language-server
  (add-to-list 'eglot-server-programs
               '(css-mode . ("vscode-css-language-server" "--stdio")))
  
  (define-key eglot-mode-map [M-mouse-1] #'xref-find-definitions)
  (define-key eglot-mode-map [M-mouse-3] #'xref-go-back))

;; TREE-SITTER (ts)
;;; GitHub: https://github.com/tree-sitter/tree-sitter

;;; TBD to read about how to get started w/ Tree-Sitter
;;; URL: https://www.masteringemacs.org/article/how-to-get-started-tree-sitter

;; FIXME: Too complicated installation and deployment process in WSL within Emacs. Use LSP with Eglot package instead.
(when (treesit-available-p)
  (use-package treesit
    :config
    (setq treesit-language-source-alist
          '((typescript "https://github.com/tree-sitter/tree-sitter-typescript" "master" "typescript/src")
            (tsx "https://github.com/tree-sitter/tree-sitter-typescript" "master" "tsx/src")
            (swift "https://github.com/alex-pinkus/tree-sitter-swift")))))



;;; --- MELPA / Language Mode Packages.

;;; CMAKE MODE
(use-package cmake-mode
  :ensure t
  :mode ("CMakeLists\\.txt\\'" "\\.cmake\\'"))

;; JS2 MODE
;; Improved JavaScript editing mode for GNU Emacs.
;; https://github.com/mooz/js2-mode
(use-package js2-mode
  :ensure t
  :mode "\\.js\\'"
  :custom
  (js2-basic-offset 4))

;;; JSON MODE
;; https://elpa.gnu.org/packages/json-mode.html
(use-package json-mode
  :ensure t)

;;; MARKDOWN
;; https://github.com/jrblevin/markdown-mode
;; TBD to verify whether `aspell` is installed
;; macOS: brew install aspell
;; Win/WSL: sudo apt install aspell aspell-en
(use-package markdown-mode
  :ensure t
  ;;  :defer t
  :mode
  ("README\\.md\\'" . gfm-mode)
  ;;  :hook
  ;; (markdown-mode . auto-fill-mode)
  ;; (markdown-mode . visual-line-mode) ;; soft wrap at word boundaries instead.
  :hook
  (markdown-mode . (lambda ()
                     (auto-fill-mode -1)
                     (setq-local truncate-lines nil)))
  (markdown-mode . display-line-numbers-mode)
  :config
  (when (executable-find "aspell")
    (add-hook 'markdown-mode-hook #'flyspell-mode))
  (when (executable-find "multimarkdown")
    (setq markdown-command "multimarkdown")))

;;; KOTLIN MODE
;; https://github.com/Emacs-Kotlin-Mode-Maintainers/kotlin-mode
(use-package kotlin-mode
  :ensure t)


;;; PRISM
;; https://github.com/alphapapa/prism.el
(use-package prism
  :ensure t
  :defer t
  :hook
  ;; activate prism for C-based major modes
  ((json-mode) . prism-mode)
  ((python-mode python-ts-mode haskell-mode) . prism-whitespace-mode))


;;; SWIFT MODE
;; https://github.com/swift-emacs/swift-mode
(use-package swift-mode
  :ensure t
  :mode "\\.swift\\'"
  :interpreter "swift")

;; sourcekit-lsp works /only/ with SPM defining the project having Package.swift manifest.
;; more described in the comment, https://github.com/joaotavora/eglot/issues/825#issuecomment-1086708510
;; btw it's fine the function returns e.g. "/usr/bin/sourcekit-lsp" in macOS. As Emacs evaluates clauses left to right,
;; the first found sourcekit-lsp by Emacs's exec-path located in /usr/bin/... which is a /shim/. It delegates
;; to the active Xcode toolchain's sourcekit-lsp. So it would work correctly.
;;
;; TODO to configure sourcekit-lsp within Xcode-based projects check out Josh Caswell's config:
;; https://codeberg.org/woolsweater/.emacs.d/src/branch/main/modules/my-swift-mode.el
(defun dotfiles/find-sourcekit-lsp ()
  (or (executable-find "sourcekit-lsp")
      (and (eq system-type 'darwin)
           (string-trim (shell-command-to-string "xcrun --find sourcekit-lsp")))
      "usr/local/swift/usr/bin/sourcekit-lsp"))

;; as dotfiles/find-sourcekit-lsp func /is the finder/ (locates the binary),
;; it still needs a command builder that wraps it in `(list ...)`.
(defun dotfiles/sourcekit-lsp-command (&rest _)
  (list (dotfiles/find-sourcekit-lsp)))


;; Web templates editing mode for emacs.
;; https://github.com/fxbois/web-mode
(use-package web-mode
  :ensure t
  :mode (("\\.html?\\'" . web-mode)
         ("\\.css?\\'" . web-mode)
         ("\\.jsx\\'" . web-mode)
         ("\\.tsx\\'" . web-mode)
         ("\\.astro\\'" . web-mode))
  :custom
  (web-mode-markup-indent-offset 4)
  (web-mode-css-indent-offset 4)
  (web-mode-code-indent-offset 4)
  (web-mode-enable-auto-pairing t)
  (web-mode-enable-css-colorization t))


;;; TEX and LATEX
;; !NOTE: to automatically compile and update PDF preview use:
;; https://www.reddit.com/r/emacs/comments/k7sx2n/latexpreviewpane_and_latexmk/
(use-package tex
  :ensure auctex
  :custom
  (font-latex-script-display nil)
  (font-latex-fontify-script nil)
  (font-latex-fontify-sectioning 'color)
  (TeX-auto-save t)
  (Tex-parse-self t)
  (TeX-PDF-mode t) ; PDF mode by default
  :hook
  ;;  (LaTeX-mode . auto-fill-mode)
  (LaTeX-mode . flyspell-mode)
  (LaTeX-mode . LaTeX-math-mode)  ; easy math input
  (LaTeX-mode . turn-on-reftex)  ; RefTeX integration
  (LaTeX-mode . (lambda () (setq show-trailing-whitespace t))))

;; TypeScript-support for Emacs.
;; https://github.com/emacs-typescript/typescript.el
;; [!WARNING]: the repo is on development HALT. Use Emacs 29+ with
;; built-in tree-sitter to use provided typescript-ts-mode instead.
(use-package typescript-mode
  :ensure t
  :mode "\\.ts\\'"
  :custom
  (typescript-indent-level 4))

(provide 'init)
;;; init.el ends here
