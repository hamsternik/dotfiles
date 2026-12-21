;;; custom.init.el --- Custom-managed settings -*- lexical-binding: t -*-
(custom-set-variables
 ;; custom-set-variables was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(custom-enabled-themes '(gruber-darker))
 '(custom-safe-themes
   '("01a9797244146bbae39b18ef37e6f2ca5bebded90d9fe3a2f342a9e863aaa4fd"
     "e13beeb34b932f309fb2c360a04a460821ca99fe58f69e65557d6c1b10ba18c7"
     default))
 '(inhibit-startup-screen t)
 '(package-selected-packages
   '(agent-shell auctex cape cmake-mode consult corfu denote diff-hl
                 editorconfig eglot eglot-inactive-regions
                 exec-path-from-shell expand-region faceup flycheck
                 git-auto-commit-mode gruber-darker-theme js2-mode
                 json-mode kotlin-mode latex-mode
                 latex-unicode-math-mode lua-mode magit marginalia
                 markdown-mode markdown-ts-mode modus-themes orderless
                 org-transclusion pdf-tools prism rainbow-delimiters
                 swift-mode telephone-line timeout transient
                 typescript-mode use-package vertico web-mode
                 xterm-color))
 '(package-vc-selected-packages
   '((ghostel :url "https://github.com/dakra/ghostel" :lisp-dir "lisp")))
 '(safe-local-variable-directories '("/Users/hamsternik/Developer/@hamsternik/nnotes/"))
 '(safe-local-variable-values
   '((eval let*
           ((x (dir-locals-find-file default-directory))
            (this-directory
             (if (listp x) (car x) (file-name-directory x))))
           (unless
               (or (featurep 'swift-project-settings)
                   (and (fboundp 'tramp-tramp-file-p)
                        (tramp-tramp-file-p this-directory)))
             (add-to-list 'load-path (concat this-directory "utils")
                          :append)
             (defvar swift-project-directory)
             (let ((swift-project-directory this-directory))
               (require 'swift-project-settings)))
           (set (make-local-variable 'swift-project-directory)
                this-directory))
     (eval progn
           (defun nnotes/gac-add-readme nil
             (when (and git-auto-commit-mode)
               (string-match-p "jjournal\\.org$" (buffer-file-name)))
             (let
                 ((result (call-process-shell-command "make j-commit")))
               (when (= result 0)
                 (start-process-shell-command "nnotes-gac-push" nil
                                              "make j-push"))))
           (add-hook 'after-save-hook #'nnotes/gac-add-readme nil t)
           (git-auto-commit-mode 1))))
 '(whitespace-style
   '(face tabs spaces trailing space-before-tab newline indentation empty
          space-after-tab space-mark tab-mark)))
(custom-set-faces
 ;; custom-set-faces was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 )
