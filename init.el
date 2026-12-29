;;; init.el --- tonyfettes' Emacs configuration -*- lexical-binding: t; -*-

;;; Commentary:

;; This is tonyfettes' Emacs configuration

;;; Code:

(require 'package)
(package-initialize)
(add-to-list 'package-archives
             '("melpa" . "https://melpa.org/packages/") t)

;; Use dedicate file for custom.
(setq custom-file (locate-user-emacs-file "custom.el"))
(load custom-file)

;; macOS specific settings
(when (eq system-type 'darwin)
  ;; Make the titlebar transparent, i.e. has the same color has the background.
  (add-to-list 'default-frame-alist '(ns-transparent-titlebar . t))
  (add-to-list 'default-frame-alist '(ns-appearance . light))
  (set-fontset-font t 'han (font-spec :family "Sarasa Mono SC"))
  (set-fontset-font t 'cjk-misc (font-spec :family "Sarasa Mono SC"))
  (set-face-attribute 'default nil :family "Sarasa Mono SC"))

;; GNU/Linux specific settings
(when (eq system-type 'gnu/linux)
  (menu-bar-mode -1))

;; Disable beep
(setq visible-bell t)
(setq ring-bell-function 'ignore)

;; Set window divider
(setq-default window-divider-default-places t)
(setq-default window-divider-default-right-width 1)
(setq-default window-divider-default-bottom-width 1)
(window-divider-mode 1)
(setq switch-to-buffer-in-dedicated-window 'pop)

;; Stop showing splash screen and messages on start up
(setq inhibit-startup-screen t)

;; Don't put ~ file near the source.
(setq backup-directory-alist
      `(("." . ,(locate-user-emacs-file "backup/"))))

(setq backup-by-copying t)

;; Don't put #.# auto save files near the sources.
;; Alternatively, no-littering can manage Emacs' runtime files.
(let ((auto-save-dir
       (file-name-as-directory
        (locate-user-emacs-file "auto-saves"))))
  (make-directory auto-save-dir t)
  (setq auto-save-file-name-transforms
        `((".*" ,auto-save-dir t))))

;; Add "lisp" to load-path
(add-to-list 'load-path (locate-user-emacs-file "lisp"))

;; Set authenticaion source
(setq auth-sources `(,(locate-user-emacs-file "auth-info")))

;; Don't show scroll bar
(scroll-bar-mode 0)

;; Don't show tool bar
(tool-bar-mode -1)

;; Don't "jump" when move to edges of the screen. See also:
;; https://stackoverflow.com/questions/3631220/fix-to-get-smooth-scrolling-in-emacs
(setq scroll-margin 1
      scroll-conservatively 101
      scroll-preserve-screen-position 'always)

;; Remove the fringe indicator for line truncation.
(setq-default fringe-indicator-alist '())

;; Disable cursor blinking
(blink-cursor-mode 0)

;; Don't wrap line
(set-default 'truncate-lines t)

;; Highlight current cursorline
(global-hl-line-mode)

;; Hide mode line
(setq-default mode-line-format nil)

;; Use space for all indentation
(setq-default indent-tabs-mode nil)

;; Set default tab width to be 2.
(setq-default tab-width 2)

;; Allow repetition of some keystroks. For example `C-x o o o` stands
;; for 3 `C-x o`.
(repeat-mode 1)

;; Replace selected region when pasting
(delete-selection-mode 1)

(require 'use-package-ensure)
(setq use-package-always-ensure t)

;; Automatically load environment variables from shell when in daemon mode.
(use-package exec-path-from-shell
  :init
  (when (daemonp)
    (exec-path-from-shell-initialize)))

;; Quick commands to restart Emacs.
(use-package restart-emacs)

;; Hide minor mode in mode line.
(use-package delight)

(use-package autorevert :delight auto-revert-mode)

(use-package eldoc :delight)

(use-package project)

;; Personal data directories
(defvar my/data-directory
  (file-name-as-directory
   (expand-file-name
    "emacs"
    (if (eq system-type 'windows-nt)
        (expand-file-name "Documents" (getenv "USERPROFILE"))
      "~/Documents")))
  "Root directory for personal data.")

(defvar my/org-directory
  (expand-file-name "org" my/data-directory)
  "Directory for Org files and agenda.")

(defvar my/org-roam-directory
  (expand-file-name "org-roam" my/data-directory)
  "Directory for Org-roam notes.")

(defvar my/bibliography-file
  (expand-file-name "references.bib" my/data-directory)
  "Bibliography database for Citar.")

(defvar my/calendar-file
  (expand-file-name "org.ics" my/data-directory)
  "Combined iCalendar export file.")

;; Ensure the directories exist before Org, Org-roam, or Citar use them.
(dolist (dir (list my/data-directory
                   my/org-directory
                   my/org-roam-directory))
  (make-directory dir t))

;; Org mode
(use-package org
  :config
  ;; Startup with indentation
  (setq org-startup-indented t)
  ;; Startup with inline images
  (setq org-startup-with-inline-images t)
  ;; Set default width of image to be 400
  (setq org-image-actual-width 400)
  (setq org-directory my/org-directory)

  ;; Org-agenda settings
  (setq org-agenda-files (list my/org-directory))
  ;; Don't show overdue items
  (setq org-scheduled-past-days 0)
  (setq org-agenda-skip-scheduled-if-deadline-is-shown 'repeated-after-deadline)
  ;; Persistent clocking statistics across Emacs sessions
  (setq org-clock-persist 'history)
  (org-clock-persistence-insinuate)
  ;; Export VTODO items from TODO entries
  (setq org-icalendar-include-todo 'all)
  ;; Start the agenda views from today
  (setq org-agenda-start-on-weekday nil)
  ;; Set path for exported combined iCalendar file
  (setq org-icalendar-combined-agenda-file my/calendar-file)
  ;; Include breadcrumbs in the org-agenda view
  (setq org-agenda-prefix-format
        '((agenda . " %i %-12:c%?-12t% s %b")
          (todo . " %i %-12:c")
          (tags . " %i %-12:c")
          (search . " %i %-12:c")))

  ;; Org-babel Settings
  (org-babel-do-load-languages
   'org-babel-load-languages
   '((gnuplot . t)))
  ;; Do not confirm before evaluation
  (setq org-confirm-babel-evaluate nil)
  ;; Do not evaluate code blocks when exporting.
  (setq org-export-use-babel nil)
  ;; Display images after evaluating code blocks
  (add-hook 'org-babel-after-execute-hook 'org-display-inline-images)

  ;; Render checkbox when export to HTML
  (setq org-html-checkbox-type 'html)
  ;; Do not export postamble
  (setq org-html-postamble nil)

  (define-advice org-html-paragraph
      (:around (f paragraph contents info) org-html-paragraph-advice)
    "Join consecutive Chinese lines into a single long line without
unwanted space when exporting org-mode to html."
    (let* ((origin-contents contents)
           (fix-regexp "[[:multibyte:]]")
           (fixed-contents
            (replace-regexp-in-string
             (concat
              "\\(" fix-regexp "\\) *\n *\\(" fix-regexp "\\)") "\\1\\2" origin-contents)))
      (funcall f paragraph fixed-contents info))))

;; Org-roam
(use-package org-roam
  :custom
  (org-roam-directory (file-truename my/org-roam-directory))
  :bind (("C-c n l" . org-roam-buffer-toggle)
         ("C-c n f" . org-roam-node-find)
         ("C-c n g" . org-roam-graph)
         ("C-c n i" . org-roam-node-insert)
         ("C-c n c" . org-roam-capture)
         ;; Dailies
         ("C-c n j" . org-roam-dailies-capture-today))
  :config
  (setq org-roam-node-display-template (concat "${title:*} " (propertize "${tags:10}" 'face 'org-tag)))
  (org-roam-db-autosync-mode)
  (require 'org-roam-protocol))

;; Bibliographyic references
(use-package citar
  :custom
  (citar-bibliography (list my/bibliography-file))
  :hook
  (LaTeX-mode . citar-capf-setup)
  (org-mode . citar-capf-setup))

(use-package citar-embark
  :after citar embark
  :no-require
  :config (citar-embark-mode))

(use-package org-contrib)

(use-package ox-s5
  :ensure nil
  :after org-contrib)

(use-package ox-latex
  :ensure nil
  :config
  (add-to-list 'org-latex-classes
               '("ctexart"
                 "\\documentclass{ctexart}
                 [PACKAGES]
                 [EXTRA]"
                 ("\\section{%s}" . "\\section*{%s}")
                 ("\\subsection{%s}" . "\\subsection*{%s}")
                 ("\\subsubsection{%s}" . "\\subsubsection*{%s}")
                 ("\\paragraph{%s}" . "\\paragraph*{%s}")
                 ("\\subparagraph{%s}" . "\\subparagraph*{%s}")))
  (add-to-list 'org-latex-classes
               '("ctexbeamer"
                 "\\documentclass[presentation]{ctexbeamer}"
                 ("\\section{%s}" . "\\section*{%s}")
                 ("\\subsection{%s}" . "\\subsection*{%s}")
                 ("\\subsubsection{%s}" . "\\subsubsection*{%s}"))))

(use-package org-protocol :ensure nil)

(use-package org-present)

(use-package cdlatex)

;; Indent guide
(use-package indent-guide
  :init
  (indent-guide-global-mode))

;; Electric Indentation
(use-package electric
  :config
  (setq-default electric-indent-inhibit t))

(use-package multiple-cursors
  :bind
  (("C->" . mc/mark-next-like-this)
   ("C-<" . mc/mark-previous-like-this)))

;; Filter ANSI color in compilation buffer
(use-package ansi-color
  :hook (compilation-filter . ansi-color-compilation-filter))

(use-package tramp
  :custom
  (tramp-ssh-controlmaster-options
   (concat
    "-o ControlPath=/tmp/ssh-ControlPath-%%r@%%h:%%p "
    "-o ControlMaster=auto -o ControlPersist=yes")))

;; Git intergration
(use-package magit
  :config
  (setq magit-section-visibility-indicator '("…" . t)))

;; GitHub/GitLab intergration
(use-package forge
  :after magit
  :config
  ;; Define class for HTTP gitlab repository.
  (defclass forge-gitlab-http-repository (forge-gitlab-repository)
    ((issues-url-format         :initform "http://%h/%o/%n/issues")
     (issue-url-format          :initform "http://%h/%o/%n/issues/%i")
     (issue-post-url-format     :initform "http://%h/%o/%n/issues/%i#note_%I")
     (pullreqs-url-format       :initform "http://%h/%o/%n/merge_requests")
     (pullreq-url-format        :initform "http://%h/%o/%n/merge_requests/%i")
     (pullreq-post-url-format   :initform "http://%h/%o/%n/merge_requests/%i#note_%I")
     (commit-url-format         :initform "http://%h/%o/%n/commit/%r")
     (branch-url-format         :initform "http://%h/%o/%n/commits/%r")
     (remote-url-format         :initform "http://%h/%o/%n")
     (create-issue-url-format   :initform "http://%h/%o/%n/issues/new")
     (create-pullreq-url-format :initform "http://%h/%o/%n/merge_requests/new")
     (pullreq-refspec :initform "+refs/merge-requests/*/head:refs/pullreqs/*")))

  (add-to-list 'ghub-insecure-hosts "192.168.86.1/api/v4"))

;; Diff highlight
(use-package diff-hl
  :init
  (global-diff-hl-mode)
  (add-hook 'magit-pre-refresh-hook 'diff-hl-magit-pre-refresh)
  (add-hook 'magit-post-refresh-hook 'diff-hl-magit-post-refresh)
  :config
  (diff-hl-flydiff-mode))

(use-package dirvish
  :init
  (dirvish-override-dired-mode)
  :config
  (dirvish-side-follow-mode)
  (setq dirvish-use-mode-line nil)
  (setq dirvish-use-header-line nil)
  :bind
  (("C-c d" . dirvish-side)
   :map dirvish-mode-map
   ("TAB" . dirvish-subtree-toggle)))

;; Which-keys
(use-package which-key
  :delight
  :config (which-key-mode))

;; Vertical completion in minibuffer
(use-package vertico
  :init (vertico-mode))

;; Save history of completions (vertico)
(use-package savehist :init (savehist-mode))

(use-package emacs
  :init
  (defun crm-indicator (args)
    (cons (format "[CRM%s] %s"
                  (replace-regexp-in-string
                   "\\`\\[.*?]\\*\\|\\[.*?]\\*\\'" ""
                   crm-separator)
                  (car args))
          (cdr args)))
  (advice-add #'completing-read-multiple :filter-args #'crm-indicator)

  ;; Do not allow the cursor in the minibuffer prompt
  (setq minibuffer-prompt-properties
        '(read-only t cursor-intangible t face minibuffer-prompt))
  (add-hook 'minibuffer-setup-hook #'cursor-intangible-mode)

  ;; Enable recursive minibuffers
  (setq enable-recursive-minibuffers t)
  
  ;; Corfu
  (setq tab-always-indent 'complete))

(use-package orderless
  :init
  ;; Configure a custom style dispatcher (see the Consult wiki)
  ;; (setq orderless-style-dispatchers '(+orderless-consult-dispatch orderless-affix-dispatch)
  ;;       orderless-component-separator #'orderless-escapable-split-on-space)
  (setq completion-styles '(orderless basic)
        completion-category-defaults nil
        completion-category-overrides '((file (styles partial-completion)))))

;; Commend-line completion
(use-package consult
  :hook (completion-list-mode . consult-preview-at-point-mode)
  :bind (("C-x /" . consult-ripgrep)))

;; LSP-integration
(use-package eglot
  :config
  (add-to-list 'eglot-server-programs
               '(dune-mode . ("ocamllsp")))
  :hook ((rust-mode
          c++-mode
          LaTeX-mode
          python-mode
          reason-mode
          tuareg-mode
          dune-mode) . eglot-ensure))

;; Tree-sitter
(use-package treesit
  :ensure nil
  :config
  (setq treesit-language-source-alist
        '((tsx "https://github.com/tree-sitter/tree-sitter-typescript" "master" "tsx/src")
          (typescript "https://github.com/tree-sitter/tree-sitter-typescript" "master" "typescript/src")
          (ocaml "https://github.com/tree-sitter/tree-sitter-ocaml")
          (moonbit "https://github.com/moonbitlang/tree-sitter-moonbit.git" "main" "src")
          (moonbit_mbtp "https://github.com/moonbitlang/tree-sitter-moonbit.git" "main" "grammars/mbtp/src"))))

;; Flymake
(use-package flymake
  :config
  (setq flymake-fringe-indicator-position nil))

;; Flycheck
(use-package flycheck
  :after eglot
  :init (global-flycheck-mode)
  :config
  (setq flycheck-indication-mode 'nil)
  (global-flycheck-eglot-mode 1))

;; Hook to enable Corfu in minibuffer.
(defun corfu-enable-in-minibuffer ()
  "Enable Corfu in the minibuffer if `completion-at-point` is bound."
  (when (where-is-internal #'completion-at-point (list (current-local-map)))
    (setq-local corfu-echo-delay nil
                corfu-popupinfo-mode nil)
    (corfu-mode 1)))

;; At point completion framework
(use-package corfu
  ;; Enable auto completion
  :custom
  (corfu-cycle t)
  (corfu-auto t)

  :bind
  (:map corfu-map
	      ("RET" . nil)
	      ([move-beginning-of-line] . nil)
	      ([move-end-of-line] . nil)
        ("M-SPC" . corfu-insert-separator))

  :init
  (global-corfu-mode)
  (add-hook 'minibuffer-setup-hook #'corfu-enable-in-minibuffer))

;; Add documentation to minibuffer item.
(use-package marginalia
  :bind (:map minibuffer-local-map ("M-A" . marginalia-cycle))
  :init (marginalia-mode))

;; Code actions, but not restricted to language servers.
(use-package embark
  :init
  (setq prefix-help-command #'embark-prefix-help-command)
  :config
  (add-to-list 'display-buffer-alist
               '("\\`\\*Embark Collect \\(Live\\|Completions\\)\\*"
                 nil
                 (window-parameters (mode-line-format . none)))))

(use-package embark-consult
  :after (embark consult)
  :hook
  (embark-collect-mode . consult-preview-at-point-mode))

;; Completion sources
(use-package cape
  :init
  (add-to-list 'completion-at-point-functions #'cape-dabbrev)
  (add-to-list 'completion-at-point-functions #'cape-file)
  (add-to-list 'completion-at-point-functions #'cape-elisp-block)
  (add-to-list 'completion-at-point-functions #'cape-history)
  (add-to-list 'completion-at-point-functions #'cape-keyword)
  (add-to-list 'completion-at-point-functions #'cape-dict)
  (add-to-list 'completion-at-point-functions #'cape-elisp-symbol))

;; Show ElDoc in childframe
(use-package eldoc-box
  :hook (eldoc-mode . eldoc-box-hover-at-point-mode))

;; Hexical mode
(use-package nhexl-mode)

;; Rust
(use-package rust-mode)

;; Zig
(use-package zig-mode)

;; MoonBit
(use-package moonbit-ts-mode)

;; OCaml
(use-package tuareg)
(use-package opam-switch-mode)
(use-package dune)

;; Reason
(use-package reason-mode)

;; LaTeX
(use-package tex
  :ensure auctex
  :config
  ;; Don't create `auto/' subdirectory.
  (setq TeX-auto-save t)
  ;; Automatic parse the TeX file on loading.
  (setq TeX-parse-self t)
  ;; Always ask for master TeX file.
  (setq-default TeX-master nil)
  ;; Use pdf-tools to open PDF files
  (setq TeX-view-program-selection '((output-pdf "PDF Tools")))
  ;; Update PDF buffers after successful LaTeX runs
  (add-hook 'TeX-after-compilation-finished-functions
            #'TeX-revert-document-buffer))

;; PDF
(use-package tablist)

(use-package pdf-tools
  :init (pdf-tools-install))

;; Smoother PDF/image scroll
(use-package image-roll
  :vc (image-roll
       :url "https://github.com/dalanicolai/image-roll.el"
       :rev :newest))

;; Markdown
(use-package markdown-mode)

;; Sage
(use-package sage-shell-mode)
;; Sage support or Org-babel
(use-package ob-sagemath
  :config
  (setq org-babel-default-header-args:sage
        '((:session . t)
          (:results . "output")))
  ;; Asynchronous evaluation
  (with-eval-after-load "org"
    (define-key org-mode-map (kbd "C-c c") 'ob-sagemath-execute-async)))

;; gnuplot
(use-package gnuplot)

;; Proof General, for Coq
;; Let Proof General detect rocq or coqtop from `exec-path'.
(use-package proof-general)

;; company-coq
(use-package company-coq
  :delight company-coq-mode
  :config
  (setq company-coq-disabled-features '(spinner company company-defaults))
  ;; Only replace the completion sources in Coq buffers.
  (let ((capfs (mapcar #'cape-company-to-capf
                       (list #'company-coq-master-backend
                             #'company-coq-choices-backend
                             #'company-math-symbols-latex
                             #'company-math-symbols-unicode))))
    (add-hook 'company-coq-mode-hook
              (lambda () (setq-local completion-at-point-functions capfs))))
  :hook (coq-mode . company-coq-mode))

(use-package js
  :config
  (setq js-indent-level 2))

(use-package css-mode
  :config
  (setq css-indent-offset 2))

;; Open PDF files with pdf-view-mode
(setq auto-mode-alist
      (append
       '(("\\.pdf\\'" . pdf-view-mode))
       auto-mode-alist))

;; Agda is optional; load its mode only when the executable is available.
(when (executable-find "agda")
  (let* ((coding-system-for-read 'utf-8)
         (file (string-trim
                (shell-command-to-string "agda --emacs-mode locate"))))
    (when (file-readable-p file)
      (load-file file)
      ;; Auto-load agda-mode for .agda and .lagda.md
      (setq auto-mode-alist
            (append
             '(("\\.agda\\'" . agda2-mode)
               ("\\.lagda.md\\'" . agda2-mode))
             auto-mode-alist)))))

(use-package direnv
  :config
  (direnv-mode))

(use-package vterm)

(use-package multi-vterm)

(use-package copilot
  :vc (:url "https://github.com/copilot-emacs/copilot.el"
            :rev :newest
            :branch "main")
  :hook (LaTeX-mode . copilot-mode)
  :bind (:map copilot-completion-map
              ("C-c e" . copilot-accept-completion)))

(server-start)

(provide 'init)

;;; init.el ends here
