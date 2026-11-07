;;; init.el --- Emacs configuration -*- lexical-binding:t -*-

;;; Copyright: Leandro Cardoso <leandrocardoso@gmail.com>

;;; Commentary:

;;; Code:

;;;;;;;;;;;;;;;;;;;;
;; Initialization ;;
;;;;;;;;;;;;;;;;;;;;

(setopt custom-file (expand-file-name "custom-variables.el" user-emacs-directory))
(setopt gc-cons-threshold (* 32 1024 1024)) ; Increase GC threshold for performance
(setopt load-prefer-newer t)

(defconst rdi-p (string-match-p "^LBR-[A-Z0-9]\\{7\\}$" (system-name))
  "Non-nil if the RDI setup should be loaded.")
(defconst system-windows-p (eq system-type 'windows-nt)
  "Non-nil if `system-type' is windows-nt.")

;; We must config use-package at the beginning, so the `use-package-compute-statistics' and
;; `use-package-verbose' works properly
(use-package use-package
  :config
  (setopt use-package-compute-statistics t) ; view the statistical report using `use-package-report'
  (setopt use-package-enable-imenu-support t)
  (setopt use-package-vc-prefer-newest t)

  ;; DEBUG
  ;; (setopt use-package-verbose t)
  )

(use-package solarized
  :ensure solarized-theme
  :demand t
  :config
  (setopt solarized-distinct-doc-face t)
  (setopt solarized-scale-org-headlines nil)
  (setopt solarized-scale-outline-headlines nil)
  (setopt solarized-use-more-italic t)
  (setopt solarized-use-variable-pitch nil)

  (require 'solarized-palettes) ; must be before `solarized-dark-color-palette-alist' reference
  (defun set-custom-faces-solarized-dark-theme ()
    "Set custom faces in solarized dark theme"
    (solarized-with-color-variables
      'dark 'solarized-dark solarized-dark-color-palette-alist
      '((custom-theme-set-faces
         theme-name
         `(Info-quoted ((t :foreground ,orange :inherit font-lock-string-face)))
         `(bookmark-face ((t :inherit fringe)))
         `(button ((t :inherit link)))
         `(completion-preview-exact ((t :underline ,green)))
         `(cursor ((t :background ,yellow)))
         `(custom-button ((t :inherit button)))
         `(diff-error ((t :inherit error)))
         `(dired-header ((t :inherit dired-directory :weight bold)))
         `(fringe ((t :foreground ,s-line)))
         `(header-line ((t :foreground ,yellow :underline ,yellow :weight bold :extend t)))
         `(help-key-binding ((t :box (:line-width -1 :color ,s-line) :weight bold)))
         `(isearch-group-1 ((t :foreground ,base03 :background ,magenta-1fg :weight bold)))
         `(isearch-group-2 ((t :foreground ,base03 :background ,magenta-2fg :weight bold)))
         `(minibuffer-prompt ((t :foreground ,yellow)))
         `(mode-line ((t :background ,blue-2bg)))
         `(mode-line-buffer-id ((t :foreground ,yellow :weight bold)))
         `(mode-line-inactive ((t :background ,base02)))
         `(region ((t :foreground unspecified :background ,blue-2bg :extend t)))
         `(separator-line ((t :height 0.1 :inherit transient-separator)))
         `(shortdoc-heading ((t :inherit info-title-1)))
         `(shortdoc-section ((t :inherit info-title-1 :weight normal)))
         `(symbol-overlay-default-face ((t :inherit unspecified :foreground ,magenta)))
         `(doom-modeline-bar ((t (:background ,yellow))))
         `(tldr-title ((t :inherit info-title-1)))
         `(tldr-introduction ((t :inherit default)))
         `(tldr-description ((t :inherit info-title-2)))
         `(tldr-command-itself ((t :foreground ,blue :slant italic :weight bold)))
         `(tldr-command-argument ((t :foreground ,blue)))
         `(tldr-code-block ((t :foreground ,blue :weight bold)))
         `(whitespace-page-delimiter ((t :height 0.5 :underline (:color ,base01 :style wave)))))
        (custom-theme-set-variables
         theme-name
         `(ibuffer-filter-group-name-face 'link)
         `(ibuffer-title-face 'header-line)))))

  (load-theme 'solarized-dark t)
  (set-custom-faces-solarized-dark-theme))

(make-frame-visible)


;;;;;;;;;;;;;;;;;;;;
;; Emacs packages ;;
;;;;;;;;;;;;;;;;;;;;

(use-package emacs
  :config
  (setq inhibit-compacting-font-caches t)

  (setopt confirm-kill-emacs 'y-or-n-p)
  (setopt confirm-kill-processes nil)
  (setopt enable-local-variables :all)
  (setopt save-some-buffers-default-predicate 'save-some-buffers-root)
  (setopt use-short-answers t)

  (plist-put minibuffer-prompt-properties 'cursor-intangible t)

  ;; auto-save
  (defconst auto-save-dir (expand-file-name "auto-save" user-emacs-directory)
    "Directory to save auto-save files.")
  (setopt auto-save-file-name-transforms `((".*" ,(concat auto-save-dir "/\\1") t)))
  (unless (file-directory-p auto-save-dir)
    (make-directory auto-save-dir))

  ;; backup
  (setopt backup-by-copying t)
  (setopt delete-old-versions t)
  (setopt make-backup-files nil)
  (setopt version-control t)

  ;; edit
  (setq-default fill-column 100)
  (setq-default tab-width 4)

  (setopt abbrev-mode t)
  (setopt delete-pair-blink-delay 0.25)
  (setopt delete-pair-push-mark t)
  (setopt sentence-end-double-space nil)
  (setopt tab-always-indent 'complete)
  (setopt view-read-only t)

  ;; fringe
  (setq-default indicate-empty-lines t)
  (setopt next-error-highlight 'fringe-arrow)

  ;; mode-line
  (setopt column-number-mode t)
  (setopt mode-line-default-help-echo nil)
  (setopt mode-line-position-column-line-format '(" %l:%c"))

  ;; scroll
  (setopt scroll-conservatively 10) ; scroll up to this many lines without re-centering
  (setopt scroll-preserve-screen-position t)

  ;; start-up
  (setopt inhibit-startup-screen t)
  (setopt initial-scratch-message nil)

  ;; trusted lisp files
  (setopt trusted-content :all)

  ;; undo
  (setopt undo-limit (* 1 1024 1024))
  (setopt undo-strong-limit (truncate (* undo-limit 1.5)))

  ;; UI
  (setq-default cursor-type 'bar)
  (setq-default truncate-lines nil)

  (setopt frame-inhibit-implied-resize t) ; never resize the frame
  (setopt frame-resize-pixelwise t)
  (setopt highlight-nonselected-windows t)
  (setopt ring-bell-function 'ignore)
  (setopt truncate-partial-width-windows nil)
  (setopt window-combination-limit nil)
  (setopt window-combination-resize t)
  (setopt window-resize-pixelwise t)
  (setopt x-underline-at-descent-line t)

  ;; user
  (setopt user-full-name "Leandro Cardoso")
  (setopt user-mail-address "leandrocardoso@gmail.com")

  ;; WORKAROUND for clipboard integration with Windows
  (when wsl-p
    (setq select-active-regions nil))

  (defvar files-ignore
    '("*.dic""abbrev_defs""words/*"                               ; Emacs
      "GPATH" "GRTAGS" "GTAGS" "TAGS*"                            ; tags
      "main.*.js" "polyfills.*.js" "runtime.*.js" "styles.*.css") ; minified
    "List of files that need to be ignored by grep, project and xref.

Updating this variable has no effect until reevaluation of the other
packages.")

  :hook
  (after-save . executable-make-buffer-file-executable-if-script-p)

  :bind
  ("<escape>" . execute-extended-command)
  ("C-<backspace>" . backward-kill-sexp)
  ("C-c D" . delete-pair)
  ("C-c d" . duplicate-dwim)
  ("C-c M-q" . unfill-paragraph)
  ("C-c C-M-u" . raise-sexp)
  ([remap zap-to-char] . zap-up-to-char)
  (:map ctl-x-x-map
        ("G" . revert-buffer-with-fine-grain)))

(use-package align
  :defer t
  :bind
  ("C-c a" . align-regexp))

(use-package autorevert
  :config
  (setopt auto-revert-verbose nil)
  (global-auto-revert-mode))

(use-package arc-mode
  :defer t
  :config
  (setopt archive-visit-single-files t)

  :bind
  (:map archive-mode-map
        ("<tab>" . archive-next-line)
        ("<backtab>" . archive-previous-line)))

(use-package browse-url
  :config
  (when wsl-p
    ;; Open links in your default Windows browser
    (let ((cmd-exe "/mnt/c/Windows/System32/cmd.exe")
          (cmd-args '("/c" "start")))
      (when (file-exists-p cmd-exe)
        (setopt browse-url-generic-program cmd-exe)
        (setopt browse-url-generic-args cmd-args)
        (setopt browse-url-browser-function 'browse-url-generic)))))

(use-package c-ts-mode
  :defer t
  :config
  (setopt c-ts-mode-enable-doxygen t)
  (setopt c-ts-mode-indent-style 'bsd)
  (setopt c-ts-indent-offset 4))

(use-package calc
  :defer t
  :config
  (setopt calc-multiplication-has-precedence nil))

(use-package calendar
  :defer t
  :config
  (calendar-set-date-style 'european))

(use-package cc-mode
  :defer t
  :config
  (setopt c-guess-region-max 100000)

  (c-add-style "c++-custom" '("stroustrup" (c-offsets-alist (inlambda . 0) (inline-open . 0))))

  (require 'regexp-opt)
  (dolist (mode '(c-mode c++-mode))
    (add-to-list 'c-default-style `(,mode . "c++-custom"))
    (font-lock-add-keywords mode
                            `((,(regexp-opt '("TRUE" "FALSE") 'words) . font-lock-constant-face))))

  (dolist (var '(c-font-lock-extra-types c++-font-lock-extra-types))
    (add-to-list var "BOOL"))

  (defun c-setup ()
    "Setup `c-mode'.  Provided for use in hooks."
    (c-toggle-comment-style -1)) ; Set the comment style to line

  :hook
  (c-mode . c-setup))

(use-package comint
  :defer t
  :config
  (setopt comint-completion-autolist t)
  (setopt comint-input-ignoredups t)
  (setopt comint-prompt-read-only t))

(use-package compile
  :defer t
  :config
  (setopt compilation-scroll-output 'first-error)
  (setopt compilation-error-screen-columns nil))

(use-package completion-preview
  :demand t
  :config
  (when system-windows-p
    (setopt completion-preview-idle-delay 0.2))
  (add-to-list 'completion-preview-commands 'org-self-insert-command)
  (global-completion-preview-mode)

  :bind
  (:map completion-preview-active-mode-map
        ("M-n" . completion-preview-next-candidate)
        ("M-p" . completion-preview-prev-candidate)))

(use-package dabbrev
  :defer t
  :config
  (setopt dabbrev-abbrev-char-regexp "\\sw\\|_\\|-")
  (setopt dabbrev-case-fold-search nil))

(use-package desktop
  :defer t
  :config
  (setopt desktop-save 'ask-if-exists)
  (add-to-list 'desktop-locals-to-save 'buffer-display-time)

  :hook
  (desktop-after-read . clean-buffer-list)
  ;; I am enabling the desktop-save-mode *after* a desktop session is loaded by the `desktop-read'
  ;; command to avoid loading a desktop session on Emacs initialization
  (desktop-after-read . desktop-save-mode))

(use-package diff-mode
  :defer t
  :config
  (setopt diff-font-lock-prettify t))

(use-package dired
  :defer t
  :config
  (setopt dired-auto-revert-buffer t)
  (setopt dired-create-destination-dirs 'ask)
  (setopt dired-dwim-target t)
  (setopt dired-isearch-filenames 'dwim)
  (setopt dired-kill-when-opening-new-dired-buffer t)
  (setopt dired-maybe-use-globstar t)
  (setopt dired-mouse-drag-files t)
  (setopt dired-movement-style 'bounded)

  :bind
  (:map dired-mode-map
        ("<tab>" . dired-next-line)
        ("<backtab>" . dired-previous-line)
        ("M-<return>" . dired-up-directory)
        ("C-=" . dired-compare-directories)
        ("C-+" . dired-create-empty-file))
  (:map ctl-x-map
        ("M-d" . find-name-dired)))

(use-package ediff
  :defer t
  :config
  (setopt ediff-show-ancestor nil)
  (setopt ediff-split-window-function 'split-window-horizontally)
  ;; everything in one frame)
  (setopt ediff-window-setup-function 'ediff-setup-windows-plain))

(use-package ediff-mult
  :defer t
  :config
  (defun ediff-meta-buffer-map-setup ()
    "Setup \"<tab>\" and \"<backtab\" keys. Provided for use in hooks."
    (define-key ediff-meta-buffer-map (kbd "<tab>") 'ediff-next-meta-item)
    (define-key ediff-meta-buffer-map (kbd "<backtab>") 'ediff-previous-meta-item))

  :hook
  (ediff-meta-buffer-keymap-setup . ediff-meta-buffer-map-setup))

(use-package editorconfig
  :config
  (editorconfig-mode))

(use-package eglot
  :defer t
  :init
  (defvar eglot-map (make-sparse-keymap) "Keymap for eglot")
  (defalias 'eglot-map eglot-map)

  :config
  (setopt eglot-ignored-server-capabilities '(:inlayHintProvider))

  :bind
  (:map prog-mode-map
        ("C-c e" . eglot-map))
  (:map eglot-map
        ("e" . eglot)
        ("a" . eglot-code-actions)
        ("r" . eglot-rename)
        ("f" . eglot-format)
        ("F" . eglot-format-buffer)
        ("h" . eglot-inlay-hints-mode)
        ("c" . eglot-list-connections)
        ("s" . eglot-shutdown)
        ("S" . eglot-shutdown-all))

  :hook
  ((c-mode c-ts-mode c++-mode c++-ts-mode
    csharp-mode csharp-ts-mode) . eglot-ensure))

(use-package eldoc
  :config
  (setopt eldoc-echo-area-use-multiline-p t)
  (global-eldoc-mode))

(use-package electric
  :config
  (setopt electric-indent-actions '(yank)))

(use-package elec-pair
  :config
  (electric-pair-mode))

(use-package elisp-mode
  :defer t
  :config
  (require 'mode-local)
  (setq-mode-local emacs-lisp-mode sentence-end-double-space t)

  (require 'font-lock)
  (font-lock-add-keywords 'emacs-lisp-mode '((":\\<\\(disabled\\)\\>" 1 font-lock-warning-face)))

  :bind
  (:map emacs-lisp-mode-map
        ;; eval-defun is also in C-M-x)
        ("C-c C-c" . eval-defun)))

(use-package eshell
  :defer t
  :after misc-extra
  :config
  (define-other-window-command eshell)

  :bind
  (:map ctl-x-map
        ("C-$" . eshell))
  (:map ctl-x-4-map
        ("C-$" . eshell-other-window)))

(use-package em-hist ; eshell history
  :defer t
  :after eshell
  :config
  (setopt eshell-hist-ignoredups t))

(use-package em-term ; eshell visual commands
  :defer t
  :after eshell
  :config
  (add-to-list 'eshell-visual-commands "watch"))

(use-package face-remap
  :defer t
  :config
  (setopt text-scale-mode-step 1.1))

(use-package find-file
  :defer t
  :config
  (setopt cc-search-directories '("." "./*" "../*" "/usr/include" "/usr/local/include/*"))
  (setopt ff-case-fold-search t)

  :bind
  ("C-M-o" . ff-find-other-file))

(use-package ffap
  :config
  (setopt ffap-file-name-with-spaces t)
  (setopt ffap-prefer-remote-file t)
  (ffap-bindings)

  :bind
  (:map ctl-x-x-map
        ("l" . ffap-menu)))

(use-package flymake
  :defer t
  :init
  (defvar flymake-map (make-sparse-keymap) "Keymap for flymake")
  (defalias 'flymake-map flymake-map)

  :config
  (setopt flymake-no-changes-timeout 30)
  (setopt flymake-show-diagnostics-at-end-of-line t)

  :bind
  (:map prog-mode-map
        ("C-c !" . flymake-map))
  (:map flymake-map
        ("f" . flymake-mode)
        ("d" . flymake-disabled-backends)
        ("B" . flymake-reporting-backends)
        ("b" . flymake-running-backends)
        ("n" . flymake-goto-next-error)
        ("p" . flymake-goto-prev-error)
        ("!" . flymake-show-buffer-diagnostics)
        ("P" . flymake-show-project-diagnostics)
        ("l" . flymake-switch-to-log-buffer))

  :hook
  (prog-mode . flymake-mode))

(use-package goto-addr
  :config
  (global-goto-address-mode))

(use-package grep
  :defer t
  :config
  (setopt grep-save-buffers nil)
  (setopt grep-use-headings t)

  ;; These aliases are also used by xref
  (let ((cc (string-replace "*.C" "*.[Cc]" (alist-get "cc" grep-files-aliases nil nil 'equal)))
        (hh (alist-get "hh" grep-files-aliases nil nil 'equal))
        (extra "*.def *.rc"))
    ;; Original cc and cchh lacks *.c
    (setf (alist-get "cc" grep-files-aliases nil nil 'equal) cc)
    (setf (alist-get "cchh" grep-files-aliases nil nil 'equal) (concat cc " " hh))
    (add-to-list 'grep-files-aliases `("cx" . ,(concat cc " " hh " " extra))))

  (add-to-list 'grep-files-aliases '("cs" . "*.cs"))
  (add-to-list 'grep-files-aliases '("web" . "*.css *.htm[l] *.js *.json *.ts"))

  (dolist (file (append '("*.cache" "*.exe" "*.nupkg" "*.so" "*.zip") files-ignore))
    (add-to-list 'grep-find-ignored-files file))

  ;; Enable saving the latest regexp into the `kill-ring'
  (advice-add 'lgrep :after 'kill-new-advice)
  (advice-add 'rgrep :after 'kill-new-advice)
  (advice-add 'zrgrep :after 'kill-new-advice)

  :bind
  ("M-s g" . rgrep)
  ("M-s G" . zrgrep)
  (:map grep-mode-map
        ("u" . rename-uniquely)
        ("k" . keep-lines)
        ("f" . flush-lines)))

(use-package help
  :defer t
  :init
  (defvar find-func-map (make-sparse-keymap) "Keymap for find-func.")
  (defalias 'find-func-map find-func-map)

  (defvar apropos-map (make-sparse-keymap) "Keymap for apropos.")
  (defalias 'apropos-map apropos-map)

  :config
  (setopt describe-bindings-outline t)
  (setopt help-enable-symbol-autoload t)

  :bind
  (:map help-map
        ("," . find-func-map)
        ("a" . apropos-map)
        ("B" . describe-personal-keybindings)
        ("M-x" . which-key-show-top-level)
        ("M-X" . which-key-show-major-mode))
  (:map find-func-map ;This is better than find-function-mode
        ("f" . find-function)
        ("F" . find-function-other-window)
        ("k" . find-function-on-key)
        ("K" . find-function-on-key-other-window)
        ("l" . find-library)
        ("L" . find-library-other-window)
        ("v" . find-variable)
        ("V" . find-variable-other-window))
  (:map apropos-map
        ("a" . apropos)
        ("c" . apropos-command)
        ("d" . apropos-documentation)
        ("f" . apropos-function)
        ("l" . apropos-library)
        ("u" . apropos-user-option)
        ("M-v" . apropos-value)
        ("M-V" . apropos-local-value)
        ("v" . apropos-variable)
        ("V" . apropos-local-variable)))

(use-package hi-lock
  :config
  (global-hi-lock-mode))

(use-package hideshow
  :defer t
  :config
  (setopt hs-isearch-open t)
  (setopt hs-show-indicators t)
  (setopt hs-display-lines-hidden t)

  (defvar-keymap hideshow-repeat-map
    :doc "Keymap to repeat `hs-toggle-hiding'.  Used in `repeat-mode'."
    :repeat t
    "@" #'hs-toggle-hiding)

  :hook
  (prog-mode . hs-minor-mode)

  :bind
  (:map hs-prefix-map
        ("@" . 'hs-toggle-hiding)))

(use-package hl-line
  :config
  ;; WORKAROUND hl-line-mode causes slowness when scrolling down repeatedly
  (setq auto-window-vscroll nil)

  :hook
  ((archive-mode
    dired-mode
    grep-mode
    ibuffer-mode
    occur-mode
    proced-mode
    tabulated-list-mode
    tar-mode) . hl-line-mode))

(use-package ibuffer
  :defer t
  :config
  (setopt ibuffer-display-summary nil)
  ;; increase the name size
  (setopt ibuffer-formats '((mark modified read-only locked
                                  " " (name 48 48 :left :elide)
                                  " " (size 9 -1 :right)
                                  " " (mode 16 16 :left :elide)
                                  " " filename-and-process)
                            (mark " " (name 48 48) " " filename)))
  (setopt ibuffer-marked-char ?*)
  (setopt ibuffer-modified-char ?M)
  (setopt ibuffer-read-only-char ?R)
  (setopt ibuffer-use-header-line 'title)

  :bind
  ([remap list-buffers] . ibuffer)
  (:map ctl-x-4-map
        ("C-b" . ibuffer-other-window)))

(use-package imenu
  :defer t
  :config
  (setopt imenu-auto-rescan t)
  (setopt imenu-flatten 'prefix)
  (setopt imenu-level-separator  " > ")
  (setopt imenu-max-item-length nil)
  (setopt imenu-space-replacement " ")

  :bind
  ("C-z" . imenu)) ; original is suspend-frame

(use-package indent-aux
  :config
  (kill-ring-deindent-mode))

(use-package isearch
  :defer t
  :config
  (setopt isearch-allow-motion t)
  (setopt isearch-allow-scroll 'unlimited)
  (setopt isearch-lazy-count t)
  (setopt isearch-repeat-on-direction-change t)
  (setopt lazy-highlight-initial-delay 0)

  :bind
  (:map isearch-mode-map
        ("<escape>" . isearch-abort)
        ("M-y" . isearch-yank-pop)))

(use-package ispell
  :defer t
  :config
  (setenv "DICTIONARY" "en_US")
  (setenv "DICPATH" (expand-file-name "hunspell/" user-emacs-directory))

  (unless system-windows-p
    (setopt ispell-complete-word-dict (expand-file-name "words/en_US.txt" user-emacs-directory)))

  (setopt ispell-dictionary "en_US")
  (setopt ispell-help-in-bufferp 'electric)
  (setopt ispell-personal-dictionary (expand-file-name "personal-dictonary" user-emacs-directory))
  (setopt ispell-program-name "hunspell")
  (setopt ispell-query-replace-choices t)
  (setopt ispell-save-corrections-as-abbrevs t)
  (setopt ispell-silently-savep t)

  ;; Hunspell doesn't create a personal dictionary file automatically
  (unless (file-exists-p ispell-personal-dictionary)
    (write-region "" nil ispell-personal-dictionary))

  ;; Add current dictionary to mode-line
  (add-to-list 'mode-line-misc-info
               '(:eval (when ispell-current-dictionary
                         (format "%s" ispell-current-dictionary))))

  :bind
  ("C-x M-$" . ispell-change-dictionary))

(use-package man
  :defer t
  :init
  ;; unset compose-mail keys to use it with man
  (global-unset-key (kbd "C-x m"))   ; compose-mail
  (global-unset-key (kbd "C-x 4 m")) ; compose-mail-other-window
  (global-unset-key (kbd "C-x 5 m")) ; compose-mail-other-frame

  :config
  (setopt Man-notify-method 'thrifty)
  (setopt Man-width-max nil)

  :bind
  (:map ctl-x-map
        ("m" . man)))

(use-package midnight
  :config
  (setopt clean-buffer-list-delay-general 2)
  (midnight-mode))

(use-package minibuffer
  :bind
  ("C-<tab>" . completion-at-point))

(use-package misc
  :config
  (setopt duplicate-line-final-position 1)
  (setopt duplicate-region-final-position 1))

(use-package mouse
  :config
  (setopt context-menu-mode t)
  (setopt mouse-yank-at-point t)
  (setopt mouse-drag-and-drop-region t)
  (setopt mouse-drag-and-drop-region-cross-program t)
  (setopt mouse-drag-mode-line-buffer t))

(use-package mule
  :config
  ;; Set coding system to utf-8
  (set-language-environment "UTF-8")

  ;; Force unix EOL in emacs-lisp files outside of unix
  (modify-coding-system-alist 'file "\\.el\\'" 'prefer-utf-8-unix))

(use-package novice
  :defer t
  :config
  (setq disabled-command-function nil))

(use-package newcomment
  :config
  (setq-default comment-column 0)

  (defun comment-column-setup ()
    "Setup `comment-column' to the default value."
    (setq comment-column (default-value 'comment-column)))

  :hook
  ;; WORKAROUND Some modes (like emacs-lisp-mode) have the bad habit of overwriting comment-column
  (prog-mode . comment-column-setup))

(use-package nxml-mode
  :defer t
  :mode "\\.xaml\\'"
  :config
  (setopt nxml-child-indent (default-value 'tab-width))
  (setopt nxml-slash-auto-complete-flag t))

(use-package org
  :defer t
  :init
  (defvar org-out-map (make-sparse-keymap) "Keymap for org-mode commands outside org-mode")
  (defalias 'org-out-map org-out-map)

  :config
  (setopt org-M-RET-may-split-line '((default . nil)))           ; don't split the line at the cursor position when ALT+ENTER
  (setopt org-blank-before-new-entry '((heading . nil)
                                       (plain-list-item . nil))) ; don't automatically put new line chars
  (setopt org-fontify-done-headline nil)                         ; don't change the face of a headline if it is marked DONE
  (setopt org-hierarchical-todo-statistics nil)                  ; all entries in the subtree are considered
  (setopt org-imenu-depth 3)                                     ; maximum level for Imenu access
  (setopt org-level-color-stars-only t)                          ; fontify only the stars in each headline
  (setopt org-outline-path-complete-in-steps nil)                ; display everything
  (setopt org-special-ctrl-a/e t)                                ; special headline handling
  (setopt org-src-window-setup 'current-window)                  ; show edit buffer in the current window
  (setopt org-startup-truncated nil)                             ; don't set `truncate-lines', this break long tables
  (setopt org-tag-faces `(("doubt" .         ,(face-foreground 'ansi-color-yellow))
                          ("important" .     ,(face-foreground 'ansi-color-magenta))
                          ("low_priority" .  ,(face-foreground 'ansi-color-blue))
                          ("high_priority" . ,(face-foreground 'ansi-color-red))))
  (setopt org-tag-persistent-alist '(("doubt" . ?d)
                                     ("important" . ?i)
                                     ("low_priority" . ?l)
                                     ("high_priority" . ?h)))    ; tags always available in Org files
  (setopt org-tags-column (- fill-column))                       ; align tags at the right margin
  (setopt org-tags-sort-function 'string<)                       ; align tags using alphabetic order
  (setopt org-todo-keywords '((sequence "TODO(t)" "WAITING(w)" "BLOCKED(b)" "|" "DONE(d)" "CANCELED(c)")))
  (setopt org-todo-keyword-faces `(("WAITING" . (:foreground ,(face-foreground 'warning) :weight bold))
                                   ("BLOCKED" . (:foreground ,(face-foreground 'warning) :weight bold))))

  :bind
  ("C-c o" . org-out-map)
  (:map org-out-map
        ("l" . org-store-link)
        ("t" . orgtbl-mode)
        ("s" . orgalist-mode))
  (:map org-mode-map
        ("C-c M-t" . org-toggle-link-display)
        ;; WORKAROUND avoid it to be override by a global key
        ("M-<return>" . org-meta-return)))

(use-package ox ; org export
  :defer t
  :after org
  :config
  (setopt org-export-copy-to-kill-ring 'if-interactive)
  (setopt org-export-initial-scope 'subtree)
  (setopt org-export-preserve-breaks t)
  (setopt org-export-with-author nil)
  (setopt org-export-with-sub-superscripts nil)
  (setopt org-export-with-title nil)
  (setopt org-export-with-toc nil))

(use-package ox-ascii ; org export ascii
  :defer t
  :after ox
  :config
  (setopt org-ascii-caption-above t)
  (setopt org-ascii-text-width most-positive-fixnum))

(use-package package
  :config
  (add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/"))
  (add-to-list 'package-archives '("melpa stable" . "https://stable.melpa.org/packages/"))

  (setopt package-archive-priorities
          '(("melpa"        . 3)
            ("nongnu"       . 2)
            ("gnu"          . 1)
            ("melpa stable" . 0)))

  ;; WORKAROUND to avoid issues updating packages due to network restrictions
  (when (and system-windows-p rdi-p)
    (setopt package-check-signature nil))

  :bind
  ;; original is mark-page
  (:map ctl-x-map
        ("C-p" . list-packages)))

(use-package prog-mode
  :defer t
  :bind
  (:map prog-mode-map
        ("<f9>" . compile)))

(use-package project
  :defer t
  :config
  (setopt project-kill-buffers-display-buffer-list t)
  (setopt project-vc-ignores files-ignore)
  (setopt project-vc-merge-submodules nil))

(use-package repeat
  :config
  (repeat-mode))

(use-package recentf
  :config
  (setopt recentf-autosave-interval 300)
  (setopt recentf-max-saved-items 200)
  (setopt recentf-show-messages nil)
  (recentf-mode))

(use-package register
  :defer t
  :config
  (setopt register-use-preview t))

(use-package replace ; occur
  :defer t
  :bind
  (:map occur-mode-map
        ("<tab>" . occur-next)
        ("<backtab>" . occur-prev)))

(use-package savehist
  :config
  (savehist-mode))

(use-package saveplace
  :config
  (setopt save-place-autosave-interval 300)
  (save-place-mode))

(use-package shell
  :defer t
  :after misc-extra
  :config
  (define-other-window-command shell)

  :bind
  (:map ctl-x-map
        ("$" . shell))
  (:map ctl-x-4-map
        ("$" . shell-other-window)))

(use-package shortdoc
  :defer t
  :config
  (add-hook 'help-fns-describe-function-functions 'shortdoc-help-fns-examples-function)

  :bind
  (:map help-map
        ("s" . shortdoc-display-group))) ; original is describe-syntax

(use-package simple
  :config
  (defun truncate-lines-on ()
    "Enable `truncate-lines' in the current buffer.

This function enables `truncate-lines', unless `visual-line-mode' is
turned on, as it could produce confusing results.

Provided for use in hooks."
    (setopt truncate-lines (not visual-line-mode)))

  (defun truncate-lines-off ()
    "Disable `truncate-lines' in the current buffer.

Provided for use in hooks."
    (setopt truncate-lines nil))

  (defun kill-new-advice (string &rest _r)
    "Make STRING the latest kill in the kill ring.

This function is intended to be used as an advice.  Parameter R exists
for compatibility only.

See `kill-new' for details."
    (kill-new string))

  (setq-default indent-tabs-mode nil)

  (setopt copy-region-blink-delay 0.25)
  (setopt eval-expression-print-length nil)
  (setopt goto-line-history-local t)
  (setopt kill-do-not-save-duplicates t)
  (setopt kill-whole-line t)
  (setopt next-error-message-highlight t)
  (setopt normal-erase-is-backspace nil)
  (setopt read-extended-command-predicate 'command-completion-default-include-p)
  (setopt save-interprogram-paste-before-kill t)
  (setopt shell-command-prompt-show-cwd t)
  (setopt shift-select-mode nil)
  (setopt what-cursor-show-names t)

  :hook
  ((grep-setup occur-mode xref--xref-buffer-mode) . truncate-lines-on)
  ;; WORKAROUND force truncate-lines to nil because setting it on initialization is unreliable
  ((prog-mode text-mode) . truncate-lines-off)

  :bind
  ("C-M-|" . delete-indentation)
  ("C-c <tab>" . indent-tabs-mode)
  ("C-c SPC" . cycle-spacing) ; M-SPC doesn´t work on WSL
  ;; capitalize keys
  ([remap capitalize-word] . capitalize-dwim)
  ([remap downcase-word] . downcase-dwim)
  ([remap upcase-word] . upcase-dwim)
  ;; special mode like occur and xref
  (:map special-mode-map
        ("f" . flush-lines)
        ("k" . keep-lines)
        ("u" . rename-uniquely)))

(use-package select
  :config
  ;; Treat clipboard input as UTF-8 string first; compound text next, etc.
  (setopt x-select-request-type '(UTF8_STRING COMPOUND_TEXT TEXT STRING)))

(use-package server
  :config
  (unless noninteractive
    (if (server-running-p)
        (message "Server already running")
      (message "Starting server")
      (server-start))))

(use-package so-long
  :config
  (global-so-long-mode))

(use-package sort
  :defer t
  :bind
  ("C-c s" . sort-lines))

(use-package sql
  :defer t
  :config
  (setopt sql-input-ring-file-name  (expand-file-name "sql-history" user-emacs-directory)))

(use-package subword
  :config
  (global-subword-mode))

(use-package time
  :defer t
  :config
  (setopt display-time-24hr-format t)
  (setopt display-time-interval 15)
  (setopt display-time-load-average-threshold 0.30))

(use-package tooltip
  :config
  (setopt tooltip-resize-echo-area t)
  (tooltip-mode -1))

(use-package tramp
  :defer t
  :config
  (setopt tramp-verbose 2)
  (setopt tramp-use-connection-share t))

(use-package transient
  :defer t
  :config
  (setopt transient-default-level 7))

(use-package treesit
  :defer t
  :config
  (setopt treesit-auto-install-grammar 'always)
  (setopt treesit-enabled-modes t))

(use-package uniquify
  :config
  (setopt uniquify-buffer-name-style 'post-forward))

(use-package vc
  :defer t
  :config
  (setopt vc-command-messages t)
  (setopt vc-find-revision-no-save t)
  (setopt vc-follow-symlinks t)

  ;; git
  (setopt vc-git-print-log-follow t)

  :bind
  (:map vc-prefix-map
        ("C-d" . vc-dir-root)
        ("e" . vc-ediff)))

(use-package vc-dir
  :defer t
  :bind
  (:map vc-dir-mode-map
        ("e" . vc-ediff)))

(use-package warnings
  :defer t
  :config
  (setopt warning-display-at-bottom nil))

(use-package which-key
  :demand t
  :config
  (setopt which-key-max-description-length 64)
  (setopt which-key-sort-order 'which-key-local-then-key-order)
  (setopt which-key-idle-secondary-delay 0.0)
  (which-key-mode))

(use-package whitespace
  :defer t
  :init
  (defvar whitespace-map (make-sparse-keymap) "Keymap for whitespace commands")
  (defalias 'whitespace-map whitespace-map)
  (global-whitespace-mode)

  :config
  (setopt whitespace-line-column nil) ; use `fill-column' value
  (setopt whitespace-style '(face page-delimiters))

  :bind
  ("C-c w" . whitespace-map)
  (:map whitespace-map
        ("c" . whitespace-cleanup)
        ("C" . whitespace-cleanup-region)
        ("o" . whitespace-toggle-options)
        ("O" . global-whitespace-toggle-options)
        ("r" . whitespace-report)
        ("R" . whitespace-report-region)
        ("m" . whitespace-mode)
        ("M" . global-whitespace-mode)
        ("C-r" . delete-whitespace-rectangle) ; rect.el
        ("t" . delete-trailing-whitespace)))  ; simple.el

(use-package windmove
  ;; See `framemove' for frame related functionality
  :config
  ;; Enable windmove - CTRL was chosen because it is the only modifier not used by org-mode
  (windmove-default-keybindings 'ctrl)
  (windmove-swap-states-default-keybindings '(ctrl shift)))

(use-package window
  :config
  ;; display-buffer-alist guide:
  ;;   https://www.masteringemacs.org/article/demystifying-emacs-window-manager
  (setopt display-buffer-alist
          `((,(rx string-start "*"
                  (or "Apropos"
                      "Backtrace"
                      "Compile-Log"
                      (seq "Flymake diagnostics" (* not-newline))
                      "Help"
                      "Warnings")
                  "*" string-end)
             (display-buffer-reuse-window
              display-buffer-pop-up-window
              display-buffer-use-least-recent-window))))
  (setopt split-height-threshold 80)
  (setopt split-width-threshold 200)

  :bind
  ("S-<up>" . scroll-down-line)
  ("C-S-p" . scroll-down-line)
  ("S-<down>" . scroll-up-line)
  ("C-S-n" . scroll-up-line)
  (:map ctl-x-map
        ("K" . kill-buffer-and-window)))

(use-package winner
  :demand t
  :config
  (winner-mode)

  :bind
  (:map winner-mode-map
        ("C-c [" . winner-undo)
        ("C-c ]" . winner-redo)))

(use-package xref
  :defer t
  :config
  (setopt xref-search-program (if (executable-find "rg") 'ripgrep 'grep))
  (setopt xref-show-definitions-function 'xref-show-definitions-completing-read)

  ;; Enable saving the latest regexp into the `kill-ring'
  (advice-add 'xref--find-xrefs :after 'kill-new-advice)
  (advice-add 'xref-matches-in-files :after 'kill-new-advice)

  :bind
  (:map xref--xref-buffer-mode-map
        ("<tab>" . xref-next-line)
        ("<backtab>" . xref-prev-line)
        ("M-<return>" . xref-quit-and-goto-xref)))


;;;;;;;;;;;;;;;;;;;;;;;
;; External packages ;;
;;;;;;;;;;;;;;;;;;;;;;;

(use-package atomic-chrome
  :ensure t
  :demand t
  :config
  (setopt atomic-chrome-default-major-mode 'org-mode)
  (atomic-chrome-start-server))

(use-package avy
  :ensure t
  :defer t
  :config
  (setopt avy-all-windows nil)

  :bind
  ("C-M-;" . avy-goto-word-1)
  ("C-<dead-acute>" . avy-goto-word-1)
  ("C-M-:" . avy-goto-char-in-line)
  (:map isearch-mode-map
        ("C-M-;" . avy-isearch)
        ("C-<dead-acute>" . avy-isearch)))

(use-package cape
  :ensure t
  :init
  (add-hook 'completion-at-point-functions 'cape-dabbrev 10)
  (add-hook 'completion-at-point-functions 'cape-file 20)

  :config
  (defun cape-setup-elisp-mode ()
    "Setup `completion-at-point-functions' to use a non-exclusive version of
`elisp-completion-at-point'.  This allows to fallback to other functions
when it doesn't return any candidate.  Provided for use in hooks."
    (defalias 'elisp-completion-at-point-nonexclusive
      (cape-capf-nonexclusive 'elisp-completion-at-point)
      "Non-exclusive version of `elisp-completion-at-point'")
    (setq-local completion-at-point-functions (list 'elisp-completion-at-point-nonexclusive t)))

  (defun cape-use-ispell-word-dict ()
    "Returns `ispell-complete-word-dict'.  Provided for use in `cape-dict-file'."
    ispell-complete-word-dict)

  (setopt cape-dabbrev-buffer-function 'cape-text-buffers)
  (setopt cape-dict-file 'cape-use-ispell-word-dict)

  :bind
  ("C-c p" . cape-prefix-map)
  ([remap dabbrev-expand] . cape-dabbrev)

  :hook
  (emacs-lisp-mode . cape-setup-elisp-mode))

(use-package corfu
  :ensure t
  :config
  (setopt corfu-auto t)
  (setopt corfu-auto-delay 3.0)
  (setopt corfu-echo-delay 0)
  (global-corfu-mode)
  (corfu-echo-mode)

  :bind
  (:map corfu-map
        ;; unbind RET, so I can insert a newline without selecting the first candidate, this is
        ;; handling when using corfu-auto
        ("RET" . nil)))

(use-package corfu-prescient
  :ensure t
  :after (corfu prescient)
  :config
  (setopt corfu-prescient-override-sorting t)
  (corfu-prescient-mode))

(use-package crux
  :ensure t
  :defer t
  :bind
  ;; edit
  ("C-c C-q" . crux-indent-defun)
  ([remap kill-line] . crux-kill-and-join-forward)
  ("C-S-<backspace>" . crux-kill-line-backwards)
  ("C-c k" . crux-kill-whole-line)
  ("M-<return>" . crux-smart-open-line)
  ("M-S-<return>" . crux-smart-open-line-above)
  ;; misc
  ("C-c C-S-k" . crux-indent-rigidly-and-copy-to-clipboard)
  ([remap keyboard-quit] . crux-keyboard-quit-dwim)
  ([remap rename-buffer] . crux-rename-buffer-and-file)
  (:map ctl-x-map
        ("I" . crux-find-user-init-file))
  (:map ctl-x-x-map
        ("D" . crux-delete-file-and-buffer)))

(use-package csv-mode
  :ensure t)

(use-package doom-modeline
  :ensure t
  :config
  (setopt doom-modeline-buffer-file-name-style 'file-name-with-project)
  (setopt doom-modeline-height 30)
  (setopt doom-modeline-indent-info t)
  (setopt doom-modeline-vcs-display-function 'ignore)

  (doom-modeline-mode))

(use-package engine-mode
  :ensure t
  :config
  (engine-mode)
  (load (expand-file-name "engine-mode-config" user-emacs-directory)))

(use-package enlight
  :ensure t
  :demand t
  :config
  (setopt initial-buffer-choice #'enlight)

  (setopt enlight-content
          (concat
           (nerd-icons-sucicon "nf-custom-emacs"
                               :height 2.0 :v-adjust 0
                               :face '(:inherit nerd-icons-purple))
           (propertize (format " Welcome to Emacs %s\n" emacs-version)
                       'face '(:inherit font-lock-type-face :weight bold))
           (enlight-menu
            '(("\nAction"
               ("Desktop read" (desktop-read) "d")
               ("Edit file" find-file "f")
               ("Edit recent file" (recentf-find-file) "r")
               ("Select project" project-switch-project "p"))
              ("\nEmacs User Directory"
               ("Edit init.el" (find-file user-init-file) "i")
               ("Edit file" (let ((default-directory user-emacs-directory)) (project-find-file)) "u")
               ("Dired" (dired user-emacs-directory) "U")
               ("Magit" (magit-status user-emacs-directory) "m"))
              ("\nUtil"
               ("List Packages" (list-packages) "P")
               ("Scratch.org" (switch-to-scratch-org) "S")
               ("Eshell" (eshell) "E")
               ("Shell" (shell) "$")
               ("Quit Emacs" (save-buffers-kill-terminal) "Q"))))))

  :bind
  ("<f12>" . enlight-open))

(use-package fish-mode
  :ensure t)

(use-package flymake-codespell
  :ensure t
  :after flymake
  :hook
  (prog-mode . flymake-codespell-setup-backend))

(use-package flyspell-correct
  :ensure t
  :bind
  ([remap ispell-word] . flyspell-correct-at-point))

(use-package framemove
  :ensure t
  :vc (:url "https://github.com/emacsmirror/framemove.git")
  :after windmove
  :config
  (setq framemove-hook-into-windmove t))

(use-package git-link
  :ensure t
  :defer t
  :config
  (setopt git-link-use-commit t)

  :bind
  ("C-c l" . git-link-dispatch))

(use-package goto-chg
  :ensure t
  :defer t
  :bind
  ("C-." . goto-last-change)
  ("C-," . goto-last-change-reverse))

(use-package gtags-mode
  :ensure t
  :config
  ;; Force .h files to be treated as a C++
  (setenv "GTAGSFORCECPP" "1")

  (gtags-mode)

  :bind
  (:map project-prefix-map
        ("T" . gtags-mode-update)))

(use-package highlight-parentheses
  :ensure t
  :config
  (global-highlight-parentheses-mode)

  :hook
  (minibuffer-setup . highlight-parentheses-minibuffer-setup))

(use-package isearch-dabbrev
  :ensure t
  :defer t
  :bind
  (:map isearch-mode-map
        ("<tab>" . isearch-dabbrev-expand)))

;; TODO review js2 and typescript modes
(use-package js2-mode
  :disabled t
  :ensure t
  :defer t
  :config
  ;; Use js2-minor-mode for syntax highlight, jump-to-definition and imenu
  ;; (defun js2-minor-mode-setup ()
  ;;   (setq-local imenu-create-index-function #'js2-mode-create-imenu-index))
  ;; (add-hook 'js2-minor-mode-hook 'js2-minor-mode-setup)
  ;; (define-key js2-minor-mode-map [remap js-find-symbol] #'js2-jump-to-definition)
  (setopt js2-missing-semi-one-line-override t)
  (setopt js2-mode-assume-strict t)

  :hook
  (js-mode . js2-minor-mode))

(use-package magit
  :ensure t
  :defer t
  :after project
  :init
  ;; Snippet from magit-extra package, copied here so I don't need to load magit before I need to
  ;; use it.
  (keymap-set project-prefix-map "m" 'magit-project-status)
  (add-to-list 'project-switch-commands '(magit-project-status "Magit") t)

  :config
  (defun magit-diff-extra-stat-arguments-setup ()
    "Setup `magit-diff-extra-stat-arguments'."
    (when-let* ((window (get-buffer-window (current-buffer) 'visible)))
      (list (format "--stat-width=%d" (window-width))
            (format "--stat-graph-width=%d" (/ (window-width) 5))
            "--compact-summary")))

  (setopt magit-clone-always-transient t)
  (setopt magit-diff-extra-stat-arguments 'magit-diff-extra-stat-arguments-setup)
  (setopt magit-ediff-dwim-show-on-hunks t)
  (setopt magit-format-file-function 'magit-format-file-nerd-icons)
  (setopt magit-update-other-window-delay 1)

  ;; Windows specific settings
  (when system-windows-p
    (setopt magit-process-connection-type nil)
    (setopt magit-refresh-status-buffer nil)

    ;; EXPERIMENTAL performance settings
    (setopt magit-diff-highlight-indentation nil)
    (setopt magit-diff-highlight-trailing nil)
    (setopt magit-diff-paint-whitespace nil)
    (setopt magit-diff-highlight-hunk-body nil)
    (setopt magit-diff-refine-hunk nil)
    (remove-hook 'magit-refs-sections-hook 'magit-insert-tags)
    (remove-hook 'server-switch-hook 'magit-commit-diff)) ; remove diff output from commit

  :bind
  (:map magit-mode-map
        ("M-u" . magit-section-up)
        ([remap previous-line] . magit-previous-line)
        ([remap next-line] . magit-next-line))
  (:map magit-file-section-map
        ("SPC" . magit-diff-visit-file-other-window))
  (:map magit-hunk-section-map
        ("SPC" . magit-diff-visit-file-other-window)))

(use-package marginalia
  :ensure t
  :demand t
  :config
  (setopt marginalia-field-width 120)
  (marginalia-mode)

  ;; recentf-extra integration
  (add-to-list 'marginalia-command-categories '(recentf-find-file . file))
  (add-to-list 'marginalia-command-categories '(recentf-find-file-other-window . file))
  (add-to-list 'marginalia-command-categories '(recentf-find-file-other-frame . file))

  :bind
  (:map minibuffer-local-map
        ("M-A" . marginalia-cycle)))

(use-package markdown-mode
  :ensure t
  :defer t)

(use-package move-dup
  :ensure t
  :bind
  ("M-<down>" . move-dup-move-lines-down)
  ("M-n" . move-dup-move-lines-down)
  ("M-<up>" . move-dup-move-lines-up)
  ("M-p" . move-dup-move-lines-up))

(use-package nerd-icons
  :ensure t)

(use-package nerd-icons-completion
  :ensure t
  :defer t
  :after (marginalia nerd-icons)
  :config
  (nerd-icons-completion-mode)
  (add-hook 'marginalia-mode-hook 'nerd-icons-completion-marginalia-setup))

(use-package nerd-icons-dired
  :ensure t
  :defer t
  :after (dired nerd-icons)
  :hook
  (dired-mode . nerd-icons-dired-mode))

(use-package nerd-icons-ibuffer
  :ensure t
  :defer t
  :after (ibuffer nerd-icons)
  :config
  (setopt nerd-icons-ibuffer-formats '((mark modified read-only locked
                                             " " (name 48 48 :left :elide)
                                             " " (size-h 6 -1 :right)
                                             " " (icon 2 2)
                                             (mode 16 16 :left :elide)
                                             " " filename-and-process+)
                                       (mark " " (name 48 48) " " filename)))

  :hook
  (ibuffer-mode . nerd-icons-ibuffer-mode))

(use-package ox-jira ; org export jira
  :ensure t
  :defer t
  :after ox
  :config
  ;; Override to preserve newlines in paragraphs
  (defun ox-jira-paragraph-override (_paragraph contents _info)
    "Transcode a PARAGRAPH element from Org to JIRA.
CONTENTS is the contents of the paragraph, as a string.  INFO is
the plist used as a communication channel."
    (replace-regexp-in-string "\n\\([^\']\\)" " \n\\1" contents))

  (advice-add 'ox-jira-paragraph :override 'ox-jira-paragraph-override))

(use-package plantuml-mode
  :ensure t
  :defer t
  :config
  (setopt plantuml-indent-level 4)
  (setopt plantuml-jar-path (let ((plantuml-dir (expand-file-name "plantuml" user-emacs-directory)))
                              (when (file-directory-p plantuml-dir)
                                (car (directory-files plantuml-dir t "plantuml.*jar")))))
  (setopt plantuml-default-exec-mode (if plantuml-jar-path 'jar 'server)))

(use-package prescient
  :ensure t
  :config
  (setopt completion-styles '(prescient basic))
  (setopt completion-preview-sort-function 'prescient-completion-sort)
  (setopt prescient-save-file (expand-file-name "prescient-save.el" user-emacs-directory))
  (prescient-persist-mode))

(use-package rainbow-mode
  :ensure t
  :defer t)

(use-package rotate-text
  :ensure t
  :vc (:url "https://github.com/emacsmirror/rotate-text.git")
  :defer t
  :config
  (setopt rotate-text-words
          '(("active" "inactive")
            ("enable" "disable")
            ("enables" "disables")
            ("enabled" "disabled")
            ("height" "width")
            ("high" "low")
            ("left" "right" "top" "bottom")
            ("january" "february" "march" "april" "may" "june" "july"
             "august" "september" "october" "november" "december")
            ("monday" "tuesday" "wednesday" "thursday" "friday" "saturday" "sunday")
            ("on" "off")
            ("true" "false")
            ("yes" "no")
            ("zero" "one" "two" "three" "four" "five" "six" "seven" "eight" "nine"
             "ten" "eleven" "twelve" "thirteen" "fourteen" "fifteen"
             "sixteen" "seventeen" "eighteen" "nineteen"
             "twenty" "thirty" "forty" "fifty" "sixty" "seventy" "eighty" "ninety"
             "hundred" "thousand" "million" "billion")))
  (setopt rotate-text-symbols
          '(("and" "or")
            ("private" "protected" "public")
            ("t" "nil")))

  :bind
  ("C-=" . rotate-text)
  ("C-+" . rotate-text-backward))

(use-package symbol-overlay
  :ensure t
  :defer t
  :hook
  (prog-mode . symbol-overlay-mode))

;; TODO review js2 and typescript modes
(use-package tide
  :disabled t
  :ensure t
  :defer t
  :config
  (setopt tide-completion-detailed t)
  (setopt tide-imenu-flatten t)
  (setopt tide-server-max-response-length 10240000)

  ;; format the buffer before saving
  (add-hook 'before-save-hook 'tide-format-before-save)
  (add-hook 'typescript-mode-hook 'tide-setup)

  ;; Force bundled tide tsserver
  (defun tide-force-bundled-tsserver ()
    "Force use of bundled tide tsserver.
See `tide-tsserver-executable'."
    (interactive)
    (setopt tide-tsserver-executable
            (car (directory-files-recursively (concat user-emacs-directory "elpa/") tide--tsserver)))))

(use-package tldr
  :ensure t
  :defer t
  :config
  (setopt tldr-enabled-categories '("common" "linux")))

(use-package vertico
  :ensure t
  :demand t
  :config
  (vertico-mode)

  :bind
  (:map vertico-map
        ("<escape>" . abort-minibuffers)))

(use-package vertico-prescient
  :ensure t
  :after (vertico prescient)
  :config
  (setopt vertico-prescient-override-sorting t)
  (vertico-prescient-mode))

(use-package volatile-highlights
  :ensure t
  :config
  (with-eval-after-load "move-dup"
    (vhl/define-extension 'move-dup 'move-dup-duplicate-down 'move-dup-duplicate-up
                          'move-dup-move-line 'move-dup-move-lines-down 'move-dup-move-lines-up
                          'move-dup-move-region)
    (vhl/install-extension 'move-dup))

  (volatile-highlights-mode)
  ;; Modes must be disabled only *after* the global setting is enabled
  (vhl/ext/hideshow/off)
  ;; query-replace highlights unrelated text when other commands are executed, which is annoying
  (vhl/ext/query-replace/off))

(use-package ws-butler
  :ensure t
  :config
  (setopt ws-butler-keep-whitespace-before-point nil)

  (defun ws-butler-mode-on ()
    "Enable `ws-butler-mode'.  Provided for use in hooks."
    (message "ws-butler-global-mode enabled")
    (ws-butler-global-mode 1))

  (defun ws-butler-mode-off ()
    "Disable `ws-butler-mode'.  Provided for use in hooks."
    (message "ws-butler-global-mode disabled")
    (ws-butler-global-mode -1))

  (ws-butler-global-mode)

  :hook
  ;; Disable `ws-butler' when a buffer is being edited by ediff and re-enable when quitting ediff
  (ediff-cleanup . ws-butler-mode-on)
  (ediff-startup . ws-butler-mode-off))

(use-package yaml-mode
  :ensure t
  :defer t)

(use-package yasnippet
  :ensure t
  :defer t
  :config
  (setopt yas-wrap-around-region t)

  :hook
  ((prog-mode text-mode) . yas-minor-mode))

(use-package yasnippet-snippets
  :ensure t
  :defer t
  :after yasnippet)


;;;;;;;;;;;;;;;;;;;;
;; Local packages ;;
;;;;;;;;;;;;;;;;;;;;

(use-package arc-mode-extra
  :defer t
  :after arc-mode
  :bind
  (:map archive-mode-map
        ([remap back-to-indentation] . archive-move-to-filename)))

(use-package dired-extra
  :defer t
  :after dired
  :bind
  (:map dired-mode-map
        ("K" . dired-do-backup)
        ("M-=" . dired-do-ediff)
        ([remap back-to-indentation] . dired-position-at-filename))
  (:map wdired-mode-map
        ([remap back-to-indentation] . dired-position-at-filename)))

(use-package dynamic-font-size
  :demand t
  :config
  (dynamic-font-size-mode)

  :bind
  ("C-M-=" . dynamic-font-size-adjust))

(use-package ediff-extra
  :demand t
  :config
  (ediff-extra-setup-copy-AB-to-C)
  (ediff-extra-setup-text-scale)
  (ediff-extra-setup-window-configuration)
  (ediff-extra-setup-global-keymap))

(use-package edit-extra
  :config
  (setq-default major-mode 'set-auto-mode+)

  :hook
  ((text-mode prog-mode conf-mode) . infer-indentation-style)
  (prog-mode . font-lock-todo-setup)

  :bind
  ("M-#" . base64-encode-dwim)
  ([remap delete-blank-lines] . delete-all-blank-lines)
  ("C-h" . mark-line) ; original is help prefix, but we have f1 for it
  ("C-c S" . sort-words)
  (:map prog-mode-map
        ("C-;" . smart-semicolon)))

(use-package ffap-extra
  :demand t
  :after ffap)

(use-package files-extra
  :init
  (cleanup-user-compiled-lisp)
  (advice-add 'prepare-user-lisp :after 'cleanup-user-compiled-lisp)

  :bind
  (:map ctl-x-x-map
        ("w" . copy-file-or-buffer-name-as-kill)
        ("W" . copy-file-or-buffer-name-directory-as-kill)
        ("k" . make-backup-buffer))
  (:map emacs-lisp-mode-map
        ("C-c C-u" . prepare-user-lisp)))

(use-package flymake-extra
  :defer t
  :after flymake
  :bind
  (:map flymake-map
        ("@" . flymake-toggle-show-diagnostics-at-end-of-line)))

(use-package font-extra
  :defer t)

(use-package fragment
  :defer t
  :after nxml-mode)

(use-package frame-window-extra
  :after window
  :demand t
  :config
  (window-split-dynamic-threshold-setup)

  (put 'other-window-split-if-single 'repeat-map 'other-window-repeat-map)

  :bind
  ("M-o" . other-window-split-if-single)
  ("M-O" . other-window-backward)
  ([remap toggle-frame-fullscreen] . toggle-frame-fullscreen+)
  (:map ctl-x-map
        ("o" . other-frame) ; original is other-window
        ("O" . other-frame) ; original is other-window-backward
        ("M-o" . split-window-dwim)
        ("C-M-k" . kill-buffer)
        ("k" . kill-current-buffer) ; original is kill-buffer
        ("M-k" . kill-other-buffer-and-window)
        ("M-0" . delete-other-window))
  (:map ctl-x-4-map
        ("k" . kill-other-buffer-and-window)
        ("q" . delete-other-window)))

(use-package gtags-mode-extra
  :defer t
  :after gtags-mode
  :bind
  (:map project-prefix-map
        ("t" . gtags-mode-project-create)))

(use-package horizontal-split-control
  :demand t
  :config
  (disable-horizontal-split)

  :bind
  (:map ctl-x-map
        ("_" . toggle-horizontal-split)))

(use-package ibuffer-project
  :demand t
  :after ibuffer
  :hook
  (ibuffer . ibuffer-set-filter-groups-by-project))

(use-package imenu-faces
  :after imenu)

(use-package ispell-extra
  :after ispell
  :config
  (setopt ispell-words-directory (file-name-directory ispell-complete-word-dict))

  :bind
  ("C-x C-M-$" . ispell-dictionary-info))

(use-package markdown-mode-extra
  :after markdown-mode
  :bind
  (:map markdown-mode-map
        ("C-c C-g" . markdown-guide)))

(use-package misc-extra
  :demand t
  :config
  (set-first-font '("Source Code Pro" "Cascadia Mono" "Consolas"))

  ;; Don't cleanup the buffer list when Emacs is idle during weekends and holidays
  (advice-add 'clean-buffer-list :before-while 'clean-buffer-list-check-idle-time-advice)

  ;; Display a clock when Emacs is in fullscreen
  (smart-display-time-mode)
  (advice-add 'toggle-frame-fullscreen :after 'smart-display-time-mode)

  ;; repeat-map
  (put 'backward-page-smart 'repeat-map 'page-navigation-repeat-map)
  (put 'forward-page-smart 'repeat-map 'page-navigation-repeat-map)

  :bind
  ([remap backward-page] . backward-page-smart)
  ([remap forward-page] . forward-page-smart)
  (:map minibuffer-local-map
        ("C-w" . yank-word-at-point-into-minibuffer)
        ("C-M-w" . yank-symbol-at-point-into-minibuffer))
  (:map ctl-x-map
        ("C-M-o" . switch-to-scratch-org)))

(use-package msvs
  :if (or system-windows-p wsl-p)
  :demand t
  :config
  (cond (system-windows-p
         (require 'w32-extra)
         (setopt msvs-convert-filename-function 'w32-convert-filename))
        (wsl-p
         (require 'wsl-extra)
         (setopt msvs-convert-filename-function 'wsl-convert-filename-to-windows))))

(use-package nuget
  :if (or system-windows-p wsl-p)
  :demand t
  :config
  (when (and wsl-p rdi-p)
    (setopt nuget-config-file "/mnt/c/Users/lecardos/AppData/Roaming/NuGet/NuGet.Config"))

  (when rdi-p
    (setopt nuget-default-source-list '(("RDI" . "lcardoso")))))

(use-package project-extra
  :demand t
  :bind
  ("C-M-g" . project-query-regexp)
  (:map project-prefix-map
        ("i" . project-info)
        ("q" . project-query-regexp)))

(use-package project-root-dir
  :demand t
  :after project
  :config

  (when (eq system-type 'gnu/linux)
    (dolist (path (list "/etc/"
                        (expand-file-name "~/.config/")
                        (expand-file-name "~/.local/")
                        (expand-file-name "~/Documents")
                        (expand-file-name "~/Documentos")))
      (when (file-directory-p path)
        (add-to-list 'project-root-directory-list path)))))

(use-package rdi
  :if rdi-p
  :demand t
  :after project-root-dir
  :config
  (let* ((onedrive (expand-file-name "~/OneDrive - Capgemini/Documents/"))
         (docs (expand-file-name "~/Documents/"))
         (doc-dir (if (string= (ignore-errors (file-truename onedrive))
                               (ignore-errors (file-truename docs)))
                      docs
                    (seq-find #'file-directory-p (list onedrive docs))))
         (dev-dir (seq-find #'file-directory-p (list "C:/Dev/" (expand-file-name "~/Dev/rdi/")))))

    (message "RDI Documents directory: %s, Development directory: %s" doc-dir dev-dir)

    (setopt np6-bugs-root-directory (file-name-concat doc-dir "bugs/"))
    (setopt np6-env-root-directory (file-name-concat doc-dir "env/"))
    (setopt np6-plugins-src-directory (file-name-concat dev-dir "NpSharpRoot/Plugins/"))
    (setopt np6-np61-src-directory (file-name-concat dev-dir "np61/"))

    (add-to-list 'project-root-up-directory-list np6-bugs-root-directory)
    (add-to-list 'project-root-up-directory-list np6-env-root-directory)

    (add-to-list 'project-root-directory-list (file-name-concat doc-dir "admin/"))
    (add-to-list 'project-root-directory-list (file-name-concat doc-dir "dev/"))))

(use-package recentf-extra
  :defer t
  :after recentf
  :bind
  (:map ctl-x-map
        ("C-r" . recentf-find-file))              ; original is find-file-read-only
  (:map ctl-x-4-map
        ("C-r" . recentf-find-file-other-window)) ; original is find-file-read-only-other-window
  (:map ctl-x-5-map
        ("C-r" . recentf-find-file-other-frame))) ; original is find-file-read-only-other-frame

(use-package resize-window
  :defer t
  :bind
  ("C-]" . enlarge-window+)
  ("C-}" . shrink-window+)
  ("C-M-]" . enlarge-window-horizontally+)
  ("C-M-}" . shrink-window-horizontally+))

(use-package system-information
  :demand t
  :after nerd-icons
  :config
  (setopt display-system-misc-info
          (list (list "RDI:"
                      rdi-p
                      (nerd-icons-faicon "nf-fa-burger"))
                (list "WSL:"
                      wsl-p
                      (nerd-icons-devicon "nf-dev-windows"))))

  ;; Ensure the display-system-info runs last to prevent its message from being overwritten by other
  ;; initialization messages
  (add-hook 'emacs-startup-hook 'display-system-info 100))

(use-package teamcity)

(use-package w32-extra
  :if system-windows-p
  :demand t
  :config
  ;; Root directories are added in the beginning
  (w32-add-unix-root-dir "c:/msys64/ucrt64")
  (w32-add-unix-root-dir "c:/msys64")
  (w32-add-unix-root-dir (expand-file-name "windows" user-emacs-directory))

  ;; Add external utilities to PATH and exec-path
  (dolist (path (list "C:/Program Files/Git/cmd/"
                      "C:/Program Files (x86)/Java/latest/jre-1.8/bin"
                      (expand-file-name "windows/omnisharp/" user-emacs-directory)))
    (w32-add-to-path path))

  ;; Required to enter password for git
  (setenv "SSH_ASKPASS" "c:/Program Files/Git/mingw64/bin/git-askpass.exe")

  ;; nodejs
  (when (file-exists-p "c:/Program Files/nodejs/nodevars.bat")
    (setq explicit-cmdproxy.exe-args '("/k \"\"C:\\Program Files\\nodejs\\nodevars.bat\"\"")))

  ;; Use bash shell when calling grep/ripgrep (xref) and global (gtags-mode), because it fixes the
  ;; annoying "^M" that can be displayed at end of lines.
  (with-eval-after-load "xref"
    (advice-add 'xref-matches-in-files :around 'with-bash-shell)
    (advice-add 'xref-matches-in-directory :around 'with-bash-shell))
  (with-eval-after-load "gtags-mode"
    (advice-add 'gtags-mode--exec-sync :around 'with-bash-shell)
    (advice-add 'gtags-mode--exec-async :around 'with-bash-shell))

  ;; map AltGr to Alt using AutoHotKey
  (if (executable-find "altgr2alt")
      (progn
        (message "Starting altgr2alt")
        (start-process "altgr2alt" (messages-buffer) "altgr2alt"))
    (message "Error: altgr2alt not found!")))

(use-package whitespace-cycle-style
  :after whitespace
  :demand t
  :config
  (setopt whitespace-cycle-styles
          (list `("Default" ,(append (eval (car (get 'whitespace-style 'standard-value)))
                                     '(page-delimiters)))
                '("Page delimiters" (face page-delimiters))))

  (defvar-keymap whitespace-cycle-style-repeat-map
    :doc "Keymap to repeat `whitespace-cycle-style'.  Used in `repeat-mode'."
    :repeat t
    "w" #'whitespace-cycle-style)

  :bind
  (:map whitespace-map
        ("w" . whitespace-cycle-style)))

(use-package wsl-extra
  :if wsl-p
  :demand t
  :config
  (let ((windows-bin-path (expand-file-name "windows/bin" user-emacs-directory)))
    (when (file-directory-p windows-bin-path)
      (add-to-list 'exec-path windows-bin-path)))

  ;; map AltGr to Alt using AutoHotKey
  (if (executable-find "altgr2alt.exe")
      (progn
        (message "Starting altgr2alt")
        (start-process "altgr2alt" (messages-buffer) "altgr2alt.exe"))
    (message "Error: altgr2alt not found!")))

(use-package xml-format
  :defer t
  :after nxml-mode
  :bind
  (:map nxml-mode-map
        ("C-c C-q" . xml-format)
        ("C-c C-M-x" . xml-remove-declaration)))

(use-package xml-where
  :defer t
  :after nxml-mode
  :hook
  (nxml-mode . xml-where-which-func-setup)

  :bind
  (:map nxml-mode-map
        ("C-c C-c" . xml-where-tree)))


;;;;;;;;;;;;;;;;;;
;; Finalization ;;
;;;;;;;;;;;;;;;;;;

(setopt gc-cons-threshold (car (get 'gc-cons-threshold 'standard-value)))

;;; init.el ends here
