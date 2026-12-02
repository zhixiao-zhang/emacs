;; -*- lexical-binding: t; -*-
(load (expand-file-name "lisp/zz-core" user-emacs-directory))
(when (eq system-type 'windows-nt)
  (load (expand-file-name "lisp/windows.el" user-emacs-directory)))
(require 'zz-ui)

(setq backup-directory-alist `((".*" . ,temporary-file-directory))
      auto-save-file-name-transforms `((".*" ,temporary-file-directory t)))

(setq-default indent-tabs-mode nil
              tab-width 2)

(global-auto-revert-mode t)
(electric-pair-mode t)

;; TRAMP: avoid freezes
(with-eval-after-load 'tramp
  (setq tramp-verbose 1
        tramp-connection-timeout 10
        tramp-completion-reread-directory-timeout nil
        remote-file-name-inhibit-cache 60
        remote-file-name-inhibit-auto-save-visited t
        tramp-auto-save-directory temporary-file-directory)
  ;; Skip VC probing for remote files (a common source of freezes)
  (setq vc-ignore-dir-regexp
        (format "%s\\|%s" vc-ignore-dir-regexp tramp-file-name-regexp)))
;; Do not auto-revert remote buffers (avoids periodic remote polling)
(setq auto-revert-remote-files nil)
;; Do not auto-start eglot in remote buffers
(with-eval-after-load 'eglot
  (define-advice eglot-ensure (:before-while () skip-remote)
    (not (file-remote-p default-directory))))

;; TRAMP-RPC: use /rpc:user@host:/path (needs Emacs 30+, TRAMP >= 2.8.1.4)
(use-package msgpack)
(use-package tramp-rpc
  :after tramp
  :vc (:url "https://github.com/ArthurHeymans/emacs-tramp-rpc"
       :rev :newest
       :lisp-dir "lisp")
  :custom
  ;; A :vc install is a git checkout, which otherwise never fetches the server
  ;; binary on its own; use the verified release binary instead.
  (tramp-rpc-deploy-git-build-policy 'release))

;; User-defined Keybindings
(defun open-init-file()
	(interactive)
	(find-file "~/.emacs.d/init.el"))

(defun my-delete-space-to-next-char ()
  "Delete all spaces and tabs at point until a non-whitespace character is found."
  (interactive)
  (while (looking-at "\\s-")
    (delete-char 1)))

(defun open-reading-list ()
  "Open my reading list file"
  (interactive)
  (find-file "~/Documents/academic/reading-list.org"))

(global-set-key (kbd "C-c i") 'open-init-file)
(global-set-key (kbd "C-c d") 'my-delete-space-to-next-char)
(global-set-key (kbd "C-c h") 'windmove-left)
(global-set-key (kbd "C-c n") 'windmove-down)
(global-set-key (kbd "C-c p") 'windmove-up)
(global-set-key (kbd "C-c l") 'windmove-right)
(global-set-key (kbd "C-c C-r") 'open-reading-list)

(use-package expand-region
  :defer t
  :bind (("C-=" . er/expand-region)
         ("M-=" . er/mark-inside-pairs)
         ("C-M-=" . er/mark-inside-quotes)))

(use-package orderless
  :init
  (setq completion-styles '(orderless basic)
        completion-category-overrides '((file (styles partial-completion)))
        completion-pcm-leading-wildcard t))

(use-package vertico
  :hook (after-init . vertico-mode))

(add-hook 'rfn-eshadow-update-overlay-hook #'vertico-directory-tidy)

;; While typing /ssh:host:/path in the minibuffer, vertico re-completes on every
;; keystroke and marginalia calls file-attributes on each candidate; both trigger
;; synchronous TRAMP network access.
(with-eval-after-load 'tramp
  (setq tramp-completion-use-auth-sources nil
        tramp-completion-use-cache t))
(with-eval-after-load 'marginalia
  (define-advice marginalia-annotate-file (:before-while (cand) skip-remote)
    (not (or (file-remote-p default-directory)
             (file-remote-p (substitute-in-file-name cand))))))
(with-eval-after-load 'orderless
  ;; Use basic for remote path completion so orderless/partial-completion
  ;; does not expand wildcards by listing remote directories
  (setq completion-category-overrides
        '((file (styles basic partial-completion)))))

(use-package eglot
  :ensure nil
  :defer t
  :hook ((c-ts-mode c++-ts-mode python-ts-mode rust-ts-mode) . eglot-ensure)
  :bind (("C-c m" . eglot-format)
         ("C-c r" . eglot-rename))
  :config
  (add-to-list 'eglot-server-programs '(python-ts-mode . ("pyright-langserver" "--stdio")))
  (add-to-list 'eglot-server-programs '(rust-ts-mode . ("rust-analyzer" :initializationOptions
                                                        ( :procMacro (:enable t)
                                                          :cargo ( :buildscript (:enable t)
                                                                   :features "all")))))

  (with-eval-after-load 'eglot
    (let ((clangd-args '("clangd"
                         "--background-index"
                         "--clang-tidy"
                         "--clang-tidy-checks=performance-*,bugprone-*"
                         "--all-scopes-completion"
                         "--completion-style=detailed"
                         "--header-insertion=iwyu"
                         "--pch-storage=disk")))
      (dolist (mode '(c-ts-mode c++-ts-mode))
        (add-to-list 'eglot-server-programs (cons mode clangd-args))))))

(use-package corfu
  :defer t
  :hook (after-init . global-corfu-mode)
  :init (setq corfu-auto t
              corfu-cycle t
              corfu-quit-no-match 'separator
              corfu-preselect 'prompt)
  :config (add-hook 'eshell-mode (lambda ()
                                   (setq-local corfu-auto nil)))
  :bind (:map corfu-map
              ([tab] . corfu-next)
              ([backtab] . corfu-previous)
              ([return] . corfu-send)
              ([escape] . corfu-quit)))

(use-package auctex
  :if (and (display-graphic-p)
           (executable-find "xetex"))
  :defer t
  :init
  (setq-default TeX-engine 'xetex)
  (setq TeX-check-TeX nil
        TeX-parse-self t
        TeX-source-correlate-method 'synctex
        TeX-source-correlate-mode t
        TeX-view-program-list '(("Skim" "open -a Skim.app %o"))))

;; Load the PDF viewer on demand; use the MSYS2 rendering server on Windows.
(use-package pdf-tools
  :defer t
  :init
  (when (eq system-type 'windows-nt)
    (setq pdf-info-epdfinfo-program "C:/msys64/ucrt64/bin/epdfinfo.exe"))
  (pdf-loader-install)
  :config
  (setq-default pdf-view-display-size 'fit-width))

;; Keep the paper on the left and its TeX source on the right.
(setq pdf-sync-forward-display-action
      '((display-buffer-in-direction)
        (direction . leftmost)
        (window-width . 0.5))
      pdf-sync-backward-display-action
      '((display-buffer-in-direction)
        (direction . rightmost)
        (window-width . 0.5)))

;; Use PDF Tools for AUCTeX viewing and bidirectional SyncTeX navigation.
(setq TeX-source-correlate-method 'synctex)
(autoload 'pdf-sync-forward-search "pdf-sync" nil t)
(add-hook 'TeX-mode-hook #'TeX-source-correlate-mode)
(add-hook 'pdf-view-mode-hook #'pdf-sync-minor-mode)
(with-eval-after-load 'tex
  (setf (alist-get 'output-pdf TeX-view-program-selection) '("PDF Tools")))

;; Use the project's Makefile from AUCTeX's command menu.
(with-eval-after-load 'tex
  (defun my/auctex-run-make (name command file)
    "Run Make quietly, keeping its full output available with C-c C-l."
    (let* ((TeX-show-compilation nil)
           (process (TeX-run-command name command file)))
      (setq TeX-sentinel-function
            (lambda (process name)
              (if (and (eq (process-status process) 'exit)
                       (zerop (process-exit-status process)))
                  (message "%s: succeeded (C-c C-l for output)." name)
                (message "%s: failed (status %s); C-c C-l for output."
                         name (process-exit-status process)))))
      process))
  (add-to-list 'TeX-command-list
               '("Make" "make" my/auctex-run-make nil t
                 :help "Build the master document using Makefile"))
  (defun my/auctex-default-to-make ()
    "Prefer Make for LaTeX files in a project with a Makefile."
    (when (locate-dominating-file default-directory "Makefile")
      (setq-local TeX-command-default "Make")))
  (add-hook 'LaTeX-mode-hook #'my/auctex-default-to-make))

;; Show an 80-column guide in AUCTeX and built-in TeX modes.
(defun my/tex-column-guide ()
  "Display a vertical guide at column 80 in TeX buffers."
  (setq-local display-fill-column-indicator-column 80)
  (display-fill-column-indicator-mode 1))
(add-hook 'TeX-mode-hook #'my/tex-column-guide)
(add-hook 'tex-mode-hook #'my/tex-column-guide)

;; English spelling checks for both AUCTeX and built-in LaTeX mode.
(require 'zz-spelling)

(use-package flymake
  :ensure nil
  :init (define-fringe-bitmap 'flymake-fringe-indicator
          (vector #b00000000
                  #b00000000
                  #b00000000
                  #b00000000
                  #b00000000
                  #b00000000
                  #b00011100
                  #b00111110
                  #b00111110
                  #b00111110
                  #b00011100
                  #b00000000
                  #b00000000
                  #b00000000
                  #b00000000
                  #b00000000
                  #b00000000))
  :config (setq flymake-indicator-type 'fringes
                flymake-note-bitmap '(flymake-fringe-indicator compilation-info)
                flymake-warning-bitmap '(flymake-fringe-indicator compilation-warning)
                flymake-error-bitmap '(flymake-fringe-indicator compilation-error)))

(use-package eldoc
  :ensure nil
  :config (setq eldoc-echo-area-display-truncation-message nil
                eldoc-echo-area-use-multiline-p nil
                eldoc-echo-area-prefer-doc-buffer 'maybe))

(use-package marginalia
  :hook (after-init . marginalia-mode))

(use-package magit
  :defer t)

(defun kill-buffers-matching-glob (pattern)
  "Kill all buffers whose file names match the given glob PATTERN.
Example: *.ll"
  (interactive "sGlob pattern (e.g., *.ll): ")
  (let* ((regexp (wildcard-to-regexp pattern))
         (buffers (cl-remove-if-not
                   (lambda (buf)
                     (let ((fname (buffer-file-name buf)))
                       (and fname (string-match-p regexp fname))))
                   (buffer-list))))
    (if buffers
        (progn
          (dolist (buf buffers)
            (kill-buffer buf))
          (message "Killed %d buffers matching: %s" (length buffers) pattern))
      (message "No buffers matched: %s" pattern))))

(setq delete-by-moving-to-trash t
      dired-dwim-target t)

(setq isearch-lazy-count t
      lazy-count-prefix-format "(%s/%s) "
      lazy-count-suffix-format nil)

(use-package ghostel
  :ensure t
  :bind (("C-c t" . ghostel))
  :custom
  (ghostel-shell (if (eq system-type 'windows-nt)
                     "powershell.exe"
                   ghostel-shell)))
