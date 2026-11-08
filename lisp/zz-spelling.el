;;; zz-spelling.el --- LaTeX spell checking -*- lexical-binding: t; -*-

(require 'ispell)
(require 'flyspell)
(require 'flymake)

;; The native MSYS2 build finds its dictionaries relative to its executable.
(let ((hunspell
       (or (and (eq system-type 'windows-nt)
                (file-executable-p "C:/msys64/ucrt64/bin/hunspell.exe")
                "C:/msys64/ucrt64/bin/hunspell.exe")
           (executable-find "hunspell"))))
  (cond
   (hunspell
    (setq ispell-program-name hunspell
          ispell-dictionary "en_US"))
   ((executable-find "aspell")
    (setq ispell-program-name (executable-find "aspell")
          ispell-dictionary "english"))))

;; Keep accepted technical terms across Emacs sessions.
(setq ispell-personal-dictionary
      (expand-file-name "dict/personal" user-emacs-directory))

(defun my/latex-spelling-word-p ()
  "Skip reference keys and, in AUCTeX, math when checking prose."
  (and (tex-mode-flyspell-verify)
       (not (and (fboundp 'texmathp) (texmathp)))))

(defun my/flymake-spelling (report-fn &rest _args)
  "Report TeX-aware spelling diagnostics to Flymake using REPORT-FN.
Reuse Flyspell's parsing and personal dictionary support, but let
Flymake own the highlights and diagnostic navigation."
  (let ((source (current-buffer))
        (flyspell-issue-message-flag nil)
        (flyspell-word-cache-word nil)
        diagnostics)
    (let ((flyspell-incorrect-hook
           (list (lambda (beg end _suggestions)
                   (push (flymake-make-diagnostic
                          source beg end :warning
                          (format "Spelling: %s (M-$ to correct)"
                                  (buffer-substring-no-properties beg end)))
                         diagnostics)
                   ;; Suppress Flyspell overlays: Flymake displays the result.
                   t))))
      (save-excursion
        (save-restriction
          (widen)
          (flyspell-buffer))))
    (funcall report-fn (nreverse diagnostics))))

(defun my/spelling-show-diagnostics ()
  "Refresh checks and show the buffer's spelling diagnostics."
  (interactive)
  (flymake-start)
  (flymake-show-buffer-diagnostics))

(defun my/latex-spelling-setup ()
  "Enable English spelling checks with TeX-aware parsing."
  ;; AUCTeX registers chktex automatically.  Use only spelling in LaTeX.
  ;; Reset Flymake as well so reloading clears any old syntax diagnostics.
  (when flymake-mode (flymake-mode -1))
  (setq-local flymake-diagnostic-functions nil)
  (when (executable-find ispell-program-name)
    (setq-local ispell-parser 'tex)
    ;; Disable the old display when reloading this configuration.
    (when flyspell-mode (flyspell-mode -1))
    (setq-local flyspell-generic-check-word-predicate
                #'my/latex-spelling-word-p)
    (setq-local flymake-diagnostic-functions '(my/flymake-spelling))
    (setq-local flymake-no-changes-timeout 1.0)
    (flymake-mode 1)
    ;; M-$ still offers Ispell corrections and personal-dictionary entries.
    (local-set-key (kbd "C-c s") #'my/spelling-show-diagnostics)
    (local-set-key (kbd "M-n") #'flymake-goto-next-error)
    (local-set-key (kbd "M-p") #'flymake-goto-prev-error)))

(add-hook 'LaTeX-mode-hook #'my/latex-spelling-setup)
(add-hook 'latex-mode-hook #'my/latex-spelling-setup)

(provide 'zz-spelling)
;;; zz-spelling.el ends here
