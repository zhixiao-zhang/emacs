;;; windows.el --- Windows-specific Emacs settings -*- lexical-binding: t; -*-

;;; Commentary:
;; Put this file somewhere in your Emacs config directory, then load it from
;; init.el with:
;;
;;   (when (eq system-type 'windows-nt)
;;     (load (expand-file-name "windows.el" user-emacs-directory)))
;;
;; This file makes Emacs prefer GNU/Unix tools from Git for Windows or MSYS2,
;; avoiding Windows built-in commands such as C:/Windows/System32/find.exe.

;;; Code:

(require 'cl-lib)

(when (eq system-type 'windows-nt)
  ;; Candidate Unix tool directories, ordered by preference.
  ;; Git for Windows is usually enough for project.el, grep, find, xargs, etc.
  (defvar my/windows-unix-tool-dirs
    '("C:/Program Files/Git/usr/bin"
      "C:/Program Files/Git/mingw64/bin"
      "C:/msys64/usr/bin"
      "C:/msys64/mingw64/bin")
    "Unix-like tool directories to add to `exec-path' on Windows.")

  (defun my/windows-directory-exists-p (dir)
    "Return non-nil if DIR exists as a directory."
    (and dir (file-directory-p dir)))

  (defun my/windows-prepend-existing-dirs-to-exec-path (dirs)
    "Prepend existing DIRS to `exec-path' and process PATH."
    (dolist (dir (reverse dirs))
      (when (my/windows-directory-exists-p dir)
        (add-to-list 'exec-path dir)
        (setenv "PATH" (concat dir path-separator (getenv "PATH"))))))

  (my/windows-prepend-existing-dirs-to-exec-path my/windows-unix-tool-dirs)

  ;; Force Emacs to use GNU find instead of Windows find.exe.
  ;; This fixes failures in commands such as `project-find-file' / C-x p f.
  (let ((gnu-find (or (executable-find "gfind")
                      (cl-find-if #'file-executable-p
                                  '("C:/Program Files/Git/usr/bin/find.exe"
                                    "C:/msys64/usr/bin/find.exe"))
                      (executable-find "find"))))
    (when gnu-find
      ;; grep.el inserts this name into shell commands without quoting it.
      ;; Keep the selected GNU tool first on PATH, and use its basename.
      (my/windows-prepend-existing-dirs-to-exec-path
       (list (file-name-directory gnu-find)))
      (setq find-program (file-name-nondirectory gnu-find))))

  ;; Prefer GNU grep if available.
  (when-let* ((grep (executable-find "grep")))
    (setq grep-program (file-name-nondirectory grep)))

  ;; Discard commands containing old absolute paths when reloading this file.
  (with-eval-after-load 'grep
    (setq grep-command nil
          grep-template nil
          grep-find-command nil
          grep-find-template nil
          grep-host-defaults-alist nil))

  ;; Helpful diagnostics. Run `M-x my/windows-check-unix-tools' after loading.
  (defun my/windows-check-unix-tools ()
    "Show which external tools Emacs is using on Windows."
    (interactive)
    (message "find-program=%s | find=%s | grep=%s | xargs=%s | git=%s"
             find-program
             (executable-find "find")
             (executable-find "grep")
             (executable-find "xargs")
             (executable-find "git"))))

;; Keep Ispell/Corfu completion, but index the word list in memory.
(when (eq system-type 'windows-nt)
  (with-eval-after-load 'ispell
    (setq ispell-alternate-dictionary
          (expand-file-name "dict/words" user-emacs-directory)
          ispell-look-command (executable-find "look")
          ispell-grep-command (or (executable-find "grep") "grep")))
  (load (expand-file-name "lisp/zz-word-completion.el" user-emacs-directory)))

;; Git/MSYS GPG expects /d/... paths rather than native d:/... paths.
(when (eq system-type 'windows-nt)
  (require 'epg))

(when (eq system-type 'windows-nt)
  (defun my/windows-gpg-path (path)
    "Convert a drive-qualified PATH for Git/MSYS GPG."
    (if (and (stringp path)
             (string-match "\\`\\([a-zA-Z]\\):[/\\\\]" path))
        (concat "/" (downcase (match-string 1 path)) "/"
                (subst-char-in-string 92 ?/ (substring path 3)))
      path))

  (with-eval-after-load 'epg
    (defun my/windows-epg-msys-paths (orig context args)
      "Translate paths only when CONTEXT uses Git/MSYS GPG."
      (if (not (string-match-p "/usr/bin/gpg\\.exe\\'"
                               (subst-char-in-string
                                92 ?/ (epg-context-program context))))
          (funcall orig context args)
        (let ((home (epg-context-home-directory context))
              (output (epg-context-output-file context)))
          (unwind-protect
              (progn
                (setf (epg-context-home-directory context)
                      (my/windows-gpg-path home)
                      (epg-context-output-file context)
                      (my/windows-gpg-path output))
                (funcall orig context (mapcar #'my/windows-gpg-path args)))
            (setf (epg-context-home-directory context) home
                  (epg-context-output-file context) output)))))
    (advice-add 'epg--start :around #'my/windows-epg-msys-paths)))

(when (eq system-type 'windows-nt)
  ;; Prefer MSYS2's ssh (install with `pacman -S openssh'; it reads keys from
  ;; C:/msys64/home/<user>/.ssh, not $HOME); fall back to Windows OpenSSH.
  (let ((msys-ssh-dir "C:/msys64/usr/bin"))
    (if (file-exists-p (expand-file-name "ssh.exe" msys-ssh-dir))
        (progn
          ;; Move (not just add) it to the front, ahead of Git's usr/bin.
          (setq exec-path (cons msys-ssh-dir (delete msys-ssh-dir exec-path)))
          (setenv "PATH" (concat (replace-regexp-in-string "/" "\\\\" msys-ssh-dir)
                                 ";" (getenv "PATH"))))
      (setenv "PATH" (concat "C:/Windows/System32/OpenSSH;" (getenv "PATH")))))

  ;; GNU tar (MSYS) reads "c:/..." as host "c" ("Cannot connect to C:");
  ;; this broke tramp-rpc's server download.  Never treat a colon as remote.
  (setenv "TAR_OPTIONS" "--force-local")

  ;; TRAMP: scp/pscp methods tend to hang on Windows.
  (setq tramp-default-method "ssh")

  ;; No usable ControlMaster on Windows: Win32-OpenSSH has none, and MSYS/Git
  ;; ssh cannot pass fds over AF_UNIX ("failed to receive fd 0 from client").
  ;; Like VS Code's remote.SSH.useLocalServer, carry everything over the one
  ;; long-lived tramp-rpc ssh connection instead: no master socket, and PTYs
  ;; (vterm, shell) go through RPC rather than a separate `ssh -t'.
  (setq tramp-use-connection-share nil
        tramp-rpc-use-controlmaster nil
        tramp-rpc-use-direct-ssh-pty nil)

  ;; tramp-rpc bug on Windows clients: `tramp-rpc-deploy--transfer-binary'
  ;; builds the remote staging path with `expand-file-name', which prefixes
  ;; the local drive ("d:/home/...").  The copy still lands in the right place,
  ;; but the remote activation script then fails with "ERR:empty".  Strip the
  ;; drive from the remote path it is given.
  (with-eval-after-load 'tramp-rpc-deploy
    (define-advice tramp-rpc-deploy--activation-command
        (:filter-args (args) strip-windows-drive)
      (cons (replace-regexp-in-string "\\`[A-Za-z]:" "" (car args))
            (cdr args))))

  (with-eval-after-load 'tramp
    ;; Emacs on Windows has no pty, so ssh does not allocate a remote terminal
    ;; and TRAMP hangs waiting for a shell prompt.  -tt forces a remote pty.
    (let ((cell (assq 'tramp-login-args (cdr (assoc "ssh" tramp-methods)))))
      (unless (member '("-tt") (cadr cell))
        (setcar (cdr cell) (cons '("-tt") (cadr cell)))))))

(provide 'windows)
;;; windows.el ends here
