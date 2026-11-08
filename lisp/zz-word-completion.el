;;; zz-word-completion.el --- Indexed in-memory dictionary -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'ispell)

(defvar my/word-completion-file
  (expand-file-name "dict/words" user-emacs-directory)
  "Plain lowercase ASCII word list used for completion.")
(defvar my/word-completion--words nil)
(defvar my/word-completion--file nil)

(defun my/word-completion-reload ()
  "Load and index the dictionary again after editing the word list."
  (interactive)
  (let ((words (with-temp-buffer
                 (insert-file-contents my/word-completion-file)
                 (split-string (buffer-string) "[\r\n]+" t))))
    (unless (cl-every (lambda (word)
                       (let ((case-fold-search nil))
                         (string-match-p "\\`[a-z]+\\'" word)))
                     words)
      (error "Dictionary must contain lowercase ASCII words"))
    (setq my/word-completion--words
          (vconcat (delete-dups (sort words #'string<)))
          my/word-completion--file (expand-file-name my/word-completion-file))))

(defun my/word-completion--lower-bound (key)
  "Return the first index whose word is not less than KEY."
  (let ((lo 0) (hi (length my/word-completion--words)))
    (while (< lo hi)
      (let ((mid (/ (+ lo hi) 2)))
        (if (string< (aref my/word-completion--words mid) key)
            (setq lo (1+ mid))
          (setq hi mid))))
    lo))

(defun my/word-completion-prefix (prefix)
  "Return words matching PREFIX using two binary searches."
  (unless (equal my/word-completion--file
                 (expand-file-name my/word-completion-file))
    (my/word-completion-reload))
  (let* ((prefix (downcase prefix))
         (start (my/word-completion--lower-bound prefix))
         ;; All dictionary characters are a-z, so { bounds this prefix.
         (end (my/word-completion--lower-bound (concat prefix "{")))
         result)
    (while (> end start)
      (setq end (1- end))
      (push (aref my/word-completion--words end) result))
    result))

(defun my/word-completion--lookup (orig word &optional dictionary)
  "Use the index for plain prefixes in our dictionary; otherwise call ORIG."
  (let ((dictionary (or dictionary ispell-complete-word-dict
                        ispell-alternate-dictionary)))
    (if (and dictionary
             (equal (expand-file-name dictionary)
                    (expand-file-name my/word-completion-file))
             (string-match-p "\\`[a-zA-Z]+\\'" word))
        (my/word-completion-prefix word)
      (funcall orig word dictionary))))

;; Build once at startup, rather than blocking the first typed completion.
(my/word-completion-reload)
(advice-add 'ispell-lookup-words :around #'my/word-completion--lookup)

(provide 'zz-word-completion)
;;; zz-word-completion.el ends here
