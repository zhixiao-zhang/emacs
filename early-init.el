;; -*- lexical-binding: t; -*-
;; 把 Emacs 自己的临时文件（custom-file、备份、自动保存等）收进配置目录，
;; 免得系统 Temp 目录写入被拒时拖垮启动。
(setq temporary-file-directory (expand-file-name "tmp/" user-emacs-directory))
(make-directory temporary-file-directory t)
(setq small-temporary-file-directory temporary-file-directory)

(setq window-resize-pixelwise t
      inhibit-startup-screen t
      inhibit-startup-echo-area-message user-login-name
      frame-inhibit-implied-resize t
      frame-resize-pixelwise t
      use-dialog-box nil
      default-frame-alist '((width . 170)
                            (height . 60)
                            (horizontal-scroll-bar . nil)
			                      (vertical-scroll-bar . nil)
			                      (ns-transparent-titlebar t)))
(setopt menu-bar-mode nil
        scroll-bar-mode nil
        tool-bar-mode nil
        tooltip-mode nil)
