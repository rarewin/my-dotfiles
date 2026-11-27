;;; init.el --- -*- lexical-binding: t -*-

(setq custom-file (expand-file-name ".cache/custom.el" user-emacs-directory))
(make-directory (file-name-directory custom-file) t)
(load custom-file t)

;; straight で読み込む外部パッケージの lexical-binding 指定がないため、該当警告のみ抑止
(setq warning-suppress-types '((files missing-lexbind-cookie)))
(setq warning-suppress-log-types '((files missing-lexbind-cookie)))

;; キーバインド
(global-unset-key (kbd "C-z"))
(global-set-key (kbd "<f5>") 'revert-buffer)   ; f5 - revert buffer
(global-set-key (kbd "<f11>") 'toggle-frame-fullscreen)        ; f11 - full screen
(global-set-key "\C-h" 'backward-delete-char)  ; C-h should be backspace!
(global-set-key "\C-j" nil)                    ; C-j
(global-set-key (kbd "M-x") 'counsel-M-x)
(global-set-key "\C-x\C-f" 'counsel-find-file)

;; straight
(defvar bootstrap-version)
(let ((bootstrap-file
       (expand-file-name "straight/repos/straight.el/bootstrap.el" user-emacs-directory))
      (bootstrap-version 6))
  (unless (file-exists-p bootstrap-file)
    (with-current-buffer
        (url-retrieve-synchronously
         "https://raw.githubusercontent.com/radian-software/straight.el/develop/install.el"
         'silent 'inhibit-cookies)
      (goto-char (point-max))
      (eval-print-last-sexp)))
  (load bootstrap-file nil 'nomessage))

(setq package-enable-at-startup nil)

(straight-use-package 'use-package)
(setq straight-use-package-by-default t)

(use-package eglot)
(add-to-list 'eglot-server-programs
	     '(python-mode . ("pyright-langserver" "--stdio")))
(use-package python-mode
  :ensure nil
  :hook
  (python-mode . eglot-ensure))

(use-package company
  :ensure t
  :init
  (global-company-mode)
  :config
  (setq company-idle-delay 0.2
        company-minimum-prefix-length 1
        company-tooltip-align-annotations t
        company-backends '(company-capf))
  :bind
  (:map company-active-map
	      ("C-n" . company-select-next)
	      ("C-p" . company-select-previous)
	      ("M-<" . company-select-first)
	      ("M->" . company-select-last)
	      ("C-h" . delete-backward-char)
	      )
  )

;; org-modeの設定
(use-package org
  :if (not (eq system-type 'windows-nt))
  :custom
  (org-agenda-files (list "~/Org"
                          "~/Org/journal"))
  (org-refile-targets '((org-agenda-files :maxlevel . 3)))
  (org-todo-keywords
   '((sequence "TODO(t)" "SOMEDAY(s)" "PENDING(p)" "WAITING(w)" "|" "DONE(d)" "GIVEUP(u)")))
  )

(use-package deft
  :after org-roam
  :bind
  ("C-c n d" . deft)
  :custom
  (deft-recursive t)
  (deft-use-filter-string-for-filename t)
  (deft-default-extension "org")
  (deft-directory org-roam-directory))

(use-package org-journal
  :after org
  :defer t
  :custom
  (org-journal-dir "~/Org/journal")
  (org-journal-date-format "%Y-%m-%d %A")
  (org-journal-time-format "%m/%d %R")
  (org-journal-carryover-items "TODO=\"TODO\"|TODO=\"PENDING\"|TODO=\"SOMEDAY\"|TODO=\"WAITING\"")
  (org-journal-file-format "%Y/%m/%Y%m%d.org")
  :bind
  ("C-c C-j" . org-journal-new-entry)
  ("C-c C-o" . org-journal-open-current-journal-file)
  )

(use-package org-roam
  :after org
  :custom
  (org-roam-directory (file-truename "~/Org/roam"))
  :bind (("C-c n l" . org-roam-buffer-toggle)
         ("C-c n f" . org-roam-node-find)
         ("C-c n g" . org-roam-graph)
         ("C-c n i" . org-roam-node-insert)
         ("C-c n c" . org-roam-capture)
         ;; Dailies
         ("C-c n j" . org-roam-dailies-capture-today))
  :config
  ;; If you're using a vertical completion framework, you might want a more informative completion interface
  (setq org-roam-node-display-template (concat "${title:*} " (propertize "${tags:10}" 'face 'org-tag)))
  (org-roam-db-autosync-mode)
  ;; If using org-roam-protocol
  ; (require 'org-roam-protocol)
  (org-roam-v2-ack t)
  (org-roam-db-update-method 'immediate)
  (org-roam-db-update-method 'immediate)
  (org-roam-db-location "~/.emacs.d/org-roam.db")
  (org-roam-directory "~/Org/org-roam/")
  (org-roam-index-file "~/Org/org-roam/index.org")
  :bind (:map org-roam-mode-map
              (("C-c n l" . org-roam-buffer-toggle)
               ("C-c n f" . org-roam-find-file)
               ("C-c n g" . org-roam-graph))
              :map org-mode-map
              (("C-c n i" . org-roam-insert))
              (("C-c n I" . org-roam-insert-immediate)))
  )

(use-package elscreen
  :config
  (setq elscreen-prefix-key (kbd "C-z"))
  :init
  (elscreen-start)
  )

(use-package counsel)
(use-package ddskk
  :commands skk-mode
  :init
  (setq default-input-method "japanese-skk")
  :config
  (prefer-coding-system 'utf-8)
  (require 'skk-autoloads)
  (setq skk-server-host "localhost")
  (setq skk-server-port 1178)
  (setq skk-search-prog-list
	'((skk-search-server skk-server-host skk-server-port)
	  (skk-search-jisyo-file skk-jisyo 0)))
  )

(use-package powerline)
(use-package moe-theme
  :config
  (moe-dark)
  (powerline-moe-theme)
  (set-face-foreground 'font-lock-comment-face "pink")
  :custom
  (moe-theme-select-color 'cyan)
  )

(use-package buttercup)

(use-package copilot
  :vc (:url "https://github.com/copilot-emacs/copilot.el"
       :rev :newest)
  :custom
  (copilot-indent-offset-warning-disable t)
  :hook (prog-mode . copilot-mode)
  :bind (:map copilot-completion-map
              ("<tab>" . copilot-accept-completion)))


;; バックアプファイルを無効
(setq make-backup-files nil)
(setq auto-save-default nil)

;; 表示設定
(menu-bar-mode 0)
(tool-bar-mode 0)

;; フォント
(set-face-attribute 'default nil :family "HackGen Console NF")
(set-fontset-font t 'unicode (font-spec :family "HackGen Console NF") nil 'prepend)
(set-fontset-font t 'japanese-jisx0208 (font-spec :family "HackGen Console NF") nil 'prepend)

;; GUIのときだけスクロールモードをoff設定に
(when (display-graphic-p)
  (scroll-bar-mode -1))

;; 括弧を表示.
(show-paren-mode 1)

;; 現在行のハイライト.
(global-hl-line-mode t)

;; 選択範囲のハイライト.
(transient-mark-mode t)

;; 折り返さない
(setq-default truncate-lines t)

;; make C-a lovely
(define-key global-map "\C-a"
#'(lambda (arg)
      (interactive "p")
      (if (looking-at "^")
	  (back-to-indentation)
	(beginning-of-line arg))))


(global-display-line-numbers-mode 1)

;; WSLでWindowsのclip.exeを使ってクリップボードにコピー
(defun wsl-copy (text &optional push)
  (let ((process-connection-type nil))
    (let ((proc (start-process "iconv -t utf16 | clip.exe" "*Messages*" "clip.exe")))
      (process-send-string proc text)
      (process-send-eof proc))))

; powershell経由でWindowsのクリップボードからペースト
(defun wsl-paste ()
  (let ((coding-system-for-read 'utf-8))
    (shell-command-to-string "powershell.exe -Command 'Get-Clipboard'")))

(setq interprogram-cut-function 'wsl-copy)
; (setq interprogram-paste-function 'wsl-paste) ; 遅いので無効

(server-start)
(custom-set-variables
 ;; custom-set-variables was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(package-vc-selected-packages
   '((copilot :url "https://github.com/copilot-emacs/copilot.el"))))
(custom-set-faces
 ;; custom-set-faces was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 )
