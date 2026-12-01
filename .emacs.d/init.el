;;; init.el --- Unified Emacs configuration for Linux, WSL, and Windows -*- lexical-binding: t; -*-

;; Custom 設定を .cache/custom.el に分離（init.el の自動書き換えを防止）
(setq custom-file (expand-file-name ".cache/custom.el" user-emacs-directory))
(unless (file-directory-p (file-name-directory custom-file))
  (make-directory (file-name-directory custom-file) t))
(when (file-exists-p custom-file)
  (load custom-file t))

;; 外部パッケージ読み込み時の lexical-binding 警告を抑止
(setq warning-suppress-types '((files missing-lexbind-cookie)))
(setq warning-suppress-log-types '((files missing-lexbind-cookie)))

;; ============================================================================
;; 1. 環境・OS判別
;; ============================================================================
(defconst my/is-windows (eq system-type 'windows-nt))
(defconst my/is-mac     (eq system-type 'darwin))
(defconst my/is-linux   (eq system-type 'gnu/linux))
(defconst my/is-wsl
  (and my/is-linux
       (or (getenv "WSL_DISTRO_NAME")
           (file-exists-p "/proc/sys/fs/binfmt_misc/WSLInterop"))))

;; ============================================================================
;; 2. パッケージ管理 (package.el + 標準 use-package)
;; ============================================================================
(require 'package)
(require 'cl-lib)

(setq package-archives
      '(("gnu"          . "https://elpa.gnu.org/packages/")
        ("nongnu"       . "https://elpa.nongnu.org/nongnu/")
        ("melpa"        . "https://melpa.org/packages/")
        ("melpa-stable" . "https://stable.melpa.org/packages/")))
(package-initialize)

(eval-when-compile
  (require 'use-package))
(require 'bind-key nil t)
(setq use-package-always-ensure t)

;; 初回起動時などアーカイブ情報が空の場合は更新する（失敗しても起動を止めない）
(unless package-archive-contents
  (condition-case err
      (package-refresh-contents)
    (error
     (message "Failed to refresh package archives: %s" (error-message-string err)))))

;; ============================================================================
;; 3. 基本設定・文字コード・表示設定
;; ============================================================================
(set-language-environment "Japanese")
(prefer-coding-system 'utf-8)

;; バックアップ・オートセーブファイルを無効化
(setq make-backup-files nil)
(setq auto-save-default nil)

;; メニューバー・ツールバー・スクロールバー設定
(menu-bar-mode 0)
(when (fboundp 'tool-bar-mode)
  (tool-bar-mode 0))
(when (display-graphic-p)
  (when (fboundp 'scroll-bar-mode)
    (scroll-bar-mode -1))
  ;; ウィンドウ透明度
  (set-frame-parameter nil 'alpha 90))

;; GUI 環境向けのフォント設定
(when (display-graphic-p)
  (let ((font "HackGen Console NF"))
    (if (find-font (font-spec :name font))
        (progn
          (set-face-attribute 'default nil :family font :height 90)
          (set-fontset-font t 'japanese-jisx0208 (font-spec :family font) nil 'prepend))
      (when my/is-windows
        (let ((font-candidates '("Source Code Pro" "Ricty Diminished Discord" "Consolas")))
          (cl-loop for f in font-candidates
                   when (find-font (font-spec :name f))
                   do (progn
                        (set-face-attribute 'default nil :family f :height 90)
                        (cl-return))))))))

;; 絵文字・記号フォントは環境ごとに利用可能なものを優先
(let ((emoji-font
       (cl-loop for candidate in
                (cond
                 (my/is-windows '("Segoe UI Emoji"))
                 (my/is-mac '("Apple Color Emoji"))
                 (my/is-linux '("Noto Color Emoji" "Noto Emoji" "Symbola")))
                when (find-font (font-spec :name candidate))
                return candidate)))
  (when emoji-font
    (dolist (range '((#x1F000 . #x1FAFF)
                     (#x1F1E6 . #x1F1FF)
                     (#x2600 . #x27BF)))
      (set-fontset-font t range
                        (font-spec :family emoji-font)
                        nil 'prepend))))

;; 行番号・括弧・現在行・選択範囲ハイライト
(global-display-line-numbers-mode 1)
(show-paren-mode 1)
(global-hl-line-mode t)
(transient-mark-mode t)

;; Git管理下のファイルだけ、自動でディスク変更を再読み込み
(require 'vc)
(require 'vc-git)
(defun my/enable-auto-revert-for-git ()
  "Git管理下のカレントバッファだけ auto-revert-mode を有効化する."
  (when-let* ((file buffer-file-name)
              (backend (vc-backend file))
              (state (vc-state file)))
    (when (and (eq backend 'Git)
               (not (memq state '(unregistered ignored unknown))))
      (setq-local auto-revert-verbose nil)
      (auto-revert-mode 1))))
(add-hook 'find-file-hook #'my/enable-auto-revert-for-git)

;; 行末の折り返しを無効化
(setq-default truncate-lines t)
(setq-default truncate-partial-width-windows t)

;; タブ幅・インデント基本設定
(setq-default tab-width 8)
(setq-default indent-tabs-mode t)

;; 不要な空白・タブの可視化
(setq-default show-trailing-whitespace t)
(setq-default whitespace-style
              '(face
                tabs
                trailing
                space-before-tab
                newline
                empty
                space-after-tab))
(setq-default whitespace-line-column 160)
(global-whitespace-mode 1)

;; ============================================================================
;; 4. グローバルキーバインド・ユーティリティ関数
;; ============================================================================
(global-unset-key (kbd "C-z"))
(global-set-key (kbd "<f5>") 'revert-buffer)
(global-set-key (kbd "<f11>") 'toggle-frame-fullscreen)
(global-set-key "\C-h" 'backward-delete-char)
(global-set-key "\C-j" nil)

;; C-a で「行頭」と「インデント先頭」をトグル
(define-key global-map "\C-a"
  #'(lambda (arg)
      (interactive "p")
      (if (looking-at "^")
          (back-to-indentation)
        (beginning-of-line arg))))

;; タブ幅変更関数
(defun set-aurora-tab-width (num &optional local redraw)
  "タブ幅をセットします。
LOCAL が non-nil の場合はカレントバッファのみ、REDRAW が non-nil の場合は再描画します。"
  (interactive "nTab Width: ")
  (when local
    (make-local-variable 'tab-width)
    (make-local-variable 'tab-stop-list))
  (setq tab-width num)
  (setq c-basic-offset num)
  (setq tab-stop-list ())
  (while (<= num 256)
    (setq tab-stop-list `(,@tab-stop-list ,num))
    (setq num (+ num tab-width)))
  (when redraw (redraw-display))
  tab-width)

(define-key global-map "\C-c\C-t" 'set-aurora-tab-width)

;; ============================================================================
;; 5. クリップボード連携（WSL / Linux / Windows 自動判別）
;; ============================================================================
(cond
 ;; WSL 環境: clip.exe / powershell.exe で Windows 側クリップボードと連携
 ((and my/is-wsl (executable-find "clip.exe"))
  (defun my/wsl-copy (text &optional _push)
    "Copy TEXT to Windows clipboard via clip.exe in WSL."
    (let ((process-connection-type nil)
          (coding-system-for-write 'utf-16le-with-signature))
      (let ((proc (start-process "wsl-clip" nil "clip.exe")))
        (process-send-string proc text)
        (process-send-eof proc))))

  (defun my/wsl-paste ()
    "Paste text from Windows clipboard via powershell.exe in WSL."
    (interactive)
    (when (executable-find "powershell.exe")
      (let* ((coding-system-for-read 'utf-8-dos)
             (clip (shell-command-to-string
                    "powershell.exe -NoProfile -Command \"[Console]::OutputEncoding = [System.Text.Encoding]::UTF8; Get-Clipboard\"")))
        (setq clip (replace-regexp-in-string "\r" "" clip))
        (when (string-suffix-p "\n" clip)
          (setq clip (substring clip 0 -1)))
        (if (called-interactively-p 'any)
            (insert clip)
          clip))))

  ;; ターミナル起動時のみ interprogram-cut-function を clip.exe に向ける
  (unless (display-graphic-p)
    (setq interprogram-cut-function #'my/wsl-copy)))

 ;; Linux ネイティブ環境（ターミナル起動時）: xclip / xsel / wl-copy があれば xclip-mode を利用
 ((and my/is-linux
       (not (display-graphic-p))
       (or (executable-find "xclip")
           (executable-find "xsel")
           (executable-find "wl-copy")))
  (use-package xclip
    :config
    (xclip-mode 1))))

;; ============================================================================
;; 6. テーマ・UI・画面分割 (moe-theme, powerline, elscreen, git-gutter+)
;; ============================================================================
(use-package powerline
  :config
  (use-package moe-theme
    :config
    (setq moe-theme-modeline-color 'cyan)
    (moe-dark)
    (powerline-moe-theme)
    (set-face-foreground 'font-lock-comment-face "pink")))

(use-package elscreen
  :init
  (setq elscreen-prefix-key (kbd "C-z"))
  :config
  (elscreen-start))

(use-package git-gutter
  :config
  (global-git-gutter-mode 1))

;; ============================================================================
;; 7. 入力支援・補完 (counsel, company, yasnippet, ddskk)
;; ============================================================================
(use-package counsel
  :defer t
  :bind
  (("M-x"     . counsel-M-x)
   ("C-x C-f" . counsel-find-file)))

(use-package company
  :config
  (global-company-mode 1)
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
   :map company-search-map
        ("C-n" . company-select-next)
        ("C-p" . company-select-previous)))

(use-package yasnippet
  :config
  (yas-global-mode 1))

(use-package ddskk
  :defer t
  :commands (skk-mode)
  :init
  (setq default-input-method "japanese-skk")
  :config
  (setq skk-server-host "localhost"
        skk-server-port 1178))

(use-package buttercup
  :defer t
  :commands (buttercup-run))

(use-package copilot
  :defer t
  :vc (:url "https://github.com/copilot-emacs/copilot.el"
       :rev :newest)
  :custom
  (copilot-indent-offset-warning-disable t)
  :hook (prog-mode . copilot-mode)
  :bind (:map copilot-completion-map
              ("<tab>" . copilot-accept-completion)))

;; Git 操作
(use-package magit
  :custom
  (magit-save-repository-buffers 'dontask)
  (magit-diff-refine-hunk 'all)
  :bind
  (("C-x g" . magit-status)))

;; ============================================================================
;; 8. LSP・フォーマッタ・各言語モード (eglot, reformatter, biome, ruff)
;; ============================================================================
(use-package eglot
  :ensure nil
  :defer t
  :config
  (add-to-list 'eglot-server-programs
               '(python-mode . ("pyright-langserver" "--stdio"))))

(use-package reformatter
  :config
  (reformatter-define biome-format
    :program "npx"
    :args `("biome" "format" "--stdin-file-path" ,(buffer-file-name))
    :lighter " BiomeFmt")

  (reformatter-define biome-check
    :program "npx"
    :args `("biome" "check" "--apply-unsafe" "--stdin-file-path" ,(buffer-file-name))
    :lighter " BiomeCheck")

  (reformatter-define ruff-format
    :program "uv"
    :args `("run" "ruff" "format" "--stdin-filename" ,(or (buffer-file-name) input-file))
    :lighter " RuffFmt"))

;; C / C++
(defun my/c-mode-common-hook ()
  "Common hook for C/C++."
  (c-set-style "linux")
  (setq indent-tabs-mode t)
  (c-set-offset 'extern-lang-open 0)
  (c-set-offset 'extern-lang-close 0)
  (c-set-offset 'inextern-lang 0))
(add-hook 'c-mode-common-hook #'my/c-mode-common-hook)

(use-package clang-format
  :defer t
  :commands (clang-format-buffer clang-format-region)
  :init
  ;; .dir-locals.el での実行バイナリ指定とセーブ時フック登録を安全な設定として事前許可
  (put 'clang-format-executable 'safe-local-variable (lambda (v) (or (stringp v) (null v))))
  (put 'clang-format-style 'safe-local-variable (lambda (v) (or (stringp v) (symbolp v))))
  (add-to-list 'safe-local-eval-forms
               '(add-hook 'before-save-hook #'clang-format-buffer nil t))

  :config
  ;; clang-format-executable に相対パス（例: "tools/clang-format"）が指定された場合、
  ;; サブディレクトリのファイルでもプロジェクトルート基準で自動解決するアドバイス
  (defun my/clang-format-effective-executable ()
    (let ((exe clang-format-executable))
      (if (and exe (file-name-directory exe) (not (file-name-absolute-p exe)))
          (let ((root (when (fboundp 'project-current)
                        (when-let ((proj (project-current)))
                          (project-root proj)))))
            (if root (expand-file-name exe root) exe))
        exe)))

  (advice-add 'clang-format-region :around
              (lambda (orig-fun &rest args)
                (let ((clang-format-executable (my/clang-format-effective-executable)))
                  (apply orig-fun args)))))

;; Python
(defun my/python-mode-hook ()
  "Hook for Python mode."
  (setq python-indent-guess-indent-offset 4)
  (setq indent-tabs-mode nil)
  (when (executable-find "pyright-langserver")
    (eglot-ensure)))
(add-hook 'python-mode-hook #'my/python-mode-hook)

;; Rust
(use-package rust-mode
  :defer t
  :custom
  (rust-format-on-save t)
  :hook
  (rust-mode . (lambda ()
                 (when (executable-find "rust-analyzer")
                   (eglot-ensure)))))

;; Go
(use-package go-mode
  :defer t
  :hook
  (before-save . gofmt-before-save))

;; Web (HTML / Vue / React JSX / TSX)
(use-package web-mode
  :defer t
  :mode
  (("\\.html?\\'" . web-mode)
   ("\\.vue\\'"   . web-mode)
   ("\\.jsx?\\'"  . web-mode)
   ("\\.tsx?\\'"  . web-mode))
  :config
  (setq web-mode-engines-alist
        '(("django" . "\\.tpl\\.html\\'")
          ("vue"    . "\\.vue\\'")
          ("jsx"    . "\\.jsx?\\'")))
  (setq web-mode-enable-engine-detection t)
  (defun my/web-mode-hook ()
    "Hook for Web mode."
    (setq web-mode-attr-indent-offset nil
          web-mode-attr-value-indent-offset nil
          web-mode-markup-indent-offset 2
          web-mode-css-indent-offset 2
          web-mode-sql-indent-offset 2
          web-mode-code-indent-offset 2
          web-mode-indent-style 2
          indent-tabs-mode nil
          tab-width 2))
  (add-hook 'web-mode-hook #'my/web-mode-hook))

;; Kotlin / Swift / YAML / Markdown
(use-package kotlin-mode
  :defer t
  :mode "\\.kt\\'"
  :config
  (defun my/kotlin-mode-hook ()
    (setq kotlin-tab-width 4
          indent-tabs-mode nil))
  (add-hook 'kotlin-mode-hook #'my/kotlin-mode-hook))

(use-package swift-mode
  :defer t
  :mode "\\.swift\\'")

(use-package yaml-mode
  :defer t
  :mode "\\.ya?ml\\'")

(use-package markdown-mode
  :defer t
  :mode ("\\.md\\'" . gfm-mode))

;; ============================================================================
;; 9. Org-mode / Org-journal / Org-roam / Deft
;; ============================================================================
(defun my/show-org-buffer (file)
  "Show an org-file FILE in ~/Org/."
  (interactive)
  (if (get-buffer file)
      (switch-to-buffer (get-buffer file))
    (find-file (expand-file-name file "~/Org/"))))

(use-package org
  :ensure nil
  :defer t
  :bind
  (("C-c c" . org-capture)
   ("C-M-^" . (lambda () (interactive) (my/show-org-buffer "notes.org"))))
  :config
  (setq org-agenda-files '("~/Org" "~/Org/journal")
        org-refile-targets '((org-agenda-files :maxlevel . 3))
        org-todo-keywords
        '((sequence "TODO(t)" "SOMEDAY(s)" "PENDING(p)" "WAITING(w)" "|" "DONE(d)" "GIVEUP(u)"))
        org-capture-templates
        '(("n" "Note" entry (file+headline "~/Org/notes.org" "Notes")
           "* %?\nEntered on %U\n %i\n %a"))))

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
  (("C-c C-j" . org-journal-new-entry)
   ("C-c C-o" . org-journal-open-current-journal-file)))

(use-package org-roam
  :defer t
  :if (file-directory-p (expand-file-name "~/Org"))
  :after org
  :init
  (setq org-roam-v2-ack t)
  :custom
  (org-roam-directory (file-truename "~/Org/org-roam/"))
  (org-roam-db-location (expand-file-name "org-roam.db" user-emacs-directory))
  (org-roam-index-file "~/Org/org-roam/index.org")
  :bind
  (("C-c n l" . org-roam-buffer-toggle)
   ("C-c n f" . org-roam-node-find)
   ("C-c n g" . org-roam-graph)
   ("C-c n i" . org-roam-node-insert)
   ("C-c n c" . org-roam-capture)
   ("C-c n j" . org-roam-dailies-capture-today))
  :config
  (setq org-roam-node-display-template
        (concat "${title:*} " (propertize "${tags:10}" 'face 'org-tag)))
  (when (file-directory-p org-roam-directory)
    (org-roam-db-autosync-mode 1)))

(use-package deft
  :defer t
  :if (file-directory-p (expand-file-name "~/Org"))
  :after org-roam
  :bind
  ("C-c n d" . deft)
  :custom
  (deft-recursive t)
  (deft-use-filter-string-for-filename t)
  (deft-default-extension "org")
  (deft-directory "~/Org/org-roam/"))

;; ============================================================================
;; 10. 環境固有のローカル設定読み込み・サーバ起動
;; ============================================================================
;; マシン固有の設定があれば読み込む（Git管理外）
(let ((local-init (expand-file-name "local/init-local.el" user-emacs-directory)))
  (when (file-exists-p local-init)
    (load local-init nil 'nomessage)))

;; Emacs Server 起動（既に起動している場合はスキップ）
(require 'server)
(unless (server-running-p)
  (server-start))
