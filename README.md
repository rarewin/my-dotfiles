# dotfiles (.files)

自宅 Linux 環境、会社 Windows 環境（ネイティブ）、Windows WSL 環境の3環境で共通利用するための dotfiles リポジトリです。

## 1. セットアップ方法

### Linux / WSL 環境

```bash
cd ~/.files
chmod +x install.sh
./install.sh
```

既存のファイルがある場合は自動的に `.bak.<日時>` へバックアップされた上でシンボリックリンクが作成されます。

### Windows ネイティブ環境（Zed / Emacs / Vim）

PowerShell を開き、本リポジトリ（WSL 内のパス `\\wsl.localhost\<Distro>\home\<user>\.files` または Windows 側にクローンしたディレクトリ）で以下を実行します。

```powershell
powershell -ExecutionPolicy Bypass -File .\install.ps1
```

- **Zed**: `%APPDATA%\Zed\settings.json`, `%APPDATA%\Zed\keymap.json`
- **Emacs**: `%APPDATA%\.emacs.d\init.el`, `%USERPROFILE%\.emacs.d\init.el`
- **Vim**: `%USERPROFILE%\_vimrc`, `%USERPROFILE%\.vimrc`

※ Windows の「開発者モード」が有効（または管理者権限）であればシンボリックリンクを作成し、無効な環境ではハードリンクまたはコピーへ自動フォールバックします。

---

## 2. 環境差分の吸収・ローカル設定（Git 管理外）

マシンや会社環境固有の設定（プロキシ設定、固有パス、秘密情報など）はブランチを分けず、以下のローカルファイルに記載することで `master` ブランチを一本化したまま管理できます。

| 対象 | ローカル設定ファイルのパス | 主な用途 |
| :--- | :--- | :--- |
| **Zsh 環境変数** | `~/.zshenv.local` | 会社プロキシ設定、`PATH` 追加、環境変数 |
| **Zsh シェル設定** | `~/.zshrc.local` | マシン固有のエイリアスや関数 |
| **Emacs** | `~/.emacs.d/local/init-local.el` | マシン固有のフォントサイズ、パス、社内設定 |

## 3. 自動判別される主な挙動

- **Emacs (`init.el`)**
  - パッケージ管理は Emacs 標準の `package.el` + `use-package` に統一（Windows 環境でも `make` 不要で動作）。
  - **クリップボード連携**:
    - **WSL**: `clip.exe` / `powershell.exe` で Windows 側クリップボードと自動連携。
    - **Linux (ターミナル)**: `xclip` / `xsel` / `wl-copy` が存在する場合に `xclip-mode` を有効化。
    - **Windows / GUI**: OS 標準のクリップボードを使用。
  - **`org-roam` / `deft`**: `~/Org` ディレクトリが存在する環境でのみ自動有効化。
- **Zsh (`.zshrc` / `.zshenv`)**
  - `eza`、`direnv`、`zplug`、`sdkman` 等が未インストールの環境でもエラーを出さず標準機能へフォールバック。
- **Tmux (`.tmux.conf`)**
  - TrueColor 対応および OSC 52 (`set-clipboard on`) によるホスト OS とのクリップボード共有を有効化。
