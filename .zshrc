# Enable Powerlevel10k instant prompt. Should stay close to the top of ~/.zshrc.
# Initialization code that may require console input (password prompts, [y/n]
# confirmations, etc.) must go above this block; everything else may go below.
if [[ -r "${XDG_CACHE_HOME:-$HOME/.cache}/p10k-instant-prompt-${(%):-%n}.zsh" ]]; then
  source "${XDG_CACHE_HOME:-$HOME/.cache}/p10k-instant-prompt-${(%):-%n}.zsh"
fi

# Emacs キーバインド
bindkey -e

# ヒストリ設定
HISTFILE=~/.zsh_history
HISTSIZE=1000000
SAVEHIST=1000000

# カスタム補完関数パス (~/.zfunc) を compinit より前に追加
typeset -U fpath
if [[ -d "${HOME}/.zfunc" ]]; then
    fpath=("${HOME}/.zfunc" $fpath)
fi

# 補完初期化 (WSL や macOS 等での権限警告を避けるため -u を付与)
autoload -Uz compinit && compinit -u
zstyle ':completion:*:default' menu select=1

# カラー設定
autoload -Uz colors && colors

# zplug (インストールされている環境のみ有効化、未導入環境では標準プロンプトへフォールバック)
if [[ -f "${HOME}/.zplug/init.zsh" ]]; then
    source "${HOME}/.zplug/init.zsh"

    # Oh-My-Zsh plugins
    zplug "plugins/gitfast", from:oh-my-zsh
    zplug "plugins/ssh-agent", from:oh-my-zsh

    # Syntax highlighting & completions
    zplug "zsh-users/zsh-syntax-highlighting", defer:2
    zplug "zsh-users/zsh-completions"

    # Directory navigation
    zplug "mollifier/cd-gitroot"
    zplug "Tarrasch/zsh-bd"

    # Python virtualenv auto-switch
    zplug "MichaelAquilina/zsh-autoswitch-virtualenv"

    # Powerlevel10k theme
    zplug "romkatv/powerlevel10k", as:theme, depth:1

    # 未インストールプラグインの確認
    if ! zplug check --verbose; then
        printf "Install zplug plugins? [y/N]: "
        if read -q; then
            echo; zplug install
        fi
    fi

    zplug load
else
    # zplug 未導入環境向けのフォールバックプロンプト
    function rprompt-git-current-branch() {
        echo -n "$(git rev-parse --abbrev-ref HEAD 2> /dev/null)"
    }
    setopt prompt_subst
    setopt transient_rprompt
    PROMPT='%n@%m%F{green}%#%F{white} '
    RPROMPT='[%F{green}$(rprompt-git-current-branch)%F{white}:%~]'
fi

# 補完時のファイルカラー
if [[ -n "${LS_COLORS}" ]]; then
    zstyle ':completion:*' list-colors ${(s.:.)LS_COLORS}
fi

# ユーティリティ関数
function peco_lv() {
    peco | awk -F: '{print $1}' | xargs lv
}

# direnv (インストールされている場合のみ有効化)
if command -v direnv >/dev/null 2>&1; then
    eval "$(direnv hook zsh)"
fi

# エイリアス設定 (eza があれば eza、なければ OS に応じた ls を使用)
if command -v eza >/dev/null 2>&1; then
    alias ls='eza --icons=auto'
elif [[ "$(uname -s)" == "Darwin" ]]; then
    alias ls='ls -G -F'
else
    alias ls='ls -F --color=auto'
fi
alias ll='ls -l'
alias la='ls -a'
alias cp='cp -i'
alias mv='mv -i'
alias rm='rm -i'

# Perl local::lib (ディレクトリが存在する場合のみ設定)
if [[ -d "${HOME}/perl5" ]]; then
    PATH="${HOME}/perl5/bin${PATH:+:${PATH}}"; export PATH;
    PERL5LIB="${HOME}/perl5/lib/perl5${PERL5LIB:+:${PERL5LIB}}"; export PERL5LIB;
    PERL_LOCAL_LIB_ROOT="${HOME}/perl5${PERL_LOCAL_LIB_ROOT:+:${PERL_LOCAL_LIB_ROOT}}"; export PERL_LOCAL_LIB_ROOT;
    PERL_MB_OPT="--install_base \"${HOME}/perl5\""; export PERL_MB_OPT;
    PERL_MM_OPT="INSTALL_BASE=${HOME}/perl5"; export PERL_MM_OPT;
fi

export PATH="$(go env GOPATH)/bin:${PATH}"

export LV=-c
export LESS=-R

# Powerlevel10k 設定の読み込み
[[ ! -f ~/.p10k.zsh ]] || source ~/.p10k.zsh

export NVM_DIR="$HOME/.nvm"
[ -s "$NVM_DIR/nvm.sh" ] && \. "$NVM_DIR/nvm.sh"  # This loads nvm
[ -s "$NVM_DIR/bash_completion" ] && \. "$NVM_DIR/bash_completion"  # This loads nvm bash_completion

vf() {
    local file
    file=$(fd --type f | fzf --query "$*")
    [[ -n "$file" ]] && vim "$file"
}

ec() {
    local file
    file="$(wslpath -w "$(realpath "$1")")"
    "/mnt/c/Program Files/Emacs/emacs-31.1/bin/emacsclient.exe" -n "$file"
}

ecf() {
    local query="${1:-}"
    local file

    file="$(fd --type f | fzf --query "$query")"
    [[ -n "$file" ]] && ec "$file"
}

# マシン・環境固有のローカル設定があれば最後に読み込む (Git管理外)
if [[ -f "${HOME}/.zshrc.local" ]]; then
    source "${HOME}/.zshrc.local"
fi
