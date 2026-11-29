# PATH の重複を自動的に防ぐ (Zsh 組み込み機能)
typeset -U path PATH

export EDITOR=vim

# Golang
export GOPATH="${HOME}/work/golang"
path=("${GOPATH}/bin" $path)

# Debian パッケージング用設定
export DEBEMAIL="rare@tirasweel.org"
export DEBFULLNAME="Katsuki Kobayashi"
alias dquilt="quilt --quiltrc=${HOME}/.quiltrc-dpkg"

# Rust (cargo) & Python (pip / uv / pipx)
path=("${HOME}/.cargo/bin" "${HOME}/.local/bin" $path)

# Ruby (gem)
export GEM_HOME="${HOME}/.gem"
path=("${GEM_HOME}/bin" $path)

# SDKMAN (ハードコードされた /home/rare ではなく $HOME を使用)
export SDKMAN_DIR="${HOME}/.sdkman"
[[ -s "${SDKMAN_DIR}/bin/sdkman-init.sh" ]] && source "${SDKMAN_DIR}/bin/sdkman-init.sh"

# オプションツール群 (存在する場合のみ PATH に追加)
[[ -d /opt/riscv/bin ]] && path=(/opt/riscv/bin $path)
[[ -d /opt/swift/bin ]] && path=($path /opt/swift/bin)

# マシン・環境固有の設定があれば読み込む (会社プロキシ設定など・Git管理外)
if [[ -f "${HOME}/.zshenv.local" ]]; then
    source "${HOME}/.zshenv.local"
fi
