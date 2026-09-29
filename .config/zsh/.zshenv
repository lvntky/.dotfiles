export XDG_CONFIG_HOME="$HOME/.config"
export XDG_DATA_HOME="$HOME/.local/share"
export XDG_CACHE_HOME="$HOME/.cache"
export XDG_STATE_HOME="$HOME/.local/state"

export CARGO_HOME="$XDG_DATA_HOME/cargo"
export RUSTUP_HOME="$XDG_DATA_HOME/rustup"

export GOPATH="$XDG_DATA_HOME/go"
export GOMODCACHE="$XDG_CACHE_HOME/go/mod"

export PYTHONPYCACHEPREFIX="$XDG_CACHE_HOME/python"
export PYTHON_HISTORY="$XDG_STATE_HOME/python/history"
export PYLINTHOME="$XDG_CACHE_HOME/pylint"
export VIRTUAL_ENV_HOME="$XDG_DATA_HOME/venvs"
export IPYTHONDIR="$XDG_CONFIG_HOME/ipython"
export JUPYTER_CONFIG_DIR="$XDG_CONFIG_HOME/jupyter"

export CCACHE_DIR="$XDG_CACHE_HOME/ccache"
export CONAN_HOME="$XDG_DATA_HOME/conan2"

export GNUPGHOME="$XDG_DATA_HOME/gnupg"
export DOCKER_CONFIG="$XDG_CONFIG_HOME/docker"
export WGETRC="$XDG_CONFIG_HOME/wget/wgetrc"
export LESSHISTFILE="$XDG_STATE_HOME/less/history"
export NPM_CONFIG_USERCONFIG="$XDG_CONFIG_HOME/npm/npmrc"
export NODE_REPL_HISTORY="$XDG_STATE_HOME/node/repl_history"
export GDBHISTFILE="$XDG_STATE_HOME/gdb/history"
export DEBUGINFOD_URLS="https://debuginfod.fedoraproject.org"

if [ -r "$XDG_CONFIG_HOME/valgrind/default.supp" ]; then
  export VALGRIND_OPTS="--suppressions=$XDG_CONFIG_HOME/valgrind/default.supp"
fi

_path_prepend() {
  [ -d "$1" ] || return 0
  case ":$PATH:" in
    *":$1:"*) ;;
    *) PATH="$1:$PATH" ;;
  esac
}
_path_prepend "$GOPATH/bin"
_path_prepend "$CARGO_HOME/bin"
_path_prepend /usr/lib64/ccache
_path_prepend "$HOME/.local/bin"
unset -f _path_prepend
export PATH

for _d in "$XDG_DATA_HOME" "$XDG_CACHE_HOME/zsh" "$XDG_CACHE_HOME/python" "$XDG_STATE_HOME/zsh" \
          "$XDG_STATE_HOME/less" "$XDG_STATE_HOME/node" "$XDG_STATE_HOME/gdb" \
          "$XDG_STATE_HOME/python"; do
  [ -d "$_d" ] || mkdir -p "$_d"
done
unset _d
[ -d "$GNUPGHOME" ] || mkdir -m 700 "$GNUPGHOME"
