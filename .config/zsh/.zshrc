SSH_AGENT_ENV="${XDG_RUNTIME_DIR:-$HOME/.cache}/ssh-agent.env"
ssh-add -l &>/dev/null
if [[ $? -eq 2 ]]; then
  [[ -r "$SSH_AGENT_ENV" ]] && source "$SSH_AGENT_ENV" >/dev/null
  ssh-add -l &>/dev/null
  if [[ $? -eq 2 ]]; then
    (umask 077; ssh-agent -s >| "$SSH_AGENT_ENV")
    source "$SSH_AGENT_ENV" >/dev/null
    ssh-add
  fi
fi

if [[ -r "${XDG_CACHE_HOME:-$HOME/.cache}/p10k-instant-prompt-${(%):-%n}.zsh" ]]; then
  source "${XDG_CACHE_HOME:-$HOME/.cache}/p10k-instant-prompt-${(%):-%n}.zsh"
fi

typeset -U path PATH

export HISTFILE="$XDG_STATE_HOME/zsh/history"

export ZSH="$XDG_DATA_HOME/oh-my-zsh"
ZSH_COMPDUMP="$XDG_CACHE_HOME/zsh/zcompdump-${HOST%%.*}-$ZSH_VERSION"
ZSH_THEME="powerlevel10k/powerlevel10k"
plugins=(git zsh-autosuggestions zsh-syntax-highlighting)

if [[ -r "$ZSH/oh-my-zsh.sh" ]]; then
  source "$ZSH/oh-my-zsh.sh"
else
  print -u2 "oh-my-zsh bulunamadı: ~/.dotfiles/bootstrap.sh çalıştır"
fi

[[ -r "${ZDOTDIR:-$HOME}/.p10k.zsh" ]] && source "${ZDOTDIR:-$HOME}/.p10k.zsh"

alias xc="xclip -selection clipboard"

(( $+commands[direnv] )) && eval "$(direnv hook zsh)"

setopt interactive_comments
zstyle ':bracketed-paste-magic' active-widgets '.self-insert'
