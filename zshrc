# vim: set foldmethod=marker:
LOAD_DIR=${"$(realpath ${(%):-%x})":h}

# setopts {{{
setopt prompt_subst
setopt auto_cd
setopt auto_pushd
setopt pushd_ignore_dups
setopt pushdminus
# }}}

# env {{{
IS_MACOS() { [[ $(uname) == "Darwin" ]]; }
IS_MACOS && export PATH="/opt/homebrew/bin:/opt/homebrew/sbin:$PATH"
plugins=(git brew virtualenv colored-man-pages colorize )

# Preferred editor for local and remote sessions
export EDITOR='vim'
if [[ -z $SSH_CONNECTION ]]; then
  export EDITOR='nano'
fi

export PATH="/usr/local/sbin:$PATH"
export PATH="${HOME}/bin:$PATH"
export PATH="${HOME}/.config/emacs/bin:$PATH"
IS_MACOS && export PATH="/usr/local/opt/openjdk/bin:$PATH"
export TERM="xterm-256color"

# Local zshrc
source ${HOME}/.local.zshrc

# load zsh libs (basically, a lot of them stolen from omz)
for _file in ${LOAD_DIR}/lib/zsh/*.zsh;do
    source "$_file"
done

# fzf setup
eval "$(fzf --zsh)"

# enables macOS to do wordleft/wordright
if IS_MACOS; then
  bindkey "\e[1;5C" forward-word
  bindkey "\e[1;5D" backward-word
fi
# }}}

# minimal prompt {{{
function is_git_repo() {
    git rev-parse --show-toplevel 2>/dev/null
}
function _git_prompt() {
    local repo
    if which git &>/dev/null;then
        if repo=$(is_git_repo) && [[ -n "$repo" ]]; then
            echo "(git:$repo:t) "
            return
        fi
    fi
}
autoload -U colors && colors
export PROMPT='$(_git_prompt)%(?,%{$fg[green]%};,%{$fg[red]%};)%{$reset_color%}%b '
# }}}

#aliases {{{
#
alias -g ...='../..'
alias -g ....='../../..'
alias -g .....='../../../..'
alias -g ......='../../../../..'

alias -- -='cd -'
alias 1='cd -1'
alias 2='cd -2'
alias 3='cd -3'
alias 4='cd -4'
alias 5='cd -5'
alias 6='cd -6'
alias 7='cd -7'
alias 8='cd -8'
alias 9='cd -9'

alias md='mkdir -p'
alias rd=rmdir

alias lsa='ls -lah'
alias l='ls -lah'
alias ll='ls -lh'
alias la='ls -lAh'
alias lnew='ll -snew'

alias python='python3'
alias webserve='python3 -m http.server 8080'

[ -f /usr/local/bin/vim ] && alias vim='/usr/local/bin/vim'

if IS_MACOS; then
  [ -d /opt/homebrew/Cellar/binutils ]&& alias strings="/opt/homebrew/Cellar/binutils/*/bin/gstrings"
  alias sha256="shasum -a 256"
  if which gfind >/dev/null; then
    alias find='gfind'
  fi
fi
# }}}

# functions {{{
function filesum() {
  local FILES=( $* )
  OLDIFS=$IFS
  IFS=' '
  for FILE in ${FILES[@]};do
    if ! [ -f "$FILE" ]; then
      echo "Error: file '${FILE}' does not exist."
      continue
    fi
    echo -n "* File: " && basename $FILE
    echo -n "* Size: " && stat -f '%z' $FILE
    echo -n "* Type: " && file -b $FILE
    echo -n "* MD5: " && md5 -t < $FILE
    echo -n "* SHA1: " && (shasum -a 1 $FILE | cut -d' ' -f1)
    echo -n "* SHA256: " && (shasum -a 256 $FILE | cut -d' ' -f1)
  done
  IFS=$OLDIFS
}

if IS_MACOS;then
  function vman() {
    man -t "$@" | open -f -a Preview
  }

  function rmdsstore() {
    find "${@:-.}" -type f -name .DS_Store -delete
  }

  # in case I keep writing `wget` and it doesn't exists...
  if ! which wget >/dev/null ;then
    function wget() {
      curl --remote-header-name -O $@
    }
  fi
fi

# {{{ binary refinery zsh hack
function alias-noglob {
    while read -r entrypoint; do
        alias $entrypoint="noglob $entrypoint"
    done
}

python3 <<EOF 2>/dev/null | alias-noglob
import pkg_resources
for ep in pkg_resources.iter_entry_points('console_scripts'):
    if ep.module_name.startswith('refinery'):
        print(ep.name)
EOF
# }}}

# }}}

