# ======================
# Environment Variables
# ======================

[[ $TERM == "dumb" ]] && unsetopt zle && PS1='$ ' && return
export ZSH="$HOME/.zsh"
export TERM='xterm-256color'
export GPG_TTY=$(tty)
export ZSH_AUTOSUGGEST_HIGHLIGHT_STYLE='fg=14'

# ======================
# Plugin Configuration
# ======================

# Clone zsh-autosuggestions if not already installed
if [ ! -d "$ZSH/zsh-autosuggestions" ]; then
  git clone https://github.com/zsh-users/zsh-autosuggestions "$ZSH/zsh-autosuggestions"
fi

if [ ! -d "$ZSH/zsh-syntax-highlighting" ]; then
  git clone https://github.com/zsh-users/zsh-syntax-highlighting "$ZSH/zsh-syntax-highlighting"
fi

# Source plugins and configurations
source "$HOME/.profile"
source "$HOME/.zsh/zsh-autosuggestions/zsh-autosuggestions.zsh"
source "$HOME/.zsh/zsh-syntax-highlighting/zsh-syntax-highlighting.zsh"

# ======================
# Keybindings
# ======================

# Emacs-style keybindings
bindkey -e

bindkey '^[[A' up-line-or-history
bindkey '^[[B' down-line-or-history
bindkey '^R'   history-incremental-search-backward

# ======================
# History Configuration
# ======================

HISTFILE="$HOME/.private/.zhistory"
HISTSIZE=64000
SAVEHIST=32000

setopt EXTENDED_HISTORY          # Write the history file in the ":start:elapsed;command" format.
setopt INC_APPEND_HISTORY        # Write to the history file immediately, not when the shell exits.
setopt SHARE_HISTORY             # Share history between all sessions.
setopt HIST_EXPIRE_DUPS_FIRST    # Expire duplicate entries first when trimming history.
setopt HIST_IGNORE_DUPS          # Don\'t record an entry that was just recorded again.
setopt HIST_IGNORE_ALL_DUPS      # Delete old recorded entry if new entry is a duplicate.
setopt HIST_FIND_NO_DUPS         # Do not display a line previously found.
setopt HIST_IGNORE_SPACE         # Don\'t record an entry starting with a space.
setopt HIST_SAVE_NO_DUPS         # Don\'t write duplicate entries in the history file.
setopt HIST_REDUCE_BLANKS        # Remove superfluous blanks before recording entry.

# ======================
# Autocompletion
# ======================

# Initialize and configure autocompletion
autoload -U compinit
compinit

# Enable caching for faster completions
zstyle ':completion::complete:*' use-cache 1

# ======================
# Prompt Customization
# ======================

setopt PROMPT_SUBST
NL=$'\n'
PS1='$NL%B%F{cyan}%3~%f%b$NL%B%(?.%F{green}.%F{red})%(!.#.>)%f%b '

# ======================
# Functions
# ======================

# Print terminal escape sequences (compatible with tmux and screen)
vterm_printf() {
    if [ -n "$TMUX" ] && ([ "${TERM%%-*}" = "tmux" ] || [ "${TERM%%-*}" = "screen" ] ); then
        printf "\ePtmux;\e\e]%s\007\e\\" "$1"
    elif [ "${TERM%%-*}" = "screen" ]; then
        printf "\eP\e]%s\007\e\\" "$1"
    else
        printf "\e]%s\e\\" "$1"
    fi
}

# Upload a file to paste.c-net.org
web-paste() {
    wget --quiet -O- --post-file="$1" 'http://paste.c-net.org/'
}

# Pull latest changes for all Git repositories in the current directory
git-pull-all() {
  for repo in ./*/; do
    [[ -d "${repo}.git" ]] || continue
    printf '>>>> %s\n' "$repo"
    git -C "$repo" pull
  done
}

# Run a command in all running Gentoo LXC containers
lxc-gentoo-run() {
    for container in $(lxc list volatile.last_state.power=RUNNING image.os=Gentoo -c n --format csv); do
        echo ">>>> Enter $container"
        lxc exec "$container" -- "$@"
        echo "<<<< Exit $container"
    done
}

# Run a command on the host and all running Gentoo LXC containers
run-in-all() {
    echo ">>>> Enter host"
    sudo "$@"
    echo "<<<< Exit host"
    for container in $(lxc list volatile.last_state.power=RUNNING image.os=Gentoo -c n --format csv); do
        echo ">>>> Enter $container"
        lxc exec "$container" -- "$@"
        echo "<<<< Exit $container"
        sleep 0.2
    done
}

# Update system configuration using Guix
update-system() {
    sudo -E guix system -L ~/.dotfiles reconfigure "$@" ~/.dotfiles/config/systems/$(hostname).scm

}

# Update home configuration using Guix
update-home() {
    guix home -L ~/.dotfiles reconfigure "$@" ~/.dotfiles/config/home/home-config.scm
}

dla() {
    yt-dlp --download-archive index --batch-file channels \
           --sponsorblock-remove sponsor,intro,outro,selfpromo \
           --output "%(uploader)s/%(uploader)s - %(upload_date)s - %(title)s [%(id)s].%(ext)s" \
           --restrict-filenames \
           --sleep-requests 1.5 --min-sleep-interval 60 --max-sleep-interval 90
}

# ======================
# Aliases
# ======================

# Reload .zshrc
alias reload=". ~/.zshrc"

# yt-dlp shortcuts
alias dl='yt-dlp'
alias dlw='yt-dlp -f webm'
alias ndl='yt-dlp -o "%(autonumber)s.%(title)s.%(ext)s"'
alias ndlw='yt-dlp -f webm -o "%(autonumber)s.%(title)s.%(ext)s"'

# System utilities
alias trim_all="sudo fstrim -va"
alias ls="ls --color=auto"
alias lsa="ls -lah --color=auto"
alias grep='grep --color=auto'
alias mkdir="mkdir -p"
alias screen="screen -h 1024"
