#!/bin/zsh

bindkey -e  # emacs-style keybindings

setopt auto_cd auto_pushd cdable_vars pushd_ignore_dups pushd_silent auto_param_slash  # cd
setopt always_to_end list_types  # completion
setopt hist_expire_dups_first hist_ignore_all_dups hist_ignore_space hist_verify share_history  # history
HISTSIZE=60000  # must exceed SAVEHIST for hist_expire_dups_first
SAVEHIST=50000
HISTFILE=~/.zsh_history
setopt extendedglob check_jobs interactive_comments rcquotes transient_rprompt  # etc

# Completion
autoload -Uz compinit
compinit
[[ -r ~/.aliases ]] && source ~/.aliases  # sets LS_COLORS for completion
zstyle ':completion:*' use-cache on
zstyle ':completion:*' cache-path ~/.zsh/cache
zstyle ':completion:*' completer _expand _extensions _complete _approximate
zstyle ':completion:*' menu select=2
zstyle ':completion:*:default' list-colors ${(s.:.)LS_COLORS}
zstyle ':completion:*' list-prompt %SAt %p: Hit TAB for more, or the character to insert%s
zstyle ':completion:*' matcher-list '' 'm:{a-z}={A-Z}' 'm:{a-zA-Z}={A-Za-z}' 'r:|[._-]=* r:|=* l:|=*'
zstyle ':completion:*' select-prompt %SScrolling active: current selection at %p%s
zstyle ':completion:*' verbose true
zstyle ':completion:*:*:(-command-|git(|-*)):*' group-name ''
zstyle ':completion:*:*:(-command-|git(|-*)):*:descriptions' format '%F{yellow}-- %d --%f'
zstyle ':completion:*:warnings' format '%F{red}-- no matches: %d --%f'
zstyle ':completion:*' list-dirs-first true
zstyle ':completion:*' squeeze-slashes true
zstyle ':completion:*:cd:*' ignore-parents parent pwd
zstyle ':completion:*' rehash true
zstyle ':completion:*:*:kill:*:processes' list-colors '=(#b) #([0-9]#)*=0=01;31'
zstyle ':completion:*:kill:*' command 'ps -u $USER -o pid,%cpu,tty,cputime,cmd'

# Up/Down search history for commands starting with what is already typed.
autoload -Uz up-line-or-beginning-search down-line-or-beginning-search
zle -N up-line-or-beginning-search
zle -N down-line-or-beginning-search
for key in '^[[A' "${terminfo[kcuu1]}"; do [[ -n $key ]] && bindkey "$key" up-line-or-beginning-search; done
for key in '^[[B' "${terminfo[kcud1]}"; do [[ -n $key ]] && bindkey "$key" down-line-or-beginning-search; done
unset key

[[ -x /usr/bin/lesspipe ]] && eval $(SHELL=/bin/sh lesspipe)

export VIRTUAL_ENV_DISABLE_PROMPT=1

autoload -U colors && colors
setopt prompt_subst

autoload -Uz vcs_info
zstyle ':vcs_info:*' enable git
zstyle ':vcs_info:*' disable-patterns '/mnt/[a-z](|/*)'  # git is slow on Windows drives under WSL
zstyle ':vcs_info:git:*' check-for-changes true
zstyle ':vcs_info:git:*' formats " %B%F{magenta}%b%%b%f%m%u%c"
zstyle ':vcs_info:git:*' actionformats " %F{red}%b|%a%%b%f%m%u%c"
zstyle ':vcs_info:git:*' stagedstr "%B%F{green}+%f%b"
zstyle ':vcs_info:git:*' unstagedstr "%B%F{red}?%f%b"
zstyle ':vcs_info:git+set-message:*' hooks ahead-behind stash-count space-before-status

# Show commits ahead of and behind the upstream branch, such as " ↑2↓1".
+vi-ahead-behind() {
    local counts ahead behind arrows=
    counts=$(git rev-list --left-right --count HEAD...@{upstream} 2>/dev/null) || return 0
    read -r ahead behind <<< "$counts"
    (( ahead )) && arrows+="↑$ahead"
    (( behind )) && arrows+="↓$behind"
    [[ -n $arrows ]] && hook_com[misc]+=" %F{yellow}$arrows%f"
    return 0  # vcs_info skips the remaining hooks when one returns non-zero
}

# Show the number of stashes, such as " *5".
+vi-stash-count() {
    local stashes=$(git rev-list --walk-reflogs --count refs/stash 2>/dev/null)
    (( stashes )) && hook_com[misc]+=" %F{cyan}*$stashes%f"
    return 0
}

# Separate the ?/+ markers from the branch name with one space.
+vi-space-before-status() {
    [[ -n ${hook_com[unstaged]}${hook_com[staged]} ]] && hook_com[unstaged]=" ${hook_com[unstaged]}"
    return 0
}

autoload -Uz add-zsh-hook
add-zsh-hook precmd vcs_info

DOMAIN=
[ $SSH_CLIENT ] && DOMAIN='%B%(!.%F{red}.%F{green})%n@%F{red}%m%F{white}%b:'
PROMPT='$DOMAIN%B%F{blue}%~%b%f${vcs_info_msg_0_}%B%F{cyan}${VIRTUAL_ENV+ ${VIRTUAL_ENV:t}}%b%f
%# '
RPROMPT=

export LESS="--jump-target=4 --hilite-search --hilite-unread --RAW-CONTROL-CHARS --quit-if-one-screen"
man() {
    env \
        LESS_TERMCAP_mb=$(printf "\e[1;31m") \
        LESS_TERMCAP_md=$(printf "\e[1;31m") \
        LESS_TERMCAP_me=$(printf "\e[0m") \
        LESS_TERMCAP_se=$(printf "\e[0m") \
        LESS_TERMCAP_so=$(printf "\e[1;44;33m") \
        LESS_TERMCAP_ue=$(printf "\e[0m") \
        LESS_TERMCAP_us=$(printf "\e[1;32m") \
        man "$@"
}

typeset -U path PATH
path+=("$HOME/.local/bin")

export PYTHONSTARTUP=~/.pythonstartup.py

# Resolve numeric defaults without loading nvm. Let nvm handle aliases like lts/*.
if [[ -r "$HOME/.nvm/nvm.sh" ]]; then
    export NVM_DIR="$HOME/.nvm"
    nvm() {
        unfunction nvm
        source "$NVM_DIR/nvm.sh" --no-use || return
        nvm "$@"
    }
    if [[ -r "$NVM_DIR/alias/default" ]]; then
        nvm_default=$(<"$NVM_DIR/alias/default")
        if [[ ${nvm_default#v} == <->(|.<->(|.<->)) ]]; then
            nvm_versions=( "$NVM_DIR"/versions/node/v${nvm_default#v}(|.*)(N/nOn[1]) )
            if [[ -n $nvm_versions && -x $nvm_versions/bin/node ]]; then
                path=("$nvm_versions/bin" "${path[@]}")
            fi
            unset nvm_versions
        elif [[ -n $nvm_default ]]; then
            nvm use --silent default
        fi
        unset nvm_default
    fi
fi

# >>> vscode python
# version: 0.1.1
if [ -z "$VSCODE_PYTHON_AUTOACTIVATE_GUARD" ]; then
    export VSCODE_PYTHON_AUTOACTIVATE_GUARD=1
    if [ -n "$VSCODE_PYTHON_ZSH_ACTIVATE" ] && [ "$TERM_PROGRAM" = "vscode" ]; then
        eval "$VSCODE_PYTHON_ZSH_ACTIVATE" || true
    fi
fi
# <<< vscode python

if [[ -r ~/.zshrc.local ]]; then
    source ~/.zshrc.local
fi
