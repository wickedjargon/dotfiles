# exports
export EDITOR="vis"
export SUDO_EDITOR="vis"
export BROWSER="firefox --new-window"

# qt theme
export QT_QPA_PLATFORMTHEME=qt5ct
export QT_QPA_PLATFORMTHEME_QT6=qt6ct

# Android / Java
export ANDROID_HOME="/opt/android-sdk"
export JAVA_HOME="/usr/lib/jvm/java-17-openjdk"

# PATH env variable
paths=(
  "/usr/sbin"
  "/sbin"
  "$HOME/.local/bin"
  "$HOME/.local/scripts"
  "$HOME/.cargo/bin"
  "$ANDROID_HOME/tools/bin"
  "$ANDROID_HOME/platform-tools"
  "$HOME/.npm-global/bin"
)

for apath in "${paths[@]}"; do
    export PATH=$PATH:$apath
done

# archbox commands (see ~/.config/archbox/host-commands) go last, so they never
# override a host command. Drop inherited copies first: a nested shell has just
# appended the paths above after them.
archbox_bin="$HOME/.local/archbox-bin"
PATH=":$PATH:"
while [[ $PATH == *":$archbox_bin:"* ]]; do
    PATH="${PATH/":$archbox_bin:"/:}"
done
PATH="${PATH#:}"
export PATH="${PATH%:}:$archbox_bin"
unset archbox_bin

# If not running interactively, don't do anything
[[ $- != *i* ]] && return

# aliases
alias ls='ls --color=auto'
alias grep='grep --color=auto'
alias z='zathura'
alias c='code'
alias o='xdg-open'
alias em='emacs'
alias emc='emacsclient -c -a ""'
alias neofetch="fastfetch"

# bind ctrl+l to cls (using macro to force full prompt redraw)
bind '"\C-l": " \C-a\C-kcls\n\C-y"'
HISTIGNORE="cls"

# add color and newline before prompt
PS1='\[\033[01;32m\]\u@\h\[\033[00m\]:\[\033[01;34m\]\w\[\033[00m\]\n\$ '

# auto complete with tab
[ -r /usr/share/bash-completion/bash_completion ] && . /usr/share/bash-completion/bash_completion
