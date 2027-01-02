setopt CORRECT

autoload -U colors && colors
PS1="[%{$fg[blue]%}%n%{$reset_color%}] %{$fg[yellow]%}%2~ %{$reset_color%}: "

function preexec() {
    timer=$(($(date +%s%0N)/1000000))
}

function precmd() {
    echo -ne '\e[4 q'
    if [ $timer ]; then
    now=$(($(date +%s%0N)/1000000))
    elapsed=$(($now-$timer))
    export RPROMPT="< %{$fg[yellow]%}${elapsed}ms%{$reset_color%}"
    unset timer
    fi
    unset MYVIMRC
}

bindkey "^[[1;3D" backward-word 
bindkey "^[[1;3C" forward-word

eval "$(fzf --zsh)"
bindkey "^[[1;5B" fzf-file-widget
bindkey "^[[1;5C" fzf-cd-widget
bindkey "^[[1;5A" fzf-history-widget

alias -- clip='wl-copy -n'
alias -- close=exit
alias -- decrypt='openssl enc -aes-256-cfb -iter 100 -a -d -in'
alias -- def='dict -h dict.org'
alias -- encrypt='openssl enc -aes-256-cfb -iter 100 -a -in'
alias -- music='transmission-remote -w ~/media/workshop -a '
alias -- film='transmission-remote -w ~/media/films -a '
alias -- gitlog='git log --oneline --graph --decorate --all'
alias -- gpp='g++ -std=c++11 -Wall -fsanitize=leak,address,undefined'
alias -- grep='grep --color=auto'
alias -- lbr='clear; br'
alias -- lsbr='br -c ":print_tree"'
alias -- open=xdg-open
alias -- torrent=transmission-remote
alias -- vmcon='virt-manager --connect qemu:///system --show-domain-console'
alias -- fdate='date +"%d %b %Y (%a): %H:%M"'
alias -- develop='export ZDOTDIR="$XDG_CONFIG_HOME/nix-develop" && nix develop'
alias -- pdraw='watch -n 1 "upower -e | grep "battery" | xargs upower -i"'
alias -- cdgit='cd $(git rev-parse --git-dir)/..'
alias -- crp='cabal run pshash --'
alias -- amyi='java -jar $PROJECTS/hkust-courses/COMP4121-Modern-Compiler-Construction/amyc-assembly-1.7.jar --interpret $PROJECTS/hkust-courses/COMP4121-Modern-Compiler-Construction/lab01-interpreter/library/*.amy'
alias -- amyc='java -jar $PROJECTS/hkust-courses/COMP4121-Modern-Compiler-Construction/amyc-assembly-1.7.jar'
alias -- record='wf-recorder -a=alsa_output.usb-Logitech_PRO_X_2_LIGHTSPEED_0000000000000000-00.analog-stereo.monitor -Dyf -F "[resolution=2880x1620]" -f'
alias -- adb='HOME="$XDG_DATA_HOME"/android adb'
alias -- cpi='rsync --archive --human-readable --info=progress2 --partial'
alias -- ytmusic='yt -d -t flac -p . -o "%(title)s.%(ext)s" -l'
# alias -- nixos-opt="manix \"\" | grep '^# ' | sed 's/^# \(.*\) (.*/\1/;s/ (.*//;s/^# //' | fzf --preview=\"manix '{}'\""

export PATH="$PATH:$HOME/media/sandbox/bin:$HOME/.local/share/cargo/bin"

export ARCHVM="192.168.122.167"
export ARCHSERVER="192.168.0.116"
export DEBIANVM="192.168.122.127"
export WIN10VM="192.168.122.61"
export DESKTOP="192.168.0.28"
export LAPTOP="192.168.0.37"
export SAMSUNG="192.168.0.33:5555"

unsetopt correct_all
unsetopt correct
