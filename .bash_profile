# no shebang

#exit if non-interactive
if [[  ! ( $- =~ "i" ) ]]; then
    return 0
fi

if [[ ! "$__CFBundleIdentifier" =~ ^com\.fournova\.Tower[0-9]+$ ]]; then
    #exit if dumb terminal
    if [ "$TERM" = "dumb" ]; then
        return 0
    fi
fi

# if false; then
#     PS4='+ $EPOCHREALTIME\011 '
#     exec 5> $HOME/bash.profile
#     BASH_XTRACEFD=5
#     set -x
# fi

#env
if [ -f ~/.bash.d/env ]; then
# shellcheck source=./.bash.d/env
    . ~/.bash.d/env
fi

#options
if [ "$TERM" != "dumb" ] && [ -f ~/.bash.d/options ]; then
# shellcheck source=./.bash.d/options
    . ~/.bash.d/options
fi

#paths
if [ -f ~/.bash.d/paths ]; then
# shellcheck source=./.bash.d/paths
    . ~/.bash.d/paths
fi

#prompts
if [ "$TERM" != "dumb" ] && [ -f ~/.bash.d/prompts ]; then
# shellcheck source=./.bash.d/prompts
    . ~/.bash.d/prompts
fi

#functions
if [ "$TERM" != "dumb" ] && [ -f ~/.bash.d/functions ]; then
# shellcheck source=./.bash.d/functions
    . ~/.bash.d/functions
fi

#aliases
if [ "$TERM" != "dumb" ] && [ -f ~/.bash.d/aliases ]; then
# shellcheck source=./.bash.d/aliases
    . ~/.bash.d/aliases
fi

#completion
if [ "$TERM" != "dumb" ] && [ -f ~/.bash.d/completion ]; then
# shellcheck source=./.bash.d/completion
    . ~/.bash.d/completion
fi

#emacs
if [ "$TERM" != "dumb" ] && [ -f ~/.bash.d/emacs ]; then
# shellcheck source=./.bash.d/emacs
    . ~/.bash.d/emacs
fi

#development
if [ -f ~/.bash.d/development ]; then
# shellcheck source=./.bash.d/development
    . ~/.bash.d/development
fi

#history
if [ -f ~/.bash.d/history ]; then
# shellcheck source=./.bash.d/history
    . ~/.bash.d/history
fi

if [ "$TERM" != "dumb" ] && command -v neowofetch >/dev/null; then
    neowofetch
fi

# if false; then
#     set +x
# fi
