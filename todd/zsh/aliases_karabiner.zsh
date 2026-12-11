#!/usr/bin/env zsh

# Karabiner-Elements 15+ ships the CLI inside the app bundle; older installs
# put it under /Library/Application Support. Prefer whichever exists.
if [[ -x /Applications/Karabiner-Elements.app/Contents/Helpers/karabiner_cli ]]; then
  _karabiner_cli=/Applications/Karabiner-Elements.app/Contents/Helpers/karabiner_cli
else
  _karabiner_cli='/Library/Application Support/org.pqrs/Karabiner-Elements/bin/karabiner_cli'
fi

alias karabiner-show-profile="$_karabiner_cli --show-current-profile-name"
alias karabiner-list-profiles="$_karabiner_cli --list-profile-names"
alias karabiner-use-laptop="$_karabiner_cli --select-profile 'Laptop without External Keyboard'"
alias karabiner-use-hhkb="$_karabiner_cli --select-profile 'Default profile'"
