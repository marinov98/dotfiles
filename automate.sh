#!/bin/bash

source scripts/pkg_install.sh
pkg_install_all

source scripts/omni_configurator.sh
copy_dotfiles_to_home

if [[ $(uname -s) == Darwin ]]; then
  defaults write -g ApplePressAndHoldEnabled -bool false
  defaults write -g KeyRepeat -int 2
  defaults write -g InitialKeyRepeat -int 15
fi
