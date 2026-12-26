#!/bin/bash

# alias pupdate='sudo pacman -Syu'
function pupdate() {
  sudo pacman -Syu;
  reboot-required
}
alias pin='sudo pacman -S'
alias pinfo='pacman -Si'

alias pun='sudo pacman -Rs'
alias punorphans='sudo pacman -Rs $(pacman -Qtdq)'
alias pcacheclear='sudo pacman -Sc'

alias pls='pacman -Qe'
alias plsorphans='sudo pacman -Qtd'

alias yayupdate='yay -Sy'

function paclist() {
  # Based on https://bbs.archlinux.org/viewtopic.php?id=93683
  pacman -Qqe |
    xargs -I '{}' \
      expac "${bold_color}% 20n ${fg_no_bold[white]}%d${reset_color}" '{}'
}
