# Put the programs of your profile and then nova-nix's own on PATH.  A shell's
# startup file reads this one, so it sets PATH and nothing else.
# shellcheck shell=sh
case ":${PATH-}:" in *":$HOME/.nova-nix/bin:"*) ;; *) PATH="$HOME/.nova-nix/bin${PATH:+:$PATH}" ;; esac
case ":${PATH-}:" in *":$HOME/.nix-profile/bin:"*) ;; *) PATH="$HOME/.nix-profile/bin${PATH:+:$PATH}" ;; esac
export PATH
