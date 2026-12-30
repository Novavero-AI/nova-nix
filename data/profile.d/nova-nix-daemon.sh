# Put nova-nix's programs and then those of your profile on PATH, for an
# install for every user.  A startup file of the system's reads this one, so it
# sets PATH and nothing else.
# shellcheck shell=sh
case ":${PATH-}:" in *":/nix/var/nova-nix/bin:"*) ;; *) PATH="/nix/var/nova-nix/bin${PATH:+:$PATH}" ;; esac
case ":${PATH-}:" in *":$HOME/.nix-profile/bin:"*) ;; *) PATH="$HOME/.nix-profile/bin${PATH:+:$PATH}" ;; esac
export PATH
