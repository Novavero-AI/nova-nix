# Put nova-nix's programs and then those of your profile on PATH, for an
# install for every user.  A file of fish's conf.d reads this one, so it sets
# PATH and nothing else.
if not contains -- /nix/var/nova-nix/bin $PATH
    set -gx PATH /nix/var/nova-nix/bin $PATH
end
if not contains -- "$HOME/.nix-profile/bin" $PATH
    set -gx PATH "$HOME/.nix-profile/bin" $PATH
end
