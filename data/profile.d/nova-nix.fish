# Put the programs of your profile and then nova-nix's own on PATH.  A file of
# fish's conf.d reads this one, so it sets PATH and nothing else.
if not contains -- "$HOME/.nova-nix/bin" $PATH
    set -gx PATH "$HOME/.nova-nix/bin" $PATH
end
if not contains -- "$HOME/.nix-profile/bin" $PATH
    set -gx PATH "$HOME/.nix-profile/bin" $PATH
end
