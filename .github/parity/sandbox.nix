# Two derivations that fail unless their builders run in nova-nix's sandbox as
# a Linux release makes it: `confined` sees the sandbox's build directory,
# and `connected`, a fixed output, a network namespace of its own that has
# the interface pasta gives one, `eth0`.  A process of the runner's init system
# listens on a socket below /run/systemd, which /proc/net/unix lists in the
# host's network namespace alone.  The shell is the one program the sandbox
# holds.
let
  shell =
    name: script: attrs:
    derivation (
      {
        inherit name;
        system = builtins.currentSystem;
        builder = "/bin/sh";
        args = [
          "-euc"
          script
        ];
      }
      // attrs
    );
in
{
  confined = shell "parity-confined" ''
    [ "$NIX_BUILD_TOP" = /build ]
    echo confined > "$out"
  '' { };
  connected =
    shell "parity-connected"
      ''
        while read -r line; do
          case $line in
            */run/systemd/*) echo "in the host's network namespace: $line"; exit 1 ;;
          esac
        done < /proc/net/unix
        connected=
        while read -r name rest; do
          case $name in
            eth0:*) connected=yes ;;
          esac
        done < /proc/net/dev
        [ -n "$connected" ] || { echo "no interface of pasta's"; exit 1; }
        echo connected > "$out"
      ''
      {
        outputHashAlgo = "sha256";
        outputHashMode = "flat";
        outputHash = builtins.hashString "sha256" "connected\n";
      };
}
