# libgcc_eh.a, the archive rustc's link line names with -lgcc_eh when the
# standard library is linked statically, for the unwinder that panics and
# catch_unwind run on.
#
# gcc-native-x86_64 is configured --disable-shared, so it installs no
# libgcc_eh.a: the unwinder is members of its libgcc.a.  This archive holds
# the members that a shared libgcc build for MinGW-w64 puts in its
# libgcc_eh.a: the SEH exception model's unwind-seh.o, unwind-sjlj.o and
# unwind-c.o, and the win32 thread model's gthr-win32-thread.o.  unwind-seh.o
# holds the unwinder the standard library calls.  emutls.o, which
# such a build puts there as well, is not unwinding code and stays in
# libgcc.a, which rustc's link line names after libgcc_eh.a, so references
# to it resolve there.  If the ladder's GCC comes to build libgcc shared, it
# installs libgcc_eh.a itself and this goes.
#
# It is built by busybox-w32's sh with the ar of binutils-native-x86_64,
# and no stdenv.
{
  busybox-w32,
  binutils-native-x86_64,
  gcc-native-x86_64,
}:
let
  inherit (builtins.parseDrvName gcc-native-x86_64.name) version;
  triple = "x86_64-w64-mingw32";
in
derivation {
  name = "libgcc-eh-${version}";
  system = "x86_64-windows";
  builder = "${busybox-w32}/bin/busybox.exe";
  args = [
    "sh"
    (builtins.toFile "libgcc-eh.sh" ''
      set -e
      # The builder spells the store C:\nix\store, and ar is run by its path.
      ar=$(printf '%s\n' "$ar" | sed 's|\\|/|g')
      mkdir -p "$out/lib"
      "$ar" x "$libgcc" $members
      "$ar" rcD "$out/lib/libgcc_eh.a" $members
    '')
  ];
  ar = "${binutils-native-x86_64}/bin/ar.exe";
  libgcc = "${gcc-native-x86_64}/lib/gcc/${triple}/${version}/libgcc.a";
  members = [
    "unwind-seh.o"
    "unwind-sjlj.o"
    "unwind-c.o"
    "gthr-win32-thread.o"
  ];
}
