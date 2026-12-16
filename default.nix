let
  pkgs = import (fetchTarball "https://github.com/NixOS/nixpkgs/tarball/nixos-26.05") {};
in {
  aeternityEnv = pkgs.gcc13Stdenv.mkDerivation {
    name = "aeternity";
    ## required to compile the C parts of cuckoo
    hardeningDisable = [ "format" ];
    ## some dependencies still declare a cmake minimum version below 3.5
    CMAKE_POLICY_VERSION_MINIMUM = "3.5";
    nativeBuildInputs = [ pkgs.cmake ];
    buildInputs = [
      ## base
      pkgs.stdenv
      ## erlang
      pkgs.erlang_28
      ## crypto
      pkgs.libsodium
      ## rocksdb build deps
      pkgs.automake
      pkgs.autoconf
      pkgs.libtool
      pkgs.which
      ## emcl's dependencies
      pkgs.gmp
    ];
    ## required to start the node locally
    shellHooks = ''
      ulimit -n 24576
    '';
  };
}
