{pkgs, ...}: let
  lib = pkgs.lib;
  hp = pkgs.stdenv.hostPlatform;
in {
  home = {
    packages =
      [
        pkgs.age
        pkgs.awscli2
        pkgs.cachix
        pkgs.curl
        pkgs.cvs
        pkgs.direnv
        pkgs.gron
        pkgs.libssh2
        pkgs.lorri
        pkgs.ncdu
        pkgs.nix
        pkgs.openssl.bin
        pkgs.openssl.dev
        pkgs.openssl.out
        pkgs.pass
        pkgs.sqlite
        pkgs.sqlite.dev
        pkgs.sqlite.out
        pkgs.visidata
        pkgs.zeromq
      ]
      ++ lib.optionals hp.isDarwin [
      ]
      ++ lib.optionals hp.isLinux [
        pkgs.cmucl_binary
        pkgs.glibcLocales
      ]
      ++ (with pkgs; [
        ccl
        ecl
        #gcl
        #cmucl_binary
        nixpkgs-fmt
      ]);
  };
}
