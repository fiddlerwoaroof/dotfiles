{
  pkgs,
  lib,
  ...
}: {
  home = {
    packages =
      [
        pkgs.openssl.bin
        pkgs.openssl.out
        pkgs.openssl.dev
        pkgs.awscli2
        pkgs.cachix
        pkgs.curl
        pkgs.cvs
        pkgs.direnv
        pkgs.glibcLocales
        pkgs.gron
        pkgs.libssh2
        pkgs.lorri
        pkgs.ncdu
        pkgs.nix
        pkgs.pass
        pkgs.sqlite
        pkgs.sqlite.dev
        pkgs.sqlite.out
        pkgs.visidata
        pkgs.zeromq
      ]
      ++ lib.optionals (builtins.trace pkgs.stdenv.hostPlatform.isDarwin pkgs.stdenv.hostPlatform.isDarwin) [
        pkgs.age
      ]
      ++ (with pkgs; [
        ccl
        ecl
        #gcl
        cmucl_binary
        nixpkgs-fmt
      ]);
  };
}
