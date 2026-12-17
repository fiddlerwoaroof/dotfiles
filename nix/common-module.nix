{
  alejandra-pkgs,
  fwoar-pkgs,
  pkgs,
  pkgs-unstable,
  system,
  ...
}: {
  programs = {
    home-manager = {enable = true;};
  };
  home.packages = [
    alejandra-pkgs.default
    fwoar-pkgs.gsed
    fwoar-pkgs.zenburn
    fwoar-pkgs.cls
    fwoar-pkgs.tt
    pkgs.clojure
    pkgs.coreutils-prefixed
    pkgs.difftastic
    pkgs.direnv
    pkgs.dolt
    pkgs.dtach
    pkgs.ecl
    pkgs.envsubst
    pkgs.exiftool
    pkgs.gawk
    pkgs.gnumake
    pkgs-unstable.gnuplot
    pkgs.graphviz
    pkgs.groff
    pkgs.htop
    pkgs.jq
    pkgs.lorri
    pkgs.mergiraf
    pkgs.mosh
    pkgs.ncdu
    pkgs.pandoc
    pkgs.pkg-config
    pkgs.ripgrep
    (pkgs.sbcl.overrideAttrs (_: {
      enableFeatures = [
        "sb-thread"
        "sb-core-compression"
        "sb-simd"
        "sb-xref-for-internals"
        "sb-after-xc-core"
        "sb-doc"
      ];
    }))
    pkgs.shellcheck
    pkgs.sops
    pkgs.texinfoInteractive
    pkgs.tree
    pkgs.universal-ctags
    pkgs.uv
    pkgs.vim
    pkgs.visidata
    (pkgs.zsh
      // {
        meta =
          pkgs.zsh.meta
          // {
            outputsToInstall = pkgs.zsh.meta.outputsToInstall ++ ["info" "doc"];
          };
      })
  ];
}
