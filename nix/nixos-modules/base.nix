# Base system profile for every machine, including the installer ISO: tooling,
# nix settings, nixpkgs pinned to the dotfiles input, the primary user and SSH
# setup, Tailscale and the node exporter. Nothing here is optional.
{nixpkgs}: {
  lib,
  pkgs,
  ...
}: let
  user = "edwlan";
  # SSH user certificate authorities trusted by sshd. Any user certificate
  # signed by one of these CAs with a matching principal may log in without its
  # public key being pre-registered; this is what lets the primary user reach a
  # freshly installed machine out of the box.
  trustedUserCAKeys = pkgs.writeText "fwoar-trusted-user-ca-keys.pub" ''
    ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIH5XSJGJ5poII9t+FEnhqoNhtHtv0AqsgMJJJ1866lND 2020-11-23
    ssh-mldsa44-ed25519 AAAAE3NzaC1tbGRzYTQ0LWVkMjU1MTkAAAVAQ0UjftZQ8W62QDjVpxqkus1F0jHYuvwq/3aqgmVmbvJeoPaohmdfQ97qANa4fko+aQdJJC8P3iDr39TC0E95C3HpDqyOJFjZlBmKclvBJJZPsc4W5P9kdKJifwpBacoXgtsLlTia424eChl2fkc+xDzQXNXYGzUALLUCDLH/u7f9k6MYusVe7G6E16PheHZ4iRwNt7L18SHqQQdYAYiGT5WSstfsrB1rlfIdiuZcVDzw3JvLKJd7A4wu4FeP+O9ve+wJO75ITscGMgcWLGRMNZ6uSVQBynwntwaau3ddekYinSph8U1qtl8DShmYfjVvzsJNEBvpa+5rLS67H0OnzgzMRBduS/UKgdBFDW/DP4ccudxTyTfhj6omvPybJZ/6fiZuhNU+N4GD2OxLxrwmMMa5N45lZDwZqQIaNNxVn2TuwVjyTguzmGz3Cak9wy54El3WzG9XbSmX0mG5ZKswCuX5qg70ar6Yj625TxgbR2sKYYXdUvh77i66Boc49u0CAidn53mh3rfWu0mT8DmUwHWjNREJCB5Qc09oufK+aBMFLssRNDqbTZ8JMwFvopvJs2HWTLhijHIZApVxOwjg4/GhCXEXQ0soDJKL3qukQ89cnQNfRXBRkWpZdThOgQIq/V5132NhrlxWk7/oUMcRIFCro0XX0VHQ4ASXdqebWnQlcH/aV0LBaoXuUks7LefIFpA0gfupI8rxjbb00nIuPUW5ng+XTslQUSZkF9ws2FFnFUWBI7mVbL1mddjcGUmPm4/nZB7HAUz0VtvzcBOHU+eHQm6tn+Uu5MX+D7Fv5dMIUXgUol+0C3O3Re/lXOe4m9HcZ+xsYuIFzcu03Ekx+jk/IZHLcO57S/nFq32qWDNr70RpQXOxNHGNNkO+UKl7yRklphpmjtLVLTXLJpGMDtT70PZwB9wDTZJS+HvYE/qocsdTbc0BDYY3jhgtMUn6B06pq1IoBIPa9E0SZPutk4QL489DKz2R/U01U4h/+l3ugUyjycrU/ahnRcCfzcbcd4kUidp7iwFcojvEQ7//lUcbvlbsvV8Ovl0kZ1JlzPDPben0bm+NMRf8BMY7Johng1eNYxm23gqcivIB1hfrnNZ9HNtyXNFVwYo7GpMCGn5u6ftg273murITi0I6SwoCkjt1Mcf4GcRmLD5d3asJVvam4D91L56JlBUwPPMtEgsBJEGfK9ozzqvngZsqMU1Oe0ZN7EYz7B+23QhVTLrIu0sSHitAHJ0l48otvSJXpmrtyDtSo1hWRbbumscXb+XvKkwxkclnZR2sMHiwSW5OGn/y8pPnGPuoIWhvOr8y5oAbwzVprydOBDZp2mBriqCeVCr/VJquv9oL9IXWC9lHK0g9RZTYOUNefa6dXqvZrJKBVTkiEufAR5X8BYRMdF25lSq0OmREQm6BdeV4cXtQKs3MQQl6+peP/0R3NgTj09Bdnfd0Bjgy7dum37G3pxvym928iJHeN3CNXqwIfN9EUF2h/xkYwl3KHz0d0G95XJWkUIU/90k6BKxYlocml/P8SAfW8T6ie0TPuDpINT0rGeQqIkpRVr1Mvs0MUbUAXg5UQXwwDGQ2wAhWnyyferfY+phmnMS00Ecu9SeGm4TT7KTrAk8sVszBbObllt+FnnWV0/qE7gMsbDjnTx0gxj8+Wa92A1dEwuKUWvJEapcq30JkrAY7nuwacaPRy2Vjp/Oj/50f4mRvNBWyO9WhSn9Y9QBlo/DQSdv3200D/ZMGbb6Ba3GSf8Kx+v2d/Wbt9X90r4N5jVAd+RDxFYd6x5wr 2026-12-02
  '';
in {
  nix.settings = {
    experimental-features = ["nix-command" "flakes"];
    substituters = [
      "https://cache.nixos.org"
      "https://fwoar-greenhouse.cachix.org"
      "https://hercules-ci.cachix.org"
      "https://latex-sample.cachix.org"
      "https://nix-community.cachix.org"
      "https://siuta.cachix.org"
    ];
    trusted-public-keys = [
      "fwoar-greenhouse.cachix.org-1:OSOY4mJ0TIscoZsGZjX0Y0IFQCjUoBYFQpQdDGGE/iM="
      "fwoar-greenhouse.cachix.org-1:iQ+rkqzBJOebBlwcRyvctq3oZHoDBz5x9qHqWC7n9rg="
      "hercules-ci.cachix.org-1:ZZeDl9Va+xe9j+KqdzoBZMFJHVQ42Uu/c/1/KMC5Lw0="
      "latex-sample.cachix.org-1:wyrXgr9qt1PcnWdBbmyMpkRvl0Z1doFe+/ssbzz3OJw="
      "siuta.cachix.org-1:aNWNdZez5khiQkgPeU64P9x4T3DHT5gw6VsPWvAYE20="
      "cache.nixos.org-1:6NCHdD59X431o0gWypbMrAURkbJ16ZPMQFGspcDShjY="
      "nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs="
    ];
  };

  # Keep the store from growing without bound: drop profile generations older
  # than 30 days and anything unreachable weekly, and hard-link duplicates.
  nix.gc = {
    automatic = true;
    dates = "weekly";
    options = "--delete-older-than 30d";
  };
  nix.optimise.automatic = true;

  # `<nixpkgs>` and `nixpkgs#…` both resolve to the dotfiles nixpkgs input.
  # Stateful channels are disabled so nothing else can shadow or drift from it.
  environment.etc."channels/nixpkgs".source = nixpkgs.outPath;
  nix.channel.enable = false;
  nix.nixPath = ["nixpkgs=/etc/channels/nixpkgs"];
  nix.registry.nixpkgs.flake = nixpkgs;

  documentation = {
    man.enable = true;
    info.enable = true;
  };

  environment.systemPackages = with pkgs; [
    alejandra
    dmidecode
    file
    findutils
    gitFull
    htop
    lm_sensors
    lsof
    man-pages
    man-pages-posix
    nvme-cli
    pciutils
    smartmontools
    sops
    vim
    wget
  ];

  programs = {
    nix-ld.enable = true;
    vim.enable = true;
    zsh.enable = true;
  };
  users.defaultUserShell = pkgs.zsh;

  time.timeZone = lib.mkDefault "America/Los_Angeles";
  i18n.defaultLocale = lib.mkDefault "en_US.UTF-8";

  services.openssh = {
    enable = lib.mkDefault true;
    settings = {
      PasswordAuthentication = lib.mkDefault false;
      KbdInteractiveAuthentication = lib.mkDefault false;
      PermitRootLogin = lib.mkDefault "no";
      # Post-quantum hybrid key exchange only: drop the classical curve25519
      # and DH fallbacks from the NixOS default list. Clients need OpenSSH
      # >= 9.0 (sntrup) or >= 9.9 (mlkem), or they can't connect.
      KexAlgorithms = lib.mkDefault [
        "mlkem768x25519-sha256"
        "sntrup761x25519-sha512"
        "sntrup761x25519-sha512@openssh.com"
      ];
    };
    extraConfig = ''
      TrustedUserCAKeys ${trustedUserCAKeys}
    '';
  };

  users.users.${user} = {
    isNormalUser = true;
    extraGroups = ["wheel"];
    shell = pkgs.zsh;
  };

  services.tailscale.enable = true;

  services.prometheus.exporters.node = {
    enable = true;
    port = 9100;
    openFirewall = true;
    enabledCollectors = ["hwmon" "drm" "systemd"];
  };
}
