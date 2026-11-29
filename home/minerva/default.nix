{
  pkgs,
  inputs,
  ...
}: {
  imports = [
    ./librewolf.nix
    ./chromium.nix
    ./fhs.nix
    ./hyprland
  ];

  home.packages = [
    pkgs.nvibrant-git

    pkgs.xivlauncher
    pkgs.nvtopPackages.full
    pkgs.deadlock-mod-manager

    pkgs.pokemmo-installer

    pkgs.r2modman
    inputs.nixpkgs-unstable.legacyPackages.${pkgs.stdenv.hostPlatform.system}.gale
  ];
}
