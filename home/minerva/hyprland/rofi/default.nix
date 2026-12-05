{
  pkgs,
  lib,
  ...
}: {
  # home.packages = with pkgs; [kdePackages.breeze-icons];
  programs.rofi = {
    enable = true;
    theme = lib.mkForce ./catppuccin-macchiato.rasi;
    package = pkgs.rofi;

    settings = {
      show-icons = true;
      case-sensitive = false;
      display-drun = "   Apps ";
      drun-display-format = "{icon} {name}";
      sidebar-mode = true;
      border-radius = 10;
      # icon-theme = "Breeze-Dark";

      modes = "drun,run";
      location = 0; # this means center btw
      font = "Iosevka Comfy 16";
    };
  };
}
