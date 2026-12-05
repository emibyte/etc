{
  pkgs,
  config,
  ...
}: {
  programs.rofi = {
    enable = true;

    package = pkgs.rofi.override {plugins = [pkgs.rofi-emoji];};
    settings = {
      font = "Fira Code 16";
      
      case-sensitive = false;
      display-drun = "Apps:";
      modes = "drun,run";
      show-icons = true;
    };
  };
    pass = {
      enable = true;
      package = pkgs.rofi-pass-wayland;
      stores = ["~/.pass"];
    };
    plugins = with pkgs; [
      rofi-bluetooth
      rofi-pulse-select
    ];
    theme = ./catppuccin-frappe.rasi;
  };
}
