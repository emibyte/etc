{
  pkgs,
  config,
  ...
}: {
  programs.firefox = {
    enable = true;
    package = pkgs.firefox-bin;

    # NOTE(emi): 26.05 change default value to what it will be in the future
    configPath = "${config.xdg.configHome}/mozilla/firefox";

    profiles = let
      common = {
        extensions.force = true;
        search = {
          default = "ddg";
          force = true;
          privateDefault = "ddg";
        };
        settings = {
          "browser.startup.page" = 3;
          "browser.aboutConfig.showWarning" = false;
          "browser.newtabpage.activity-stream.feeds.section.highlights" = false;
          "browser.newtabpage.activity-stream.feeds.section.topstories" = false;
          "browser.newtabpage.activity-stream.feeds.snippets" = false;
          "browser.newtabpage.activity-stream.feeds.topsites" = false;
          "browser.newtabpage.activity-stream.showSearch" = false;
        };
      };
    in {
      emi =
        common
        // {
          id = 0;
          isDefault = true;
        };
      emistudy = common // {id = 1;};
    };
  };

  xdg.desktopEntries.firefox-study = {
    name = "Firefox (second)";
    genericName = "Web browser";
    exec = "firefox -P emistudy --name firefox-second %U";
    icon = "firefox";
    categories = ["Network" "WebBrowser"];
    settings.StartupWMClass = "firefox-second";
  };

  stylix.targets.firefox.enable = true;
  # stylix.targets.firefox.firefoxGnomeTheme.enable = true;
  stylix.targets.firefox.profileNames = ["emi" "emistudy"];
  stylix.targets.firefox.colorTheme.enable = true;
}
