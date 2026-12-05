{
  pkgs,
  lib,
  ...
}: {
  programs.chromium = {
    enable = true;
    package = pkgs.chromium.override {enableWideVine = true;};
    commandLineArgs = [
      "--gtk-version=4"

      "--ozone-platform-hint=auto"
      "--ozone-platform=wayland"

      "--no-default-browser-check"
      "--no-first-run"
      "--disable-breakpad"
      "--no-pings"
      "--component-updater=require_encryption"
      "--extension-content-verification=enforce_strict"

      "--enable-features=${lib.concatStringsSep "," [
        "PartitionVisitedLinkDatabase"
        "StrictOriginIsolation"
      ]}"

      "--disable-features=${lib.concatStringsSep "," [
        "AutofillServerCommunication"
        "OptimizationHintsFetching"
        "MediaEngagementBypassAutoplayPolicies"
        "PreloadMediaEngagementData"
      ]}"
    ];
  };
}
