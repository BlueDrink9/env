{ config, pkgs, ... }@args:
  {
  programs.obsidian = {
  cli.enable = true;
  defaultSettings = {
    app = builtins.fromJSON (builtins.read_file ./obsidian_default_settings.json);

    corePlugins = {
        daily.enable = false;
      };

    communityPlugins = {
      "periodic-notes" = {
        enable = true;
        settings = {
          "daily"= {
            "folder"= "daily";
              "enabled"= true;
            };
            "weekly" = {
              "format" = "gggg-[W]ww-MMM-DD";
              "template" = "";
              "folder" = "";
              "enabled" = true;
            };
          };
        };
      };
    };
  };
}
