{
  config,
  lib,
  pkgs,
  ...
}:
with pkgs.unstable.commonutils;
with lib;
let
  cfg = config.navigation.bookmarks;
in {
  options = {
    navigation.bookmarks = {
      enable = mkOption {
        type = types.bool;
        default = false;
        description = "Whether to enable bookmarking functionality";
      };
      separator.fields = mkOption {
        type = types.str;
        default = " | ";
        description = "Bookmarks field separator";
      };
      separator.tags = mkOption {
        type = types.str;
        default = ":";
        description = "Bookmarks tags separator";
      };
      entries = mkOption {
        type = types.attrs;
        default = {};
        description = "Bookmarks data";
      };
      workspaces.roots = mkOption {
        type = types.attrs;
        default = {};
        description = "Various workspace roots meta";
      };
      workspaces.globalRoot = mkOption {
        type = types.str;
        default = "";
        description = "Global workspace root";
      };
      emacs.enable = mkOption {
        type = types.bool;
        default = false;
        description = "Whether to enable emacs setup";
      };
    };
  };

  config = mkMerge [
    (mkIf cfg.enable {
      assertions = [
        {
          assertion = config.workstation.systemtraits.enable;
          message = "navigation/bookmarks: must enable systemtraits maintenance.";
        }
      ];

      workstation.systemtraits.instructions = with config.navigation.bookmarks; ''
        ${lib.getExe' pkgs.redis "redis-cli"} set nav/bookmarks ${
          mkRedisJSON (localBookmarksKeyMeta cfg.entries separator.fields separator.tags)
        }
      '';
    })
  ];
}
