{
  config,
  lib,
  pkgs,
  ...
}:
with pkgs.unstable.commonutils;
with config.navigation.bookmarks.workspaces;
with lib;
let
  cfg = config.pim.core;
  user = config.attributes.mainUser.name;
in {
  options = {
    pim.core = {
      enable = mkOption {
        type = types.bool;
        default = false;
        description = "Whether to enable core PIM setup";
      };
      emacs.automation.enable = mkOption {
        type = types.bool;
        default = false;
        description = "Whether to enable Emacs packages like Hyperbole/EEV/ifany";
      };
      wm.enable = mkOption {
        type = types.bool;
        default = false;
        description = "Whether to enable WM keybindings.";
      };
    };
  };

  config = mkMerge [
    (mkIf (cfg.enable) {
      home-manager.users."${user}" = {
        home.packages = with pkgs; [
          duckdb # TODO: npkg#duckdb / https://duckdb.org/: add some handy userland harness around it, namely `yazi`-related
        ];
      };
    })
    (mkIf (cfg.enable && cfg.emacs.automation.enable) {
      ide.emacs.core.config = readSubstituted config inputs pkgs [ ./subst/hyperbole.nix ] [ ./elisp/pim.el ];
    })
    (mkIf (cfg.enable && cfg.wm.enable) {
      wmCommon.keybindings.entries = lib.optionals config.navigation.bookmarks.enable [
        (goLocalDebugKeybinding config.dev.golang.goPath config.attributes.debug.useLocalGoBinaries {
          key = [ "e" ];
          cmd = "go#projects open --path ${wsRoot roots "github"}/edrx/eev";
          mode = "dev";
        })
      ];
    })
    (mkIf (cfg.enable && config.navigation.bookmarks.enable) {
      navigation.bookmarks.entries = {
        "hyperbole-site" = {
          desc = "GNU Hyperbole site";
          url = "https://www.gnu.org/software/hyperbole/";
          browseWith = appBrowserCmd config.attributes.browser.default.traits;
        };
        "hyperbole-man" = {
          desc = "GNU Hyperbole manual";
          url = "https://www.gnu.org/software/hyperbole/man/hyperbole.html";
          browseWith = appBrowserCmd config.attributes.browser.default.traits;
        };
      };
    })
    (mkIf (cfg.enable && config.completion.expansions.enable) {
      completion.expansions.espanso.matches = {
        pim_core = {
          matches = [
            {
              trigger = ":dt";
              replace = "{{curdate}}";
              vars = [
                {
                  name = "curdate";
                  type = "date";
                  params = { format = "%F"; };
                }
              ];
            }
          ];
        };
      };
    })
  ];
}
