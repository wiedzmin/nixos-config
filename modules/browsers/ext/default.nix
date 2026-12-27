{
  config,
  lib,
  pkgs,
  ...
}:
with pkgs.unstable.commonutils;
with lib;
let
  cfg = config.browsers.ext;
  user = config.attributes.mainUser.name;
  nurpkgs = pkgs.unstable.nur.repos.wiedzmin;
  inherit (config.wmCommon) prefix;
in {
  options = {
    browsers.ext = {
      enable = mkOption {
        type = types.bool;
        default = false;
        description = ''
          Whether to enable navigation infra.
        '';
      };
      emacs.enable = mkOption {
        type = types.bool;
        default = false;
        description = ''
          Whether to enable customized navigation for Emacs.
        '';
      };
      emacs.browseUrlSetup = mkOption {
        type = types.lines;
        default = '''';
        visible = false;
        internal = true;
        description = "Specialized `browse-url` package setup";
      };
      wm.enable = mkOption {
        type = types.bool;
        default = false;
        description = "Whether to enable WM keybindings.";
      };
      psd.enable = mkOption {
        type = types.bool;
        default = true;
        description = "Whether to enable `profile-sync-daemon`";
      };
    };
  };

  config = mkMerge [
    (mkIf cfg.enable {
      assertions = [
        {
          assertion = config.ext.networking.vpn.enable;
          message = "browsers/core: must enable vpn functionality.";
        }
        {
          assertion = config.workstation.systemtraits.enable;
          message = "browsers/core: must enable systemtraits maintenance.";
        }
      ];

      workstation.systemtraits.instructions = with config.navigation.bookmarks; ''
        ${lib.getExe' pkgs.redis "redis-cli"} set nav/webjumps ${
          mkRedisJSON (webjumpsMeta entries separator.fields separator.tags)
        }
        ${lib.getExe' pkgs.redis "redis-cli"} set nav/searchengines ${
          mkRedisJSON (searchenginesMeta entries separator.fields separator.tags)
        }
      '';

      pim.timetracking.rules =
        mkArbttProgramRule (with config.attributes.browser; [ default.traits.wmClass fallback.traits.wmClass ]) "activity:web"
        + "\n"
        + mkArbttBrowserTitleRule [ "Gmail" ] "web:email" config.attributes.browser
        + "\n"
        + mkArbttBrowserTitleRule [ "Google" "DuckDuckGo" ] "web:search" config.attributes.browser
        + "\n"
        + mkArbttBrowserTitleRule [ "wikipedia" ] "site:wikipedia" config.attributes.browser;

      home-manager.users."${user}".services.psd.enable = cfg.psd.enable;
    })
    (mkIf (cfg.enable && cfg.emacs.enable) {
      ide.emacs.core.config =
        config.browsers.ext.emacs.browseUrlSetup
        + builtins.readFile ./elisp/browsers-ext.el;
    })
    (mkIf (cfg.enable && cfg.wm.enable) {
      wmCommon.modeBindings = {
        "browser" = [ prefix "b" ];
      };
      wmCommon.keybindings.entries = [
        {
          key = [ prefix "slash" ];
          cmd = lib.getExe' nurpkgs.toolbox "websearch";
          mode = "root";
          leaveFullscreen = true;
        }
        {
          key = [ prefix "Shift" "slash" ];
          cmd = "${lib.getExe' nurpkgs.toolbox "websearch"} -use-fallback";
          mode = "root";
          leaveFullscreen = true;
        }
        {
          key = [ prefix "Control" "slash" ];
          cmd = "${lib.getExe' nurpkgs.toolbox "websearch"} -prompt";
          mode = "root";
          leaveFullscreen = true;
        }
        {
          key = [ prefix "Control" "Shift" "slash" ];
          cmd = "${lib.getExe' nurpkgs.toolbox "websearch"} -prompt -use-fallback";
          mode = "root";
          leaveFullscreen = true;
        }
        (goLocalDebugKeybinding config.dev.golang.goPath config.attributes.debug.useLocalGoBinaries {
          key = [ prefix "j" ];
          cmd = "go#webjumps";
          mode = "root";
        })
        (goLocalDebugKeybinding config.dev.golang.goPath config.attributes.debug.useLocalGoBinaries {
          key = [ prefix "Shift" "j" ];
          cmd = "go#webjumps -use-fallback";
          mode = "root";
        })
        (goLocalDebugKeybinding config.dev.golang.goPath config.attributes.debug.useLocalGoBinaries {
          key = [ prefix "Control" "j" ];
          cmd = "go#webjumps -copy";
          mode = "root";
        })
        {
          key = [ "c" ];
          cmd = lib.getExe' nurpkgs.toolbox "links";
          mode = "browser";
        }
      ];
    })
  ];
}
