{
  config,
  lib,
  pkgs,
  ...
}:
with pkgs.unstable.commonutils;
with lib;
let
  cfg = config.shell.vt.alacritty;
  user = config.attributes.mainUser.name;
in {
  options = {
    shell.vt.alacritty = {
      enable = mkOption {
        type = types.bool;
        default = false;
        description = "Whether to enable Alacritty.";
      };
      isDefault = mkOption {
        type = types.bool;
        default = false;
        description = "Set Alacritty as default VT";
      };
      isFallback = mkOption {
        type = types.bool;
        default = false;
        description = "Set Alacritty as fallback VT";
      };
      graphics.enable = mkOption {
        type = types.bool;
        default = false;
        description = "Whether to enable Alacritty with sixel graphics.";
      };
      package = mkOption {
        type = types.package;
        default =
          if cfg.graphics.enable
          then pkgs.alacritty-graphics
          else pkgs.alacritty;
      };
      socket = mkOption {
        type = types.str;
        default = "$XDG_RUNTIME_DIR/alacritty.sock";
        description = "IPC socket path";
      };
      traits = mkOption {
        type = types.submodule (import ../../workstation/systemtraits/xapp-traits.nix);
        description = "Alacritty application traits";
      };
      autostart = mkOption {
        type = types.bool;
        default = false;
        description = "Whether to autostart Alacritty with X session start";
      };
      wm.enable = mkOption {
        type = types.bool;
        default = false;
        description = "Whether to enable WM keybindings.";
      };
    };
  };

  config = mkMerge [
    (mkIf cfg.enable {
      shell.vt.alacritty.traits = rec {
        command = {
          binary = "${cfg.package}/bin/alacritty";
          type = "terminal";
        };
        terminal.wrapper.template = "${command.binary} --title $title -e sh -c $command";
        terminal.wrapper.holdTemplate = "${command.binary} --hold --title $title -e sh -c $command";
        terminal.bare.template = "${command.binary}";
        wmClass = [ "Alacritty" "Alacritty" ];
      };

      fonts = { packages = with pkgs; [ powerline-fonts ]; };

      nixpkgs.config.packageOverrides = _: {
        alacritty_exec = pkgs.writeShellApplication {
          name = "alacritty_exec";
          runtimeInputs = with pkgs; [ cfg.package ];
          text = ''
            alacritty --title "$1" --command "$2"
          '';
        };
      };

      pim.timetracking.rules =
        mkArbttProgramTitleRule [ (appWindowClass cfg.traits) ]
        [ "(?:~|home/${user})/workspace/repos/([a-zA-Z0-9]*)/([a-zA-Z0-9]*)/([a-zA-Z0-9]*)/" ] "project:$1-$2-$3";

      shell.core.variables = [
        { TERMINAL = cfg.traits.command.binary; global = true; }
        { TB_TERMINAL_CMD = cfg.traits.command.binary; global = true; }
      ];
      home-manager.users."${user}" = {
        home.packages = with pkgs; [ ueberzugpp ];
        programs.alacritty = {
          enable = true;
          settings = {
            env = {
              LESS = "-SRXF";
              TERM = "xterm-256color";
            };
            window = {
              padding = {
                x = 2;
                y = 2;
              };
              decorations = "full";
              dynamic_title = true;
            };
            colors.draw_bold_text_with_bright_colors = true;
            bell = {
              animation = "EaseOutExpo";
              duration = 0;
            };
            mouse.bindings = [
              {
                mouse = "Middle";
                action = "PasteSelection";
              }
            ];
            selection = { semantic_escape_chars = '',│`|:"' ()[]{}<>''; };
            cursor = { style = "Beam"; };
            general.live_config_reload = true;
          };
        };
      };
      workstation.input.keyboard.xremap.config = {
        keymap = [
          {
            name = "${appName cfg.traits}";
            application = { only = "${appWindowClass cfg.traits}"; };
            remap = {
              "C-x" = {
                remap = {
                  "k" = "C-d";
                };
              };
              "F2" = {
                remap = {
                  "k" = "Super-F12";
                };
              };
            };
          }
        ];
      };
      workstation.input.keyboard.xkeysnail.rc = ''
        define_keymap(re.compile("${appWindowClass cfg.traits}"), {
            K("C-x"): {
                K("k"): K("C-d"),
            },
            K("f2"): {
                K("k"): K("Super-f12"),
            },
        }, "${appName cfg.traits}")
      '';
      wmCommon.autostart.entries = optionals cfg.autostart [ { cmd = cfg.traits.command.binary; } ];
    })
    (mkIf (cfg.enable && cfg.isDefault) {
      assertions = [
        {
          assertion = !cfg.isFallback;
          message = "vt: alacritty: cannot be the default and fallback at the same time.";
        }
        {
          assertion = !config.shell.vt.kitty.isDefault;
          message = "vt: alacritty: there should be exactly one fallback.";
        }
      ];

      attributes.vt.default.traits = cfg.traits;

      shell.core.variables = [ { TB_DEFAULT_VT = appBareTerminalCmd cfg.traits; global = true; } ];
    })
    (mkIf (cfg.enable && cfg.isFallback) {
      assertions = [
        {
          assertion = !cfg.isDefault;
          message = "vt: alacritty: cannot be the default and fallback at the same time.";
        }
        {
          assertion = !config.shell.vt.kitty.isFallback;
          message = "vt: alacritty: there should be exactly one fallback.";
        }
      ];
      attributes.vt.fallback.traits = cfg.traits;

      shell.core.variables = [ { TB_FALLBACK_VT = appBareTerminalCmd cfg.traits; global = true; } ];
    })
  ];
}
