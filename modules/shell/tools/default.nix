{ config, lib, pkgs, ... }:
with pkgs.unstable.commonutils;
with lib;

# <[cli json]> - <consult-ripgrep "/home/alex3rd/workspace/repos/github.com/NixOS/nixpkgs/" "CLI JSON description">
# <[ssh shell]> - <consult-ripgrep "/home/alex3rd/workspace/repos/github.com/NixOS/nixpkgs/" "ssh shell description">
# npkg#x4

# nsp>broot|each|gron|htmlq|jc|jj|jp|jless|jqp|lfs|miller|moreutils|pipe-rename|sd|up|pup
# nsp>broot npkg#broot
# nsp>each npkg#each
# nsp>gron npkg#gron
# nsp>htmlq npkg#htmlq
# nsp>jc npkg#jc
# nsp>jj npkg#jj
# nsp>jp npkg#jp
# nsp>jless npkg#jless
# nsp>jqp npkg#jqp
# nsp>lfs npkg#lfs
# nsp>miller npkg#miller
# nsp>moreutils npkg#moreutils # NOTE: see https://joeyh.name/code/moreutils/ for reference
# nsp>pipe-rename npkg#pipe-rename
# nsp>sd npkg#sd # TODO: play with it in streaming use-cases
# nsp>up npkg#up
# nsp>pup npkg#pup

let
  cfg = config.shell.tools;
  user = config.attributes.mainUser.name;
in
{
  options = {
    shell.tools = {
      enable = mkOption {
        type = types.bool;
        default = false;
        description = "Whether to enable successors of some traditional tools like find, sed, etc.";
      };
      pager = mkOption {
        type = types.enum [ "less" "moor" ];
        default = "less";
        description = "Pager tool to use";
      };
      wm.enable = mkOption {
        type = types.bool;
        default = true;
        description = "Whether to enable WM bindings";
      };
    };
  };

  config = mkMerge [
    (mkIf cfg.enable {
      home-manager.users."${user}" = {
        programs = {
          yazi = {
            enable = true;
            enableFishIntegration = true;
            extraPackages = with pkgs; [
              imagemagick
            ];
            plugins = with pkgs.yaziPlugins; {
              jump-to-char = { package = jump-to-char; };
              toggle-pane = { package = toggle-pane; };
              zoom = { package = zoom; };
            };
            settings = {
              mgr = {
                ratio = [ 2 4 10 ];
                sort_by = "natural";
                sort_dir_first = true;
                show_hidden = true;
                mouse_events = [ "drag" ];
              };
              preview = {
                wrap = "yes";
              };
              opener = {
                edit = [{ run = "$EDITOR %s"; orphan = true; }];
                logview = [{ run = "${pkgs.lnav}/bin/lnav %s"; block = true; }];
              };
              open.prepend_rules = [
                { url = "*.log"; use = "logview"; }
              ];
            };
            keymap = {
              # NOTE: Emacs-like keybindings seem to be somehow suppressed by Kitty, so make them conditional
              mgr.prepend_keymap = [
                { on = "f"; run = "filter --smart"; }
                { on = "F"; run = "plugin jump-to-char"; desc = "Jump to the next file starting with a character"; }
                # === FIXME =====
                # { on = "="; run = "plugin zoom 1"; desc = "Zoom in the preview"; }
                # { on = "-"; run = "plugin zoom -1"; desc = "Zoom out the preview"; }
                # { on = "T"; run = "plugin toggle-pane max-preview"; desc = "Maximize or restore the preview"; }
                # ===============
                { on = [ "g" "l" "n" ]; run = "cd /tmp/lnav-user-${config.attributes.mainUser.ID}-work"; }
              ] ++ optionals (!config.shell.vt.kitty.enable) [
                { on = "<C-s>"; run = "filter --smart"; }
              ];
            };
          };
          ripgrep-all = {
            enable = true;
          };
          lsd = {
            enable = true;
            settings = {
              classic = false;
              blocks = [
                "permission"
                "user"
                "group"
                "size"
                "date"
                "name"
              ];
              color = {
                when = "auto";
              };
              date = "+%a %Y %b %d %X";
              dereference = true;
              hyperlink = "always";
              icons = {
                when = "auto";
                theme = "fancy";
                separator = " ";
              };
              layout = "grid";
              size = "default";
              sorting = {
                column = "name";
                reverse = false;
                dir-grouping = "first";
              };
              no-symlink = false;
              symlink-arrow = "⇒";
            };
          };
          bat = {
            enable = true;
            config = {
              theme = "ansi";
              pager = "less -FR";
            };
          };
          jq = {
            enable = true;
            colors = {
              null = "1;30";
              false = "0;91";
              true = "0;92";
              numbers = "0;36";
              strings = "1;96";
              arrays = "1;94";
              objects = "1;33";
              objectKeys = "1;34";
            };
          };
        };
      };

      attributes.pager.cmd = optionalString (cfg.pager == "less") "${pkgs.less}/bin/less" +
        optionalString (cfg.pager == "moor") "${pkgs.moor}/bin/moor";
      shell.core.variables = [{ PAGER = config.attributes.pager.cmd; global = true; }];
    })
    (mkIf (cfg.enable && cfg.wm.enable) {
      wmCommon.keybindings.entries = [{
        key = [ "y" ];
        cmd = appTUICmd "yazi" "${pkgs.yazi}/bin/yazi" config.attributes.vt.default.traits.terminal.wrapper.holdTemplate;
        mode = "dev";
      }];
    })

    (mkIf (cfg.enable && config.navigation.bookmarks.enable) {
      navigation.bookmarks.entries = {
        "yazi-docs" = {
          desc = "Yazi documentation";
          url = "https://yazi-rs.github.io/docs/installation/";
          browseWith = appBrowserCmd config.attributes.browser.default.traits;
        };
      };
    })
  ];
}
