{ config, lib, pkgs, ... }:
with pkgs.unstable.commonutils;
with lib;

let
  cfg = config.content.ebooks;
  user = config.attributes.mainUser.name;
  nurpkgs = pkgs.unstable.nur.repos.wiedzmin;
in
{
  options = {
    content.ebooks = {
      enable = mkOption {
        type = types.bool;
        default = false;
        description = "Whether to enable ebooks infrastructure.";
      };
      extensions.primary = mkOption {
        type = types.listOf types.str;
        default = [ "pdf" "djvu" "epub" ];
        description = "Main ebook file extensions to consider.";
      };
      extensions.secondary = mkOption {
        type = types.listOf types.str;
        default = [ "mobi" "fb2" ];
        description = "Auxiliary ebook file extensions, mostly for timetracking at the moment.";
      };
      emacs.pdf-tools.enable = mkOption {
        type = types.bool;
        default = false;
        description = "Whether to enable `pdf-tools` emacs-native reader";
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
      fileSystems."${config.services.syncthing.dataDir}/bookshelf" = {
        device = homePrefix user "bookshelf";
        fsType = "none";
        options = [ "bind" ];
      };
      systemd.user.services = builtins.listToAttrs (forEach (localPathsByType "ebooks" config.navigation.bookmarks.entries) (root:
        let
          token = concatStringsSep "-" (takeLast 2 (splitString "/" root));
        in
        {
          name = "update-ebooks-${token}";
          value = {
            description = "Update ${token} contents";
            after = [ "graphical-session-pre.target" ];
            partOf = [ "graphical-session.target" ];
            wantedBy = [ "graphical-session.target" ];
            path = [ pkgs.bash ];
            serviceConfig = {
              Type = "simple";
              WorkingDirectory = root;
              ExecStart = "${lib.getExe pkgs.watchexec} -r --exts ${
                concatStringsSep "," cfg.extensions.primary
              } -- ${lib.getExe' nurpkgs.toolbox "collect"} --root ${root} --exts ${
                concatStringsSep "," cfg.extensions.primary
              } --key content/${token}/ebooks";
              StandardOutput = "journal";
              StandardError = "journal";
            };
          };
        }));
      pim.timetracking.rules = mkArbttTitleRule [ ".*papers/.*" ] "ebooks:papers" + "\n"
        + mkArbttPrefixedTitlesRule (with cfg.extensions; primary ++ secondary) "read:";
      home-manager.users."${user}" = {
        xdg.mimeApps.defaultApplications = mapMimesToApp config.attributes.mimetypes.ebook "org.pwmt.zathura.desktop";
        home.packages = with pkgs; [ djview djvulibre ];
        programs.zathura = {
          enable = true;
          options = {
            pages-per-row = 1;
            selection-clipboard = "clipboard";
          };
        };
      };
      attributes.ebookreader.default.cmd = lib.getExe pkgs.zathura;
      attributes.ebookreader.default.windowClass = [ "Zathura" ];
      shell.core.variables = [{ TB_EBOOKS_READER_COMMAND = config.attributes.ebookreader.default.cmd; global = true; }];
    })
    (mkIf (cfg.enable && cfg.emacs.pdf-tools.enable) {
      ide.emacs.core.extraPackages = epkgs: [
        epkgs.pdf-tools
        epkgs.nov
      ];
      ide.emacs.core.config = builtins.readFile ./elisp/ebooks.el;
    })
    (mkIf (cfg.enable && cfg.wm.enable) {
      wmCommon.keybindings.entries = [{
        key = [ "b" ];
        cmd = "${lib.getExe' nurpkgs.toolbox "insight"} ebooks";
        mode = "select";
        leaveFullscreen = true;
      }];
    })
  ];
}
