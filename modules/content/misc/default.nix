{
  config,
  inputs,
  lib,
  pkgs,
  ...
}:
with pkgs.unstable.commonutils;
with lib;
# npkg#clapgrep
# npkg#pipet
# nsp>recode|rep-grep|ren-find|mmv-go|ugrep
# nsp>recode npkg#recode
# nsp>rep-grep npkg#rep-grep
# nsp>ren-find npkg#ren-find
# nsp>mmv-go npkg#mmv-go
# nsp>ugrep npkg#ugrep
let
  cfg = config.content.misc;
  user = config.attributes.mainUser.name;
  timeDurations = [
    {
      label = "1 day";
      id = "1day";
    }
    {
      label = "2 days";
      id = "2days";
    }
    {
      label = "3 days";
      id = "3days";
    }
    {
      label = "4 days";
      id = "4days";
    }
    {
      label = "5 days";
      id = "5days";
    }
    {
      label = "6 days";
      id = "6days";
    }
    {
      label = "1 week";
      id = "1sweek";
    }
    {
      label = "2 weeks";
      id = "2weeks";
    }
    {
      label = "3 weeks";
      id = "3weeks";
    }
    {
      label = "4 weeks";
      id = "4weeks";
    }
    {
      label = "1 month";
      id = "1month";
    }
    {
      label = "2 months";
      id = "2months";
    }
    {
      label = "3 months";
      id = "3months";
    }
  ];
in {
  options = {
    content.misc = {
      enable = mkOption {
        type = types.bool;
        default = false;
        description = "Whether to enable miscellanuous content setup.";
      };
      emacs.enable = mkOption {
        type = types.bool;
        default = false;
        description = "Whether to enable content-related Emacs infra";
      };
      syncthing.enable = mkOption {
        type = types.bool;
        default = true;
        description = "Whether to enable Syncthing service";
      };
      mount.external = mkOption {
        type = types.str;
        default = homePrefix user "mnt/ext";
        description = "Standard path to mount external media (HDD, etc.) under";
      };
      mount.iso = mkOption {
        type = types.str;
        default = homePrefix user "mnt/iso";
        description = "Standard path to mount ISO images under";
      };
      iso.workdir = mkOption {
        type = types.str;
        default = homePrefix user "blobs/work/iso";
        description = "Path to working directory for ISO manipulations";
      };
      cdrom.dev = mkOption {
        type = types.str;
        default = "/dev/sr0";
        visible = false;
        internal = true;
        description = "CDROM device path";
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
      home-manager.users."${user}" = {
        home.packages = with pkgs; [
          unrar
          unzip
        ];
        programs.aria2 = {
          enable = true;
          settings = {
            seed-ratio = 1.0;
          };
        };
        programs.zsh.shellAliases = {
          yg = "${lib.getExe pkgs.you-get}";
        };
      };
      users.users."${user}".extraGroups = [ "cdrom" ];
    })
    (mkIf (cfg.enable && config.completion.expansions.enable) {
      completion.expansions.espanso.matches = {
        content_misc = {
          matches = [
            {
              trigger = ":fdelta";
              replace = "fd -e {{fdregex.value}} | sad {{changefrom.value}} {{changeto.value}} | ${config.attributes.gitPager.cmd}"; # nsp>fd|sad
              vars = [
                {
                  name = "fdregex";
                  type = "form";
                  params = { layout = "Search regexp: [[value]]"; };
                }
                {
                  name = "changefrom";
                  type = "form";
                  params = { layout = "change from: [[value]]"; };
                }
                {
                  name = "changeto";
                  type = "form";
                  params = { layout = "change to: [[value]]"; };
                }
              ];
            }
            {
              trigger = ":colinks";
              replace = "xidel {{sourcefile.value}} --extract '//a/@href' --output-format {{outputformat.value}} > links.log"; # nsp>xidel
              vars = [
                {
                  name = "sourcefile";
                  type = "form";
                  params = { layout = "Search root: [[value]]"; };
                }
                {
                  name = "outputformat";
                  type = "choice";
                  params = { values = [ "adhoc" "bash" "json" ]; };
                }
              ];
            }
            {
              trigger = ":ggr";
              # FIXME: unwire `bat`
              replace = "cat --paging=never (rg --files | grep -e \"\\.json\" | tv) | gron | grep {{searchterm.value}} | gron --ungron"; # nspr>gnugrep|gron|television|ripgrep|hgrep
              vars = [
                {
                  name = "searchterm";
                  type = "form";
                  params = { layout = "Search term: [[value]]"; };
                }
              ];
            }
            {
              trigger = ":fsame";
              replace = "find -L {{searchroot.value}} -samefile {{comparewith.value}}"; # nsp>findutils
              vars = [
                {
                  name = "searchroot";
                  type = "form";
                  params = { layout = "Search root: [[value]]"; };
                }
                {
                  name = "comparewith";
                  type = "form";
                  params = { layout = "Compare with: [[value]]"; };
                }
              ];
            }
            {
              trigger = ":fdnew";
              replace = "fd --change-newer-than {{changenewerthan.value}} -x rg -l \"\" '{}' | tv"; # nsp>fd|ripgrep|television|hgrep
              vars = [
                {
                  name = "changenewerthan";
                  type = "choice";
                  params = { values = timeDurations; };
                }
              ];
            }
            {
              trigger = ":fdold";
              replace = "fd --change-older-than {{changeolderthan.value}} -x rg -l \"\" '{}' | tv"; # nsp>fd|ripgrep|television|hgrep
              vars = [
                {
                  name = "changeolderthan";
                  type = "choice";
                  params = { values = timeDurations; };
                }
              ];
            }
            {
              trigger = ":uis";
              replace = "{{result.value}}";
              vars = [
                {
                  name = "result";
                  type = "choice";
                  params = {
                    values = [
                      {
                        label = "week";
                        id = "604800";
                      }
                      {
                        label = "day";
                        id = "86400";
                      }
                      {
                        label = "hour";
                        id = "3600";
                      }
                    ];
                  };
                }
              ];
            }
            {
              trigger = ":uims";
              replace = "{{result.value}}";
              vars = [
                {
                  name = "result";
                  type = "choice";
                  params = {
                    values = [
                      {
                        label = "10min";
                        id = "600000";
                      }
                      {
                        label = "week";
                        id = "604800000";
                      }
                      {
                        label = "day";
                        id = "86400000";
                      }
                      {
                        label = "hour";
                        id = "3600000";
                      }
                      {
                        label = "72hours";
                        id = "259200000";
                      }
                    ];
                  };
                }
              ];
            }
            {
              trigger = ":isofd";
              replace = "sudo dd bs={{blocksize.value}} if={{isopath.value}} of={{devicepath.value}} conv=fdatasync";
              vars = [
                {
                  name = "blocksize";
                  type = "choice";
                  params = {
                    values = [
                      "1M"
                      "2M"
                      "4M"
                    ];
                  };
                }
                {
                  name = "isopath";
                  type = "form";
                  params = { layout = "ISO path: [[value]]"; };
                }
                {
                  name = "devicepath";
                  type = "form";
                  params = { layout = "Device path: [[value]]"; };
                }
              ];
            }
            {
              trigger = ":mt";
              replace = "monolith --isolate --base-url {{baseurl.value}} --output $|$"; # nsp>monolith
              vars = [
                {
                  name = "baseurl";
                  type = "form";
                  params = { layout = "URL: [[value]]"; };
                }
              ];
            }
            {
              trigger = ":gp";
              replace = "gpick"; # nsp>gpick
            }
            {
              trigger = ":cdd";
              replace = "sudo dd if=${cfg.cdrom.dev} of=./{{isoname.value}} bs=2048 count=(isosize -d 2048 ${cfg.cdrom.dev}) status=progress";
              vars = [
                {
                  name = "isoname";
                  type = "form";
                  params = { layout = "ISO name: [[value]]"; };
                }
              ];
            }
            {
              trigger = ":mli";
              replace = "fd -e iso | tv | tee /dev/tty | xargs -I '{}' sudo mount -o loop ./{} ${cfg.mount.iso}"; # nsp>fd|television
            }
            {
              trigger = ":uli";
              replace = "sudo umount ${cfg.mount.iso}";
            }
            {
              trigger = ":mde";
              replace = "fd sd -p /dev -d 1 | tv | tee /dev/tty | xargs -I '{}' sudo mount {} ${cfg.mount.external}"; # nsp>fd|television
            }
            {
              trigger = ":ule";
              replace = "sudo umount ${cfg.mount.external}";
            }
            {
              trigger = ":fro";
              replace = "find . -name '*{{filename.value}}*'"; # nsp>findutils
              vars = [
                {
                  name = "filename";
                  type = "clipboard";
                }
              ];
            }
          ];
        };
      };
    })
    (mkIf (cfg.enable && cfg.emacs.enable) {
      ide.emacs.core.extraPackages = epkgs: [
        epkgs.elfeed
        epkgs.elfeed-goodies
        epkgs.elfeed-score
        epkgs.feed-discovery
      ];
      ide.emacs.core.config = readSubstituted config inputs pkgs [ ./subst/content.nix ] [ ./elisp/content.el ];
      home-manager.users."${user}" = {
        home.file = {
          ".emacs.d/etc/elfeed/score/score.el".text = builtins.readFile ./assets/score.el;
        };
      };
    })
    (mkIf (cfg.enable && cfg.syncthing.enable) {
      home-manager.users."${user}" = {
        services.syncthing.enable = false;
      };
    })
    (mkIf (cfg.enable && cfg.wm.enable) {
      wmCommon.wsMapping.rules = [
        {
          class = "index";
          desktop = "tools"; # [ref:desktop_tools]
          activate = true;
        }
      ];
    })
    (mkIf (cfg.enable && config.navigation.bookmarks.enable) {
      navigation.bookmarks.entries = {
        "iso-working-directory" = {
          desc = "ISO working directory";
          tags = [ "content" "misc" "iso" ];
          path = cfg.iso.workdir;
        };
        "mnt-iso" = {
          desc = "ISO well-known mount point";
          tags = [ "content" "misc" "iso" ];
          path = cfg.mount.iso;
        };
        "mnt-external" = {
          desc = "External HDD well-known mount point";
          tags = [ "content" "misc" "ext" ];
          path = cfg.mount.external;
        };
        "mnt-external-fhs" = {
          desc = "External HDD well-known mount point";
          tags = [ "content" "misc" "ext" "fhs" ];
          path = "/run/media/${user}";
        };
        "sandbox-dir" = {
          desc = "System-wide user's datastore for various activities";
          tags = [ "content" "misc" "temp" ];
          path = homePrefix user "workspace/sandbox";
        };
      };
    })
  ];
}
