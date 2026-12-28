{
  config,
  lib,
  pkgs,
  ...
}:
with pkgs.unstable.commonutils;
with lib;
# nsp>gpg-tui|mkpasswd|paperkey|passphrase2pgp|senv|ssh-to-pgp
# nsp>gpg-tui npkg#gpg-tui
# nsp>mkpasswd npkg#mkpasswd
# nsp>paperkey npkg#paperkey
# nsp>passphrase2pgp npkg#passphrase2pgp
# nsp>senv npkg#senv
# nsp>ssh-to-pgp npkg#ssh-to-pgp
let
  cfg = config.ext.security;
  user = config.attributes.mainUser.name;
  inherit (config.wmCommon) prefix;
  keepassxcObjectPath = "/keepassxc";
  messageMessageDest = "org.keepassxc.KeePassXC.MainWindow";
  mkKeepassXCDBusSendCommand = cmd: params:
    "${lib.getExe' pkgs.dbus "dbus-send"} "
    + "--print-reply "
    + "--dest=${messageMessageDest} "
    + "${keepassxcObjectPath} "
    + "${messageMessageDest}.${cmd}${lib.optionalString
      (params != []) (" " + lib.concatStringsSep " " (lib.forEach params (p: ''string:"${p}"'')))}";
in {
  options = {
    ext.security = {
      enable = mkOption {
        type = types.bool;
        default = false;
        description = "Whether to enable security tools.";
      };
      keepassxc.autostart = mkOption {
        type = types.bool;
        default = false;
        description = "Whether to start KeePassXC instance automatically with X session";
      };
      keepassxc.package = mkOption {
        type = types.nullOr types.package;
        example = "pkgs.keepassxc";
        default = pkgs.keepassxc;
        description = "KeePassXC package to use.";
      };
      keepassxc.lockCommands = mkOption {
        type = types.listOf types.str;
        default = [ (lib.getExe pkgs.keepassxc-lock) ];
        description = "KeePassXC CLI command(s) for database(s) locking";
      };
      keepassxc.unlockCommands = mkOption {
        type = types.listOf types.str;
        default = [ (lib.getExe pkgs.keepassxc-unlock) ];
        description = "KeePassXC CLI command(s) for database(s) unlocking";
      };
      keepassxc.globalAutotype = mkOption {
        type = types.attrs;
        # alejandra-disable-start
        default = {
          key = 89 /* y */;
          modifiers = 201326592 /* Ctrl + Alt */;
        };
        # alejandra-disable-end
        description = ''
          KeePassXC Global AutoType settings.

          Search Qt::Key and Qt::KeyboardModifiers for reference.
          Actual key code is better to figure out with AI :3
        '';
      };
      pinentry.package = mkOption {
        type = types.nullOr types.package;
        example = "pkgs.pinentry-gnome3";
        description = "Pinentry package to use.";
      };
      polkit.silentAuth = mkOption {
        type = types.bool;
        default = false;
        description = "Whether to allow special users to do some things without authentication.";
      };
      emacs.enable = mkOption {
        type = types.bool;
        default = false;
        description = "Whether to enable Emacs security-related setup.";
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
      assertions = [
        {
          assertion = cfg.pinentry.package != null;
          message = "security: Must select exactly one pinentry package.";
        }
      ];

      security = {
        sudo.wheelNeedsPassword = false;
        allowUserNamespaces = true;
        allowSimultaneousMultithreading = true;
        lockKernelModules = false;
        polkit.enablePkexecWrapper = true;
      };

      nixpkgs.config.packageOverrides = _: {
        keepassxc-unlock = pkgs.writeShellApplication {
          name = "keepassxc-unlock";
          text = mkKeepassXCDBusSendCommand "openDatabase" (with config.attributes.keepassxc; [
            meta."mine".path
            ''$(secret-tool lookup ${meta."mine".libsecretKV})''
          ]);
        };
        keepassxc-lock = pkgs.writeShellApplication {
          name = "keepassxc-lock";
          text = mkKeepassXCDBusSendCommand "lockAllDatabases" [];
        };
        keepassxc-startup = pkgs.writeShellApplication {
          name = "keepassxc-startup";
          runtimeInputs = with pkgs; [ keepassxc keepassxc-unlock ];
          text = ''
            keepassxc &
            sleep 1
            keepassxc-unlock
          '';
        };
        rook-serve = pkgs.writeShellApplication {
          name = "rook-serve";
          runtimeInputs = with pkgs; [];
          text = with config.attributes.keepassxc; ''
            secret-tool lookup ${meta."mine".libsecretKV} | rook serve --detach --stdin ${meta."mine".path}
          '';
        };
      };

      home-manager.users."${user}" = {
        # alejandra-disable-start
        home.packages = with pkgs; [
          gcr_4 /* Provides org.gnome.keyring.SystemPrompter*/
          libsecret
          rook-serve
        ];
        # alejandra-disable-end
        services.gnome-keyring.enable = true;
        programs.keepassxc = {
          enable = true;
          package = cfg.keepassxc.package;
          settings = {
            # ref.: https://github.com/keepassxreboot/keepassxc/blob/647272e9c5542297d3fcf6502e6173c96f12a9a0/src/core/Config.cpp#L49-L223
            General = {
              AutoGeneratePasswordForNewEntries = false;
              ConfigVersion = 2;
              MinimizeAfterUnlock = false;
            }
            // (with cfg.keepassxc.globalAutotype; {
              GlobalAutoTypeKey = key;
              GlobalAutoTypeModifiers = modifiers;
            });
            Browser = {
              Enabled = true;
              UnlockDatabase = true;
              UpdateBinaryPath = false;
            };
            GUI = {
              AdvancedSettings = true;
              ApplicationTheme = "dark";
              CompactMode = true;
              GUI_AlwaysOnTop = true;
              HidePasswords = true;
              MinimizeOnClose = true;
              MinimizeOnStartup = true;
              MinimizeToTray = true;
              ShowTrayIcon = true;
              TrayIconAppearance = "dark";
            };
            PasswordGenerator = {
              Length = 16;
              LowerCase = true;
              UpperCase = true;
              Numbers = true;
              SpecialChars = false;
            };
            Security = {
              ClearClipboard = false;
              IconDownloadFallback = true;
              LockDatabaseIdle = false;
            };
            SSHAgent = {
              Enabled = true;
              UseOpenSSH = true;
            };
          };
        };
        programs.git-credential-keepassxc = {
          enable = true;
          groups = [
            "dev.forges" #  FIXME: consider extracting to parameters/attributes
          ];
        };
        xdg.configFile."git-credential-keepassxc".text = builtins.toJSON config.attributes.keepassxc.gitCredentialsHelper.meta;
        programs.gpg = {
          enable = true;
          settings = {
            auto-key-retrieve = true;
            keyserver = "hkp://keys.openpgp.org";
            require-cross-certification = true;
            use-agent = true;
          };
        };
        home.activation = {
          killGpgAgent = {
            after = [];
            before = [ "linkGeneration" ];
            data = "${lib.getExe' pkgs.gnupg "gpgconf"} --kill gpg-agent";
          };
        };
        services.gpg-agent = {
          enable = true;
          defaultCacheTtl = 34560000;
          defaultCacheTtlSsh = 34560000;
          maxCacheTtl = 34560000;
          enableSshSupport = true;
          enableExtraSocket = true;
          extraConfig = ''
            allow-emacs-pinentry
            no-allow-loopback-pinentry
          '';
          pinentry.package = cfg.pinentry.package;
        };
      };
      workstation.lockscreen.commands.preLock = cfg.keepassxc.lockCommands;
      workstation.lockscreen.commands.postUnlock = cfg.keepassxc.unlockCommands;
      wmCommon.autostart.entries =
        [ { cmd = lib.getExe pkgs.rook-serve; } ]
        ++ optionals cfg.keepassxc.autostart [ { cmd = lib.getExe pkgs.keepassxc-startup; } ];
    })
    (mkIf (cfg.enable && cfg.wm.enable) {
      # TODO: generalize for multiple WMs
      wmCommon.wsMapping.rules = optionals (config.wm.i3.popupDuringFullscreen != "leave_fullscreen") [
        {
          class = ".*pinentry.*";
          fullscreen = true;
        }
      ];

      wmCommon.modeBindings = {
        "security" = [ prefix "s" ];
      };

      wmCommon.keybindings.entries = [
        {
          key = [ "Up" ];
          cmd = lib.getExe pkgs.keepassxc-unlock;
          mode = "security";
        }
        {
          key = [ "Down" ];
          cmd = lib.getExe pkgs.keepassxc-lock;
          mode = "security";
        }
      ];
    })
    (mkIf (cfg.enable && cfg.emacs.enable) {
      ide.emacs.core.config = builtins.readFile ./elisp/security.el;
    })
    (mkIf cfg.polkit.silentAuth {
      security.polkit.extraConfig = ''
        /* Allow users in wheel group to manage systemd units without authentication */
        polkit.addRule(function(action, subject) {
            if (action.id == "org.freedesktop.systemd1.manage-units" &&
                subject.isInGroup("wheel")) {
                return polkit.Result.YES;
            }
        });

        /* Allow users in wheel group to run programs with pkexec without authentication */
        polkit.addRule(function(action, subject) {
            if (action.id == "org.freedesktop.policykit.exec" &&
                subject.isInGroup("wheel")) {
                return polkit.Result.YES;
            }
        });
      '';
    })
    (mkIf (cfg.enable && config.completion.expansions.enable) {
      completion.expansions.espanso.matches = {
        security = {
          filter_class = "Emacs";
          matches = [
            {
              trigger = ":gpk";
              replace = "gpgconf --kill gpg-agent"; # nsp>gnupg
            }
            {
              trigger = ":gprec";
              replace = "gpg --list-only --no-default-keyring --secret-keyring /dev/null"; # nsp>gnupg
            }
            # TODO: play with "gpgconf --kill gpg-agent; # echo \"UPDATESTARTUPTTY\" | gpg-connect-agent > /dev/null 2>&1"
            {
              trigger = ":sslct";
              replace = "openssl s_client -showcerts -servername {{server.value}} -connect {{server.value}}:443 </dev/null | openssl x509 -inform pem -noout -text"; # nsp>openssl
              vars = [
                {
                  name = "server";
                  type = "form";
                  params = { layout = "Server [[value]]"; };
                }
              ];
            }
            {
              trigger = ":sslcd";
              replace = "openssl s_client -connect {{server.value}}:443 2>/dev/null | openssl x509 -dates -noout"; # nsp>openssl
              vars = [
                {
                  name = "server";
                  type = "form";
                  params = { layout = "Server [[value]]"; };
                }
              ];
            }
          ];
        };
      };
    })
    (mkIf (cfg.enable && config.navigation.bookmarks.enable) {
      navigation.bookmarks.entries = {
        "kpxc-docs" = {
          desc = "KeePassXC documentation";
          url = "https://keepassxc.org/docs/KeePassXC_GettingStarted";
          browseWith = appBrowserCmd config.attributes.browser.default.traits;
        };
      };
    })
  ];
}
