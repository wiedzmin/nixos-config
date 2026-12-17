{ config, inputs, lib, pkgs, ... }:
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
  genYaziBunnyHops = bookmarks:
    let
      hopKeys = lib.mapCartesianProduct
        (id: [ id.fst id.snd ])
        { fst = lib.lowerChars; snd = lib.lowerChars; };
    in
    lib.zipListsWith
      (hkey: meta: {
        key = hkey;
        path = meta.path;
      } // lib.optionalAttrs (lib.hasAttrByPath [ "desc" ] meta) {
        inherit (meta) desc;
      })
      hopKeys
      (lib.attrValues (approvedBookmarksLocal bookmarks));
  arcMimeTypes = [
    "application/*zip"
    "application/java-archive"
    "application/vnd.rar"
    "application/x-7z-compressed"
    "application/x-bzip2"
    "application/x-rar"
    "application/x-tar"
    "application/x-xz"
    "application/x-zstd"
    "application/xz"
    "application/zstd"
  ];
  arcGlobs = [
    "*tar*"
  ];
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
        home.packages = with pkgs; [
          trash-cli
        ];
        programs = {
          yazi = {
            enable = true;
            enableFishIntegration = true;
            flavors = {
              # TODO: select something for light theme
              zenburn = ../../appearance/colorschemes/zenburn/assets/zenburn.yazi;
            };
            theme = {
              flavor = {
                light = "zenburn";
                dark = "zenburn";
              };
            };
            extraPackages = with pkgs; [
              # NOTE: some plugins do not watch here for used binaries, so those ones are placed into `home.packages`
              eza
              fd
              glib
              imagemagick
              jdupes
              ouch
              ripgrep
              television
              xclip
              xdg-utils
            ];
            plugins = with pkgs.yaziPlugins; {
              # TODO: try https://github.com/hankertrix/augment-command.yazi
              # TODO: try https://github.com/jaam8/wise-enter.yazi
              # TODO: try https://github.com/AnirudhG07/custom-shell.yazi
              chmod = { package = chmod; };
              diff = { package = diff; };
              eza-preview = { package = inputs.yazi-plugin-eza-preview; setup = false; };
              faster-piper = { package = inputs.yazi-plugin-faster-piper; };
              mount = { package = mount; };
              nav-parent-panel = { package = nav-parent-panel; setup = false; };
              omni-trash = { package = omni-trash; setup = false; };
              ouch = { package = ouch; };
              pandoc = { package = inputs.yazi-plugin-pandoc; setup = false; };
              smart-paste = { package = smart-paste; };
              starship = { package = inputs.yazi-plugin-starship; setup = true; };
              sudo = { package = sudo; };
              toggle-pane = { package = toggle-pane; setup = false; };
              tv = { package = inputs.yazi-plugin-tv; setup = false; };
              ucp = { package = inputs.yazi-plugin-ucp; setup = false; };
              zoom = { package = zoom; setup = false; };
              # ===============
              bunny = {
                package = inputs.yazi-plugin-bunny;
                setup = true;
                settings = {
                  fuzzy_cmd = "tv";
                  hops = genYaziBunnyHops config.navigation.bookmarks.entries;
                };
              };
              dupes = {
                setup = true;
                package = dupes;
                settings = {
                  save_op = false;
                  profiles = {
                    interactive = {
                      args = [ "-r" ];
                    };
                    apply = {
                      args = [ "-r" "-N" "-d" ];
                      save_op = true;
                    };
                  };
                };
              };
              easyjump = {
                package = "${inputs.yazi-plugin-easyjump}/easyjump.yazi";
                setup = true;
                settings = {
                  icon_fg = "#94e2d5";
                  first_key_fg = "#45475a";
                  first_keys = config.workstation.input.core.hints.alphabet;
                  second_keys = config.workstation.input.core.hints.alphabet2;
                };
              };
              full-border = {
                package = full-border;
                setup = true;
                settings = {
                  set = "rounded";
                };
              };
              git = {
                package = git;
                setup = true;
                settings = {
                  order = 1500;
                };
              };
              gvfs = {
                package = gvfs;
                setup = true;
                settings = {
                  # NOTE: See https://github.com/boydaihungst/gvfs.yazi/blob/master/README.md for reference
                  which_keys = "1234567890qwertyuiopasdfghjklzxcvbnm";
                  password_vault = "keyring";
                };
              };
              smart-enter = {
                package = smart-enter;
                setup = true;
                settings = {
                  open_multi = true;
                };
              };
              what-size = {
                package = inputs.yazi-plugin-what-size;
                setup = true;
                settings = {
                  priority = 400;
                  LEFT = "";
                  RIGHT = " ";
                };
              };
              yaziline = {
                package = inputs.yazi-plugin-yaziline;
                setup = true;
                settings = {
                  color = "#98c379";
                  secondary_color = "#5a6078";
                  default_files_color = "darkgray"; # color of the file counter when it's inactive
                  selected_files_color = "white";
                  yanked_files_color = "green";
                  cut_files_color = "red";
                  separator_style = "angly"; # "angly" | "curvy" | "liney" | "empty"
                  separator_open = "";
                  separator_close = "";
                  separator_open_thin = "";
                  separator_close_thin = "";
                  separator_head = "";
                  separator_tail = "";
                  select_symbol = "";
                  yank_symbol = "󰆐";
                  filename_max_length = 24; # truncate when filename > 24
                  filename_truncate_length = 6; # leave 6 chars on both sides
                  filename_truncate_separator = "...";
                };
              };
            };
            settings = {
              tasks = {
                image_alloc = 1073741824;
              };
              mgr = {
                ratio = [ 2 4 10 ];
                sort_by = "natural";
                sort_dir_first = true;
                show_hidden = true;
                mouse_events = [ "drag" ];
              };
              preview = {
                wrap = "yes";
                max_width = 1000;
                max_height = 1000;
              };
              plugin = {
                prepend_previewers = [
                  { url = "*.csv"; run = ''faster-piper -- bat -p --color=always "$1"''; }
                  { url = "*.md"; run = ''faster-piper -- CLICOLOR_FORCE=1 ${lib.getExe pkgs.glow} -w=$w -s=dark "$1"''; }
                  { url = "application/sqlite3"; run = ''faster-piper -- sqlite3 "$1" ".schema --indent''; }
                  { url = "*/"; run = ''eza-preview''; }
                ]
                ++ (arcMimeTypes |> map (mime: { inherit mime; run = lib.getExe pkgs.ouch; }))
                ++ (arcGlobs |> map (url: { inherit url; run = lib.getExe pkgs.ouch; }));
                append_previewers = [
                  { url = "*"; run = ''faster-piper -- ${lib.getExe pkgs.hexyl} --border=none --terminal-width=$w "$1"''; }
                  { url = "*"; run = ''faster-piper -- echo "$1"''; }
                ];
                prepend_fetchers = [
                  { url = "*"; run = "git"; group = "git"; }
                  { url = "*/"; run = "git"; group = "git"; }
                ];
              };
              opener = {
                edit = [{ run = "$EDITOR %s"; orphan = true; }];
                logview = [{ run = "${lib.getExe pkgs.lnav} %s"; block = true; }];
              };
              open.prepend_rules = [
                { url = "*.log"; use = "logview"; }
              ];
            };
            keymap = {
              input.prepend_keymap = [
                { on = "<Esc>"; run = "close"; desc = "Cancel input"; }
              ];
              # FIXME: check cyrillic variants are present where applicable
              mgr.prepend_keymap =
                let
                  ripdrag = "shell -- ${lib.getExe pkgs.ripdrag} %s -anxb 2>/dev/null &";
                  fdFilterClause = "changed-within 3d";
                  fdExcludes = [ "node_modules" "result" "target" ];
                in
                [
                  # Base
                  { on = [ "<C-h>" ]; run = "help"; desc = "Show help"; }
                  { on = [ "<Esc>" ]; run = "escape"; desc = "Cancel operation"; }
                  { on = [ "q" ]; run = "quit"; desc = "Exit yazi"; }
                  { on = [ "й" ]; run = "quit"; desc = "Exit yazi"; }
                  { on = "i"; run = "spot"; desc = "Info: spot file"; }
                  { on = "ш"; run = "spot"; desc = "Info: spot file"; }
                ] ++ [
                  # Search
                  { on = [ "/" "s" ]; run = "filter --smart"; }
                  { on = [ "f" ]; run = "plugin easyjump"; desc = "Jump to a visible file by its label"; }
                  { on = [ "/" "f" ]; run = "search --via=fd"; desc = "Search files by name via fd"; }
                  {
                    on = [ "/" "F" ];
                    run = ''shell 'f=$(fd -t f --${
                      fdFilterClause
                    } ${
                      builtins.concatStringsSep " " (lib.forEach fdExcludes (term: "-E ${term}"))
                    } . "$PWD" -X ls -t | fzf) && [ -n "$f" ] && ya emit reveal "$f"' --block'';
                    desc = "Jump to recently modified file under $PWD";
                  }
                  {
                    on = [ "/" "H" ];
                    run = ''shell 'f=$(fd -t f --${
                      fdFilterClause
                    } ${
                      builtins.concatStringsSep " " (lib.forEach fdExcludes (term: "-E ${term}"))
                    } . ~ -X ls -t | fzf) && [ -n "$f" ] && ya emit reveal "$f"' --block'';
                    desc = "Jump to recently modified file under $HOME";
                  }
                  { on = [ "/" "r" ]; run = "search --via=rg"; desc = "Search files by content via ripgrep"; }
                  { on = [ "/" "d" ]; run = "plugin tv dirs"; }
                  { on = [ "/" "t" ]; run = "plugin tv text"; }
                  { on = [ "/" "T" ]; run = "plugin tv"; }
                ] ++ [
                  # Data transfer
                  { on = [ "y" "y" ]; run = "plugin ucp copy notify"; desc = "Yank, also to the system clipboard"; }
                  { on = [ "н" "н" ]; run = "plugin ucp copy notify"; desc = "Yank, also to the system clipboard"; }
                  { on = [ "Y" "Y" ]; run = "yank --cut"; desc = "Yank selected files (cut)"; }
                  { on = [ "Н" "Н" ]; run = "yank --cut"; desc = "Yank selected files (cut)"; }
                  { on = [ "y" "n" ]; run = "copy filename"; desc = "Yank filename"; }
                  { on = [ "н" "т" ]; run = "copy filename"; desc = "Yank filename"; }
                  { on = [ "y" "N" ]; run = "copy name_without_ext"; desc = "Yank name without ext"; }
                  { on = [ "н" "Т" ]; run = "copy name_without_ext"; desc = "Yank name without ext"; }
                  { on = [ "y" "d" ]; run = "copy dirpath"; desc = "Yank directory path"; }
                  { on = [ "н" "в" ]; run = "copy dirpath"; desc = "Yank directory path"; }
                  { on = [ "y" "p" ]; run = "copy path"; desc = "Yank full path"; }
                  { on = [ "н" "з" ]; run = "copy path"; desc = "Yank full path"; }
                  { on = [ "y" "c" ]; run = "plugin copy-file-contents"; desc = "Yank file contents"; }
                  { on = [ "н" "с" ]; run = "plugin copy-file-contents"; desc = "Yank file contents"; }
                  { on = [ "u" ]; run = "unyank"; desc = "Cancel the yank status"; }
                  { on = [ "г" ]; run = "unyank"; desc = "Cancel the yank status"; }
                  { on = [ "U" ]; run = [ "unyank" "escape --select" ]; desc = "Cancel the yank status and selection"; }
                  { on = [ "Г" ]; run = [ "unyank" "escape --select" ]; desc = "Cancel the yank status and selection"; }
                  { on = [ "p" ]; run = "plugin smart-paste"; desc = "Paste into hovered directory or CWD"; }
                  { on = [ "з" ]; run = "plugin smart-paste"; desc = "Paste into hovered directory or CWD"; }
                  { on = [ "P" ]; run = "plugin ucp paste notify"; desc = "Paste, from the system clipboard first"; }
                  { on = [ "З" ]; run = "plugin ucp paste notify"; desc = "Paste, from the system clipboard first"; }
                  { on = [ "#" "p" ]; run = "plugin sudo -- paste"; desc = "sudo paste"; }
                  { on = [ "#" "з" ]; run = "plugin sudo -- paste"; desc = "sudo paste"; }
                ] ++ [
                  # (Un)deletion
                  { on = [ "D" ]; run = "remove"; desc = "Trash selected files"; }
                  { on = [ "В" ]; run = "remove"; desc = "Trash selected files"; }
                  { on = [ "#" "d" ]; run = "plugin sudo -- remove"; desc = "sudo: trash selected files"; }
                  { on = [ "№" "в" ]; run = "plugin sudo -- remove"; desc = "sudo: trash selected files"; }
                  { on = [ "D" ]; run = "remove --permanently"; desc = "Delete permanently"; }
                  { on = [ "В" ]; run = "remove --permanently"; desc = "Delete permanently"; }
                  { on = [ "#" "D" ]; run = "plugin sudo -- remove --permanently"; desc = "sudo: delete permanently"; }
                  { on = [ "№" "В" ]; run = "plugin sudo -- remove --permanently"; desc = "sudo: delete permanently"; }
                  { on = [ "T" ]; run = "plugin omni-trash"; desc = "Open Omni Trash"; }
                ] ++ [
                  # Convert
                  { on = [ "C" "z" ]; run = "plugin ouch --args=zip"; desc = "Compress with ouch"; }
                  { on = [ "С" "я" ]; run = "plugin ouch --args=zip"; desc = "Compress with ouch"; }
                  # TODO: + other arc formats
                  { on = [ "C" "x" ]; run = ''shell 'ouch d -y "$@"' --block''; desc = "ouch: extract from archive"; }
                  { on = [ "С" "ч" ]; run = ''shell 'ouch d -y "$@"' --block''; desc = "ouch: extract from archive"; }
                  { on = [ "c" "j" ]; run = "plugin convert -- --extension=jpg"; desc = "Convert selected files to JPG"; }
                  { on = [ "с" "о" ]; run = "plugin convert -- --extension=jpg"; desc = "Convert selected files to JPG"; }
                  { on = [ "c" "p" ]; run = "plugin convert -- --extension=png"; desc = "Convert selected files to PNG"; }
                  { on = [ "с" "з" ]; run = "plugin convert -- --extension=png"; desc = "Convert selected files to PNG"; }
                  { on = [ "c" "w" ]; run = "plugin convert -- --extension=webp"; desc = "Convert selected files to WebP"; }
                  { on = [ "с" "ц" ]; run = "plugin convert -- --extension=webp"; desc = "Convert selected files to WebP"; }
                ] ++ [
                  # Dupes
                  { on = [ "@" "C" ]; run = "plugin dupes custom"; desc = "Run dupes custom"; }
                  { on = [ "\"" "С" ]; run = "plugin dupes custom"; desc = "Run dupes custom"; }
                  { on = [ "@" "a" ]; run = "plugin dupes apply"; desc = "Run dupes apply"; }
                  { on = [ "\"" "ф" ]; run = "plugin dupes apply"; desc = "Run dupes apply"; }
                  { on = [ "@" "d" ]; run = "plugin dupes dry"; desc = "Run dupes dry"; }
                  { on = [ "\"" "в" ]; run = "plugin dupes dry"; desc = "Run dupes dry"; }
                  { on = [ "@" "i" ]; run = "plugin dupes interactive"; desc = "Run dupes interactive"; }
                  { on = [ "\"" "ш" ]; run = "plugin dupes interactive"; desc = "Run dupes interactive"; }
                  { on = [ "@" "o" ]; run = "plugin dupes override"; desc = "Run dupes override"; }
                  { on = [ "\"" "щ" ]; run = "plugin dupes override"; desc = "Run dupes override"; }
                ] ++ [
                  # Eza
                  { on = [ "e" "t" ]; run = "plugin eza-preview"; desc = "Eza-preview: toggle tree/list"; }
                  { on = [ "у" "е" ]; run = "plugin eza-preview"; desc = "Eza-preview: toggle tree/list"; }
                  { on = [ "e" "+" ]; run = "plugin eza-preview inc-level"; desc = "Eza-preview: tree level +"; }
                  { on = [ "у" "+" ]; run = "plugin eza-preview inc-level"; desc = "Eza-preview: tree level +"; }
                  { on = [ "e" "-" ]; run = "plugin eza-preview dec-level"; desc = "Eza-preview: tree level -"; }
                  { on = [ "у" "-" ]; run = "plugin eza-preview dec-level"; desc = "Eza-preview: tree level -"; }
                  { on = [ "e" "$" ]; run = "plugin eza-preview toggle-follow-symlinks"; desc = "Eza-preview: toggle follow symlinks"; }
                  { on = [ "у" ";" ]; run = "plugin eza-preview toggle-follow-symlinks"; desc = "Eza-preview: toggle follow symlinks"; }
                  { on = [ "e" "*" ]; run = "plugin eza-preview toggle-hidden"; desc = "Eza-preview: toggle hidden"; }
                  { on = [ "у" "*" ]; run = "plugin eza-preview toggle-hidden"; desc = "Eza-preview: toggle hidden"; }
                  { on = [ "e" "g" "i" ]; run = "plugin eza-preview toggle-git-ignore"; desc = "Eza-preview: toggle .gitignore"; }
                  { on = [ "у" "п" "ш" ]; run = "plugin eza-preview toggle-git-ignore"; desc = "Eza-preview: toggle .gitignore"; }
                  { on = [ "e" "g" "s" ]; run = "plugin eza-preview toggle-git-status"; desc = "Eza-preview: toggle git status"; }
                  { on = [ "у" "п" "ы" ]; run = "plugin eza-preview toggle-git-status"; desc = "Eza-preview: toggle git status"; }
                ] ++ [
                  # Preview scaling
                  { on = [ "=" ]; run = "plugin zoom 1"; desc = "Zoom in hovered file"; }
                  { on = [ "-" ]; run = "plugin zoom -1"; desc = "Zoom out hovered file"; }
                  { on = [ "m" "p" ]; run = "plugin toggle-pane min-preview"; desc = "Hide or show preview"; }
                  { on = [ "ь" "з" ]; run = "plugin toggle-pane min-preview"; desc = "Hide or show preview"; }
                  { on = [ "m" "P" ]; run = "plugin toggle-pane max-preview"; desc = "Maximize or restore the preview pane"; }
                  { on = [ "ь" "З" ]; run = "plugin toggle-pane max-preview"; desc = "Maximize or restore the preview pane"; }
                ] ++ [
                  # Navigation
                  { on = [ "<Enter>" ]; run = "plugin smart-enter"; desc = "Enter directory or open file"; }
                  { on = [ "V" ]; run = "visual_mode"; desc = "Select: visual mode"; }
                  { on = [ "М" ]; run = "visual_mode"; desc = "Select: visual mode"; }
                  { on = [ "*" ]; run = "toggle_all"; desc = "Toggle selection state"; }
                  { on = [ "d" "p" ]; run = "plugin bunny fuzzy"; desc = "Start bunny.yazi fuzzy search"; }
                  { on = [ "в" "з" ]; run = "plugin bunny fuzzy"; desc = "Start bunny.yazi fuzzy search"; }
                  { on = [ "<A-d>" "p" ]; run = "plugin bunny fuzzy"; desc = "Start bunny.yazi fuzzy search"; }
                  { on = [ "g" "r" ]; run = "shell -- ya emit cd \"$(git rev-parse --show-toplevel)\""; }
                  { on = [ "п" "к" ]; run = "shell -- ya emit cd \"$(git rev-parse --show-toplevel)\""; }
                  { on = [ "<C-j>" ]; run = "plugin nav-parent-panel next"; desc = "Go to next sibling directory"; }
                  { on = [ "<C-k>" ]; run = "plugin nav-parent-panel prev"; desc = "Go to previous sibling directory"; }
                  { on = [ "<C-End>" ]; run = "plugin nav-parent-panel last"; desc = "Go to last sibling directory"; }
                  { on = [ "<C-Home>" ]; run = "plugin nav-parent-panel first"; desc = "Go to first sibling directory"; }
                ] ++ [
                  # Tabs
                  { on = [ "<C-Tab>" ]; run = "tab_switch --relative 1"; desc = "Switch to next tab"; }
                  { on = [ "<C-S-Tab>" ]; run = "tab_switch --relative -1"; desc = "Switch to previous tab"; }
                  { on = [ "<C-t>" ]; run = "tab_create --current"; desc = "Create a new tab with CWD"; }
                  { on = [ "<Tab>" "<Tab>" ]; run = "tab_create --current"; desc = "Create a new tab with CWD"; }
                  { on = [ "<C-k>" ]; run = "close"; desc = "Close the current tab, or quit if it's last"; }
                  { on = [ "<Tab>" "k" ]; run = "close"; desc = "Close the current tab, or quit if it's last"; }
                  { on = [ "<Tab>" "<" ]; run = "tab_swap -1"; desc = "Move tab left"; }
                  { on = [ "<Tab>" ">" ]; run = "tab_swap 1"; desc = "Move tab right"; }
                  { on = [ "<Tab>" "1" ]; run = "tab_switch 0"; desc = "Goto first tab"; }
                ] ++ [
                  # External storage
                  { on = [ "M" "m" ]; run = "plugin mount"; desc = "Mount disks/partitions (udisks)"; }
                  { on = [ "M" "p" ]; run = "plugin gvfs -- select-then-mount --jump"; desc = "Mount phone/device (MTP) and jump to it"; }
                  { on = [ "M" "j" ]; run = "plugin gvfs -- jump-to-device"; desc = "Jump to a mounted device"; }
                  { on = [ "M" "b" ]; run = "plugin gvfs -- jump-back-prev-cwd"; desc = "Back to where you were before the device"; }
                  { on = [ "M" "u" ]; run = "plugin gvfs -- select-then-unmount --eject"; desc = "Unmount/eject device"; }
                  { on = [ "M" "U" ]; run = "plugin gvfs -- select-then-unmount --eject --force"; desc = "Force unmount/eject device"; }
                  { on = [ "M" "a" ]; run = "plugin gvfs -- add-mount"; desc = "Add a GVfs mount URI (smb, sftp, ftp, ...)"; }
                  { on = [ "M" "e" ]; run = "plugin gvfs -- edit-mount"; desc = "Edit a GVfs mount URI"; }
                  { on = [ "M" "r" ]; run = "plugin gvfs -- remove-mount"; desc = "Remove a GVfs mount URI"; }
                ] ++ [
                  # Misc
                  { on = [ "!" "&" ]; run = "plugin what-size -- '--clipboard'"; desc = "Calc size of sel/CWD + copy to clipboard"; }
                  { on = [ "!" "<Enter>" ]; run = "plugin picker -- enter"; desc = "Enter the folder, or pick the file"; }
                  { on = [ "!" "s" ]; run = "plugin picker -- here"; desc = "Save here, or pick this folder"; }
                  { on = [ "#" "_" ]; run = "plugin sudo -- rename"; desc = "sudo rename"; }
                  { on = [ "#" "`" ]; run = "plugin sudo -- link"; desc = "sudo link"; }
                  { on = [ "#" "c" ]; run = "plugin sudo -- create"; desc = "sudo create"; }
                  { on = [ "#" "~" ]; run = "plugin sudo -- link --relative"; desc = "sudo link relative path"; }
                  { on = [ "$" ]; run = "shell --block $SHELL"; desc = "open shell here"; }
                  { on = [ "&" ]; run = "plugin what-size"; desc = "Calc size of selection or cwd"; }
                  { on = [ "+" "-" ]; run = "plugin diff"; desc = "Diff the selected with the hovered file"; }
                  { on = [ "." "<Tab>" ]; run = "hidden toggle"; desc = "Toggle hidden files"; }
                  { on = [ "_" "R" ]; run = "rename --cursor=after_ext"; desc = "Rename: cursor after ext"; }
                  { on = [ "_" "r" ]; run = "rename --cursor=before_ext"; desc = "Rename: cursor before ext"; }
                  { on = [ "c" "P" ]; run = "plugin pandoc"; desc = "Pandoc: convert document"; }
                  { on = [ "c" "m" ]; run = "plugin chmod"; desc = "Chmod on selected files"; }
                  { on = [ "r" "r" ]; run = ripdrag; }
                  { on = [ "~" ]; run = "link"; desc = "Symlink the absolute path of yanked files"; }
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

      attributes.pager.cmd = optionalString (cfg.pager == "less") "${lib.getExe pkgs.less}" +
        optionalString (cfg.pager == "moor") "${lib.getExe pkgs.moor}";
      shell.core.variables = [{ PAGER = config.attributes.pager.cmd; global = true; }];
    })
    (mkIf (cfg.enable && cfg.wm.enable) {
      wmCommon.keybindings.entries = [
        {
          key = [ "y" ];
          cmd = appTUICmd "yazi" (lib.getExe pkgs.yazi) config.attributes.vt.default.traits.terminal.wrapper.holdTemplate;
          mode = "run";
        }
        {
          key = [ "Shift" "y" ];
          cmd = appTUICmd "yazi" (lib.getExe pkgs.yazi) config.attributes.vt.fallback.traits.terminal.wrapper.holdTemplate;
          mode = "run";
        }
      ];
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
