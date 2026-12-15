{
  description = "Reproducible localhost configurations";

  inputs = {
    unstable.url = "github:nixos/nixpkgs/nixos-unstable";

    nur.url = "github:wiedzmin/NUR";

    home-manager.url = "github:nix-community/home-manager";
    nixos-hardware.url = "github:NixOS/nixos-hardware";
    nixos-artwork = {
      url = "github:NixOS/nixos-artwork";
      flake = false;
    };

    devenv-src.url = "github:cachix/devenv";

    # NOTE: `emacs-overlay` upstream
    # emacs.url = "github:wiedzmin/emacs-overlay";
    # NOTE: local fork for emergency patching
    emacs.url = "git+file:///home/alex3rd/workspace/repos/github.com/wiedzmin/emacs-overlay";

    # NOTE: unpackaged emacs extensions
    yasnippet-snippets = { url = "github:wiedzmin/yasnippet-snippets"; flake = false; };
    emacs-combobulate = { url = "github:mickeynp/combobulate"; flake = false; };
    emacs-consult-org-clock = { url = "github:overideal/consult-org-clock"; flake = false; };
    emacs-epithet = { url = "github:oantolin/epithet"; flake = false; };
    emacs-git-msg-prefix = { url = "github:acastanedam/git-msg-prefix.el/update-cl"; flake = false; }; # NOTE: fixes deprecated/removed function in upstream (hardly ever be merged)
    emacs-highlight-sexp = { url = "github:daimrod/highlight-sexp"; flake = false; };
    emacs-org-bars = { url = "github:tonyaldon/org-bars"; flake = false; };
    emacs-project-headerline = { url = "github:gavv/project-headerline"; flake = false; };
    emacs-treesit-jump = { url = "github:abougouffa/treesit-jump/enhancements"; flake = false; }; # FIXME: switch to upstream after recent PR merging
    emacs-vue-ts-mode = { url = "github:8uff3r/vue-ts-mode"; flake = false; };
    emacs-jira-el = { url = "github:unmonoqueteclea/jira.el"; flake = false; };
    emacs-float-narrow-indirect = { url = "github:yibie/float-narrow-indirect"; flake = false; };
    emacs-context-navigator = { url = "github:11111000000/context-navigator"; flake = false; };
    emacs-ws-butler = { url = "github:lewang/ws-butler"; flake = false; };

    # NOTE: Kitty's kittens
    kitty-grab = { url = "github:yurikhan/kitty_grab/afec101c347940b4ce28a21e586e7a4f738ef020"; flake = false; }; # NOTE: master is currently broken
    kitty-search = { url = "github:trygveaa/kitty-kitten-search"; flake = false; };

    git-extra-commands = { url = "github:unixorn/git-extra-commands"; flake = false; };
    zsh-async = { url = "github:mafredri/zsh-async"; flake = false; };
    zsh-fuzzy-search-and-edit = { url = "github:seletskiy/zsh-fuzzy-search-and-edit"; flake = false; };
    zsh-reentry-hook = { url = "github:RobSis/zsh-reentry-hook"; flake = false; };

    # Yazi plugins
    yazi-plugin-bunny = { url = "github:stelcodes/bunny.yazi"; flake = false; };
    yazi-plugin-easyjump = { url = "github:mikavilpas/easyjump.yazi"; flake = false; };
    yazi-plugin-eza-preview = { url = "github:sharklasers996/eza-preview.yazi"; flake = false; };
    yazi-plugin-faster-piper = { url = "github:alberti42/faster-piper.yazi"; flake = false; };
    yazi-plugin-pandoc = { url = "github:lmnek/pandoc.yazi"; flake = false; };
    yazi-plugin-starship = { url = "github:Rolv-Apneseth/starship.yazi"; flake = false; };
    yazi-plugin-tv = { url = "github:cap153/tv.yazi"; flake = false; };
    yazi-plugin-ucp = { url = "github:simla33/ucp.yazi"; flake = false; };
    yazi-plugin-what-size = { url = "github:pirafrank/what-size.yazi"; flake = false; };
    yazi-plugin-yaziline = { url = "github:llanosrocas/yaziline.yazi"; flake = false; };

    # NOTE: pinned
    unstable-future.url = "github:nixos/nixpkgs/ae814fd3904b621d8ab97418f1d0f2eb0d3716f4";
    nixpkgs-libreoffice.url = "github:nixos/nixpkgs/0f213d0fee84280d8c3a97f7469b988d6fe5fcdf";
    nixpkgs-last-unbroken.url = "github:nixos/nixpkgs/30e2e2857ba47844aa71991daa6ed1fc678bcbb7";
    nixpkgs-idafree-pinned.url = "github:nixos/nixpkgs/0196c0175e9191c474c26ab5548db27ef5d34b05";
    nixpkgs-qtwebengine-bin.url = "github:nixos/nixpkgs/b599843bad24621dcaa5ab60dac98f9b0eb1cabe"; #  NOTE: to prevent recent qtwebengine local rebuilding
    nixpkgs-qb-fix.url = "github:nixos/nixpkgs/39b5f66b5e5b20ccd09f8bb68dfb44126068fe94";
  };

  outputs = { self, unstable, ... }@inputs:
    let
      lib = unstable.lib;
      system = "x86_64-linux";
      overlays = {
        unstable = _: _: {
          unstable = import inputs.unstable {
            overlays = with inputs; [ emacs.overlay nur.overlay self.overlay ];
            inherit system;
          };
        };
      };
    in
    rec {
      overlay = import ./overlay.nix inputs;

      nixosConfigurations = {
        laptoptop = lib.nixosSystem {
          inherit system;
          modules = [
            {
              nixpkgs.overlays = [
                overlays.unstable
                (_: old: {
                  i3lock-color = old.i3lock-color.overrideAttrs (_: rec {
                    version = "2.13.c.4";
                    src = old.fetchFromGitHub {
                      owner = "PandorasFox";
                      repo = "i3lock-color";
                      rev = version;
                      sha256 = "sha256-bbjkvgSKD57sdOtPYGLAKpQoIsJnF6s6ySq4dTWC3tI=";
                    };
                    patches = [
                      ./modules/workstation/lockscreen/patches/i3lock-color-pass-layout-switching.patch
                      ./modules/workstation/lockscreen/patches/i3lock-color-pass-some-dunst-keybindings-through.patch
                    ];
                  });
                  tabnine = old.tabnine.overrideAttrs (_: {
                    installPhase = ''
                      mkdir -p $out/bin
                      cp $src $out/bin/TabNine
                      chmod a+x $out/bin/TabNine
                    '';
                  });
                  moor = old.moor.overrideAttrs (_: {
                    postPatch = ''
                      sed -i "s,^\trussiaNotSupported(),,g" cmd/moor/moor.go
                      cat cmd/moor/moor.go
                    '';
                  });
                  kitty-themes = old.kitty-themes.overrideAttrs (_: {
                    postPatch = ''
                      sed -i "s,^background                      #404040,background                      #313131,g" themes/zenburned.conf
                      sed -i "s,^color0 #404040,color0 #313131,g" themes/zenburned.conf
                      cat themes/zenburned.conf
                    '';
                  });
                  vaapiIntel = old.vaapiIntel.override { enableHybridCodec = true; };
                  nyxt =
                    let
                      nyxt' = old.lispPackages.nyxt.overrideAttrs (_: {
                        patches = [
                          (old.fetchpatch {
                            url = "https://github.com/atlas-engineer/nyxt/commit/0786ee9fd80bf47827b6a9858895663db8498d12.patch";
                            sha256 = "sha256-lF5Ue6XhjfcqfXKpelUlVWlvl2Dq8IMNmCYZGYTdA38=";
                          })
                        ];
                      });
                    in
                    old.nyxt.overrideAttrs
                      (_: { src = nyxt'; });
                  kitty_grab = unstable.legacyPackages.${system}.applyPatches {
                    patches = [ ./modules/shell/kitty/patches/fixed-ui-module-accessibility.patch ];
                    name = "kitty_grab";
                    src = inputs.kitty-grab;
                  };
                  kitty_search = unstable.legacyPackages.${system}.applyPatches {
                    patches = [ ];
                    name = "kitty_search";
                    src = inputs.kitty-search;
                  };
                })
              ];
            }
            (import ./machines/laptoptop)
            inputs.home-manager.nixosModules.home-manager
            inputs.unstable.nixosModules.notDetected
          ];
          specialArgs = { inherit inputs; };
        };
        momcat = lib.nixosSystem {
          inherit system;
          modules = [
            { nixpkgs.overlays = [ overlays.unstable ]; }
            (import ./machines/momcat)
            inputs.home-manager.nixosModules.home-manager
            inputs.unstable.nixosModules.notDetected
          ];
          specialArgs = { inherit inputs; };
        };
      };

      laptoptop = inputs.self.nixosConfigurations.laptoptop.config.system.build.toplevel;
      momcat = inputs.self.nixosConfigurations.momcat.config.system.build.toplevel;

      defaultPackage.x86_64-linux = nixosConfigurations.laptoptop.config.system.build.toplevel;
    };
}
