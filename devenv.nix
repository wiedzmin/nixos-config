{
  config,
  pkgs,
  inputs,
  ...
}: {
  env = {
    PROJECTNAME = "nixos-config";
    GREEN = "\\033[0;32m";
    NC = "\\033[0m"; # No Color
  };

  scripts.hello.exec = ''echo -e "''${GREEN}welcome to $PROJECTNAME''${NC}"'';

  imports = [ inputs.nur.nixosModules.nur ];

  packages =
    with pkgs;
    with config.nur.repos;
    with inputs.nixpkgs-future.legacyPackages."x86_64-linux"; [
      cloc
      gitFull
      git-crypt
      just
      tagref
      vim
      wiedzmin.pystdlib
      prek
    ];

  enterShell = ''
    hello
  '';

  languages.lua.enable = true;
  languages.nix.enable = true;
  languages.python = {
    enable = true;
    package = pkgs.python311;
  };

  git-hooks.hooks = {
    deadnix = {
      enable = true;
      excludes = [
        "modules/default.nix"
        "modules/pim/obsidian/default.nix" # temp
      ];
    };
    alejandra = {
      enable = true;
      package = inputs.alejandra.defaultPackage."x86_64-linux";
    };
    shfmt.enable = true;
    typos = {
      enable = true;
      settings = {
        write = true;
        ignored-words = [
          "pn"
          "ND"
          "paperworks"
          "rror"
          "codo"
          "BA"
          "hpe"
        ];
        exclude = [
          "*.ovpn"
          "*_id*"
          "*.ppk"
          "*.yaml"
          "**/*yazi/flavor.toml"
          "**/*yazi/tmtheme.xml"
        ];
      };
    };
  };
}
