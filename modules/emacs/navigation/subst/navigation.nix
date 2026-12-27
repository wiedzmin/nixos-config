{
  config,
  inputs,
  lib,
  pkgs,
  ...
}:
with config.ide.emacs;
let
  nurpkgs = pkgs.unstable.nur.repos.wiedzmin;
in {
  autorevertEnable =
    if edit.autorevert.enable
    then ":hook (dired-mode-hook . auto-revert-mode)"
    else "";
  websearchBinary = lib.getExe' nurpkgs.toolbox "websearch";
  emacsEpithetPath = inputs.emacs-epithet;
  emacsProjectHeaderlinePath = inputs.emacs-project-headerline;
  emacsContextNavigatorPath = inputs.emacs-context-navigator;
}
