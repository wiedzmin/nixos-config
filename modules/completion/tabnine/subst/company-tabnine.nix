{
  config,
  lib,
  pkgs,
  ...
}: {
  tabnineExecutablePathPatch =
    if config.completion.tabnine.useNixpkgsVersion
    then ''
      (define-advice company-tabnine--executable-path
          (:override (orig-fun &rest args) company-tabnine/nix-executable-path)
        "${lib.getExe pkgs.tabnine}")
    ''
    else "";
}
