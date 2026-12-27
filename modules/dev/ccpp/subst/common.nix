{
  config,
  lib,
  pkgs,
  ...
}:
with pkgs.unstable.commonutils; {
  cclsExecutable = lib.getExe pkgs.ccls;
  lspStartFunction = config.dev.misc.emacs.lsp.startFunction;
  lspPackageName = config.dev.misc.emacs.lsp.packageName;
}
