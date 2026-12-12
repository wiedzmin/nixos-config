{ pkgs, ... }:

let
  nurpkgs = pkgs.unstable.nur.repos.wiedzmin;
in
{
  projectsBinary = lib.getExe' nurpkgs.toolbox "projects";
}
