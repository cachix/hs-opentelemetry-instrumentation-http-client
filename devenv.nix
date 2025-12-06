{ pkgs, ... }:

{
  languages.haskell.enable = true;

  git-hooks.hooks = {
    ormolu.enable = true;
    nixfmt.enable = true;
  };

  packages = [
    pkgs.opentelemetry-collector-contrib

    # Debug Haskell
    pkgs.haskellPackages.eventlog2html
  ];
}
