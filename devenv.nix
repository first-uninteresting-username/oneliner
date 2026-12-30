{pkgs, ...}: {
  packages = [
    pkgs.haskellPackages.hoogle
    pkgs.ghcid
    # The tests compare scripts in every POSIX shell they can find.
    pkgs.dash
  ];

  languages.haskell = {
    enable = true;
    package = pkgs.haskellPackages.ghcWithPackages (ps: [ps.ShellCheck]);
    lsp.package = pkgs.haskellPackages.haskell-language-server;
    stack.enable = false;
  };

  scripts = {
    # I don't want to give claude repository context in order for me to learn better
    cclaude.exec = "cd ~/Agents && claude";
  };

  git-hooks.hooks = {
    check-added-large-files.enable = true;
    check-merge-conflicts.enable = true;
    detect-private-keys.enable = true;
    # Patches need their exact whitespace: blank context lines are a single space.
    end-of-file-fixer = {
      enable = true;
      excludes = ["devenv.lock" "\\.patch$"];
    };
    trim-trailing-whitespace = {
      enable = true;
      excludes = ["\\.patch$"];
    };
    check-json.enable = true;
    check-yaml.enable = true;
    alejandra.enable = true;
    fourmolu.enable = true;
    hlint.enable = true;
    cabal-fmt.enable = true;
  };
}
