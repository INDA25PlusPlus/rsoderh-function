{
  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs";
  };

  outputs =
    { self, nixpkgs }:
    let
      system = "x86_64-linux";
      pkgs = nixpkgs.legacyPackages.${system};
      haskellPkgs = pkgs.haskell.packages.ghc96;

      package = pkgs.haskellPackages.mkDerivation {
        name = "package";

        src = pkgs.nix-gitignore.gitignoreSource [
          ".direnv/"
          "result"
        ] ./.;

        isExecutable = true;

        executableHaskellDepends = with haskellPkgs; [ ];
      };
    in
    {
      packages.${system} = {
        inherit package;
        default = package;
      };

      devShells.${system}.default = haskellPkgs.shellFor {
        withHoogle = true;
        packages = haskellPkgs: [ ];

        nativeBuildInputs = [
          haskellPkgs.haskell-language-server
          pkgs.cabal-install
          pkgs.cabal2nix
          pkgs.stylish-haskell
          pkgs.zlib
        ];
      };
    };
}
