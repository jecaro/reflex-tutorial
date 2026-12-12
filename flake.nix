{
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
  };

  outputs =
    { self, nixpkgs }:
    let
      system = "x86_64-linux";

      pkgs = import nixpkgs { inherit system; };

      # Tailwind, PostCSS, etc.
      static-npm-deps = pkgs.buildNpmPackage {
        name = "reflex-tutorial-static-npm-deps";
        src = ./static/src;
        npmDepsHash = "sha256-+Ro+hqmoE9zZoiT8/h/IW5uJ8mV7C15W5K9j94x/wvs=";
        dontBuild = true;
        installPhase = "mkdir $out && cp -r node_modules $out/node_modules";
      };

      systemPackages = {
        static = pkgs.stdenv.mkDerivation {
          name = "reflex-tutorial-static";
          src = ./.;
          nativeBuildInputs = [ pkgs.nodejs ];
          buildPhase = ''
            ln -s ${static-npm-deps}/node_modules static/src/node_modules
            bash static/build-css.sh $out
          '';
          dontInstall = true;
        };

        frontend-native =
          pkgs.haskellPackages.callCabal2nix "frontend" ./frontend { };
      };
    in
    {
      packages.${system} = systemPackages;

      devShells.${system} = rec {
        default = native;

        native = (pkgs.haskellPackages.developPackage {
          root = ./frontend;
          returnShellEnv = true;
          withHoogle = false;
          modifier = drv:
            pkgs.haskell.lib.addBuildTools drv [
              pkgs.cabal-install
              pkgs.haskellPackages.ghcid
              pkgs.haskellPackages.haskell-language-server
              pkgs.hlint
              pkgs.just
              pkgs.nodejs
            ];
        }).overrideAttrs (old: {
          shellHook = (old.shellHook or "") + ''
            ln -sfn ${static-npm-deps}/node_modules static/src/node_modules
          '';
        });
      };
    };
}
