{
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";

    nix-wasm.url = "github:ners/nix-wasm";
  };

  outputs =
    { self, nixpkgs, nix-wasm }:
    let
      system = "x86_64-linux";

      pkgs = import nixpkgs { inherit system; };

      # wasm32-wasi-ghc, wasm32-wasi-cabal, wizer, wasm-opt, post-link.mjs, …
      wasmToolchain = nix-wasm.inputs.ghc-wasm-meta.packages.${system}.all_9_14;

      # nix-wasm's patched nixpkgs cross-compiles Haskell to wasm32-wasi. Only
      # its own haskell.lib is used, so that the wasm package set stays within
      # nix-wasm's pinned nixpkgs.
      wasmPkgs = nix-wasm.legacyPackages.${system};

      # Lift upper bounds that GHC 9.14's boot packages exceed. jailbreak-cabal
      # can't strip them as they are in conditional blocks or `||` constraints.
      wasmHaskellPkgs = wasmPkgs.haskell.packages.ghc914.extend (
        hfinal: hprev: {
          parser-regex = wasmPkgs.haskell.lib.overrideCabal hprev.parser-regex (old: {
            prePatch = (old.prePatch or "") + ''
              substituteInPlace parser-regex.cabal \
                --replace-fail 'ghc-bignum >= 1.1 && < 1.4' 'ghc-bignum >= 1.1'
            '';
          });

          jsaddle = wasmPkgs.haskell.lib.overrideCabal hprev.jsaddle (old: {
            prePatch = (old.prePatch or "") + ''
              substituteInPlace jsaddle.cabal \
                --replace-fail 'time >=1.5.0.1 && <1.15' 'time >= 1.5.0.1'
            '';
          });

          reflex-dom-core = wasmPkgs.haskell.lib.overrideCabal hprev.reflex-dom-core (old: {
            prePatch = (old.prePatch or "") + ''
              substituteInPlace reflex-dom-core.cabal \
                --replace-fail 'template-haskell >= 2.12.0 && < 2.24' 'template-haskell >= 2.12.0'
            '';
          });

          # cabal2nix also omits the `if arch(wasm32)` dependency on parser-regex.
          jsaddle-wasm = wasmPkgs.haskell.lib.overrideCabal hprev.jsaddle-wasm (old: {
            libraryHaskellDepends = (old.libraryHaskellDepends or [ ]) ++ [ hfinal.parser-regex ];
            prePatch = (old.prePatch or "") + ''
              substituteInPlace jsaddle-wasm.cabal \
                --replace-fail 'ghc-experimental ^>=0.1 || >=9.1000 && <9.1300' 'ghc-experimental >= 0.1'
            '';
          });
        }
      );

      frontend-wasm = wasmHaskellPkgs.callCabal2nix "frontend" ./frontend { };

      # Tailwind, PostCSS, etc.
      static-npm-deps = pkgs.buildNpmPackage {
        name = "reflex-tutorial-static-npm-deps";
        src = ./static/src;
        npmDepsHash = "sha256-+Ro+hqmoE9zZoiT8/h/IW5uJ8mV7C15W5K9j94x/wvs=";
        dontBuild = true;
        installPhase = "mkdir $out && cp -r node_modules $out/node_modules";
      };

      # esbuild + @bjorn3/browser_wasi_shim to bundle the wasm loader.
      frontend-npm-deps = pkgs.buildNpmPackage {
        name = "reflex-tutorial-frontend-npm-deps";
        src = ./frontend;
        npmDepsHash = "sha256-F5aRXZGvIAVoiQROFXKz/pMNHxymOsfyH8GqtBZMCQQ=";
        dontBuild = true;
        installPhase = "mkdir $out && cp -r node_modules $out/node_modules";
      };

      systemPackages = rec {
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

        wasm = pkgs.stdenv.mkDerivation {
          name = "reflex-tutorial-wasm";
          nativeBuildInputs = [ wasmToolchain pkgs.nodejs pkgs.esbuild ];
          dontUnpack = true;
          buildPhase = ''
            wasmBin=$(find ${frontend-wasm} -name '*.wasm' | head -1)
            cp ${./frontend/index.html} index.html
            cp ${./frontend/index.js} index.js
            cp ${./frontend/assemble.sh} assemble.sh
            ln -s ${frontend-npm-deps}/node_modules node_modules
            bash assemble.sh "$wasmBin" -Oz
          '';
          installPhase = ''
            mkdir -p $out
            cp -r dist/. $out/
          '';
        };

        frontend-native =
          pkgs.haskellPackages.callCabal2nix "frontend" ./frontend { };

        default = pkgs.symlinkJoin {
          name = "reflex-tutorial";
          paths = [ wasm static ];
        };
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

        # shellFor pre-populates GHC_PACKAGE_PATH with wasm-compiled packages,
        # so that wasm32-wasi-cabal only needs to compile frontend/.
        wasm = wasmHaskellPkgs.shellFor {
          packages = _: [ frontend-wasm ];
          nativeBuildInputs = [
            wasmToolchain
            pkgs.cabal-install
            pkgs.esbuild
            pkgs.just
            pkgs.nodejs
          ];
          shellHook = ''
            ln -sfn ${static-npm-deps}/node_modules static/src/node_modules
            ln -sfn ${frontend-npm-deps}/node_modules frontend/node_modules
          '';
        };
      };
    };
}
