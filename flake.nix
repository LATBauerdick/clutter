{
  description = "clutter is a way to display and search records";
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-24.05";
    flake-utils.url = "github:numtide/flake-utils";
    # the PureScript toolchain for the frontend (purs, spago, purs-backend-es),
    # at the revision the frontend's own flake had locked until 2026-11-28
    purescript-overlay = {
      url = "github:thomashoneyman/purescript-overlay/5e4708f13ba45689eb9b499f37e3f5c535464d07";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  # One flake for both halves:
  #   nix build / nix run        the server
  #   nix run .#bundle           builds the frontend bundle frontend/index.js (static/index.js links to it)
  #   nix develop                the Haskell shell
  #   nix develop .#frontend     the PureScript shell
  outputs = { self, nixpkgs, flake-utils, purescript-overlay, ... }:
    flake-utils.lib.eachDefaultSystem ( system :
        let
          clutter = import ./package.nix { inherit system; };
          fpkgs = import nixpkgs {
            inherit system;
            overlays = [ purescript-overlay.overlays.default ];
          };
          frontendTools = [
            fpkgs.esbuild
            fpkgs.nodejs_20
            fpkgs.purs
            fpkgs.purs-tidy
            fpkgs.purs-backend-es
            fpkgs.spago-unstable
          ];
          # run from the clutter directory (or from frontend/): the bundle is
          # written into the source tree, where the server's static/ finds it
          buildFrontend = fpkgs.writeShellApplication {
            name = "clutter-bundle";
            runtimeInputs = frontendTools;
            text = ''
              if [ -f frontend/spago.yaml ]; then cd frontend; fi
              if [ ! -f spago.yaml ]; then
                echo "run this from the clutter source directory" >&2
                exit 1
              fi
              npm install
              npm run bundle
              ls -l index.js
            '';
          };
        in rec {
          devShells.default = import ./shell.nix { inherit system; };
          devShells.frontend = fpkgs.mkShell {
            name = "clutter-frontend";
            buildInputs = frontendTools ++ [
              fpkgs.nixpkgs-fmt
              fpkgs.purescript-language-server
            ] ++ (fpkgs.lib.optionals (system == "aarch64-darwin")
               (with fpkgs.darwin.apple_sdk.frameworks; [ Cocoa CoreServices ]));
          };
          packages.default = clutter;
          packages.bundle = buildFrontend;
          apps.default = {
            type = "app";
            program = "${clutter}/bin/clutter";
          };
          apps.bundle = {
            type = "app";
            program = "${buildFrontend}/bin/clutter-bundle";
          };
        }
    );
}
