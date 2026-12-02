{
  description = "Boxcar: A programming language for Advent of Code 2026";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";

  outputs =
    { self, nixpkgs }:
    let
      systems = [
        "aarch64-darwin"
        "x86_64-darwin"
        "aarch64-linux"
        "x86_64-linux"
      ];
      forAllSystems = f: nixpkgs.lib.genAttrs systems (system: f nixpkgs.legacyPackages.${system});
    in
    {
      packages = forAllSystems (pkgs: {
        default = pkgs.rustPlatform.buildRustPackage {
          pname = "boxcar";
          version = "0.1.0";

          # The whole directory, not just `compiler/`, so `cargo test` can
          # check the expectations in `days/`.
          src = ./.;
          cargoRoot = "compiler";
          buildAndTestSubdir = "compiler";
          cargoLock.lockFile = ./compiler/Cargo.lock;

          meta.mainProgram = "boxcar";
        };
      });

      apps = forAllSystems (pkgs: {
        default = {
          type = "app";
          meta.description = "Run a Boxcar program";
          program = pkgs.lib.getExe self.packages.${pkgs.stdenv.hostPlatform.system}.default;
        };
      });

      devShells = forAllSystems (pkgs: {
        default = pkgs.mkShell {
          inputsFrom = [ self.packages.${pkgs.stdenv.hostPlatform.system}.default ];
          packages = [
            # The language changes daily, so in the dev shell `boxcar` runs the
            # working copy of the compiler (rebuilding it if needed) rather than
            # a snapshot from the Nix store.
            (pkgs.writeShellScriptBin "boxcar" ''
              exec cargo run --quiet --release \
                --manifest-path "$BOXCAR_ROOT/compiler/Cargo.toml" -- "$@"
            '')
            pkgs.clippy
            pkgs.just
            pkgs.rustfmt
            pkgs.rust-analyzer
          ];
          shellHook = ''
            export BOXCAR_ROOT="$PWD"
          '';
        };
      });
    };
}
