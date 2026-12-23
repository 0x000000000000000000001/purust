{
  description = "purust, an autonomous PureScript-to-Rust compiler";

  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixpkgs-unstable";

    # Only used by shell.nix for non-flake nix-shell users.
    flake-compat = {
      url = "github:edolstra/flake-compat";
      flake = false;
    };

    # Prebuilt PureScript toolchain (purs 0.15.16 for JS host build and purs ide
    # LSP, spago 1.0.3, purs-tidy, purescript-language-server). No purs-tast fork.
    purescript-overlay = {
      url = "github:thomashoneyman/purescript-overlay";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # Pure offline Nix build for Spago workspaces driven by spago.lock.
    mkSpagoDerivation = {
      url = "github:jeslie0/mkSpagoDerivation";
      inputs.nixpkgs.follows = "nixpkgs";
      inputs.ps-overlay.follows = "purescript-overlay";
    };

    # Source pins mirrored from bootstrap-sources.json and asserted below.
    pbo = {
      url = "github:0x000000000000000000001/purescript-backend-optimizer/a9956e7987bdddc73ec11586b6e8ceca64e4f273";
      flake = false;
    };
    mu = {
      url = "github:0x000000000000000000001/mu/172bdfc9ae2174a4ac90b89cdbafa00327aa29a8";
      flake = false;
    };
    purwgsl = {
      url = "github:0x000000000000000000001/purwgsl/89e6444d3868646c2055f9d95e597e2e1314bbe1";
      flake = false;
    };
    purust-st = {
      url = "github:0x000000000000000000001/purust-st/07bb49be528bc148aed1cbe962bee6bf09531c8c";
      flake = false;
    };
    purust-unsafe-coerce = {
      url = "github:0x000000000000000000001/purust-unsafe-coerce/3b4339b9bd47a0418c85e3a7fdb0ec8dbdf7cf1a";
      flake = false;
    };
    purust-assert = {
      url = "github:0x000000000000000000001/purust-assert/95eeb4f515dcfb42d4794068c196bf499cd1195f";
      flake = false;
    };
  };

  outputs = { self, nixpkgs, ... }@inputs:
    let
      systems = [ "x86_64-linux" "aarch64-linux" "aarch64-darwin" ];
      forAllSystems = nixpkgs.lib.genAttrs systems;
      pkgsFor = system:
        import nixpkgs {
          inherit system;
          overlays = builtins.attrValues self.overlays;
        };
      bootstrap = builtins.fromJSON (builtins.readFile ./bootstrap-sources.json);
    in
    assert inputs.pbo.rev == bootstrap.optimizer.rev;
    assert inputs.mu.rev == bootstrap.frontend.rev;
    assert inputs.purwgsl.rev == bootstrap.kernel.rev;
    assert inputs.purust-st.rev == bootstrap.libraries.st.rev;
    assert inputs.purust-unsafe-coerce.rev == bootstrap.libraries."unsafe-coerce".rev;
    assert inputs.purust-assert.rev == bootstrap.libraries."assert".rev;
    {
      overlays = {
        purescript = inputs.purescript-overlay.overlays.default;
        spago = inputs.mkSpagoDerivation.overlays.default;
      };

      packages = forAllSystems (system:
        let
          pkgs = pkgsFor system;
          purust = import ./nix/purust.nix { inherit pkgs inputs; };
        in
        {
          inherit purust;
          default = purust;
        });

      apps = forAllSystems (system:
        let
          app = {
            type = "app";
            program = "${self.packages.${system}.purust}/bin/purust";
            meta.description = "Autonomous PureScript-to-Rust compiler (embedded mu + PBO)";
          };
        in
        {
          purust = app;
          default = app;
        });

      checks = forAllSystems (system:
        import ./nix/checks.nix {
          pkgs = pkgsFor system;
          packages = self.packages.${system};
        });

      devShells = forAllSystems (system:
        let
          pkgs = pkgsFor system;
        in
        {
          # Compiler and full application development shell (opens quickly without
          # rebuilding packages.purust on every source edit).
          default = pkgs.mkShell {
            name = "purust";
            packages = [
              # Rust toolchain for generated workspaces, runtime crates, and native bootstrap
              pkgs.rustc
              pkgs.cargo
              pkgs.clippy
              pkgs.rustfmt
              pkgs.rust-analyzer

              # PureScript and editor/LSP tooling (stock purs 0.15.16 for JS host
              # builds and purs ide LSP; purust itself compiles apps via embedded mu)
              pkgs.spago-bin.spago-1_0_3
              pkgs.purs-bin.purs-0_15_16
              pkgs.purs-tidy
              pkgs.purescript-language-server

              # JS host bundling and repository tooling
              pkgs.nodejs_24
              pkgs.esbuild
              pkgs.git
              pkgs.nixpkgs-fmt
            ];
            shellHook = ''
              echo "purust dev shell: Rust $(rustc --version | cut -d' ' -f2), Cargo, Spago 1.0.3, PureScript LSP, Node $(node --version)"
            '';
          };

          # Ready-to-use shell for downstream PureScript-to-Rust applications.
          application = pkgs.mkShell {
            name = "purust-application";
            packages = [
              self.packages.${system}.purust
              pkgs.rustc
              pkgs.cargo
              pkgs.spago-bin.spago-1_0_3
              pkgs.purs-bin.purs-0_15_16
              pkgs.purs-tidy
              pkgs.purescript-language-server
              pkgs.git
            ];
            shellHook = ''
              echo "purust application shell: $(purust --version), Rust $(rustc --version | cut -d' ' -f2), Spago 1.0.3, PureScript LSP"
            '';
          };
        });

      formatter = forAllSystems (system: (pkgsFor system).nixpkgs-fmt);
    };
}
