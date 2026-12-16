{
  description = "larp-tools: the Forgejo client and the A/B tools for working on larp";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
    rust-overlay = {
      url = "github:oxalica/rust-overlay";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs =
    {
      self,
      nixpkgs,
      rust-overlay,
    }:
    let
      system = "x86_64-linux";
      pkgs = import nixpkgs {
        inherit system;
        overlays = [ rust-overlay.overlays.default ];
      };
      inherit (pkgs) lib;

      # The Rust workspace, with larp's toolchain (rust/rust-toolchain.toml).
      rustToolchain = pkgs.rust-bin.fromRustupToolchainFile ./rust/rust-toolchain.toml;
      rustPlatform = pkgs.makeRustPlatform {
        cargo = rustToolchain;
        rustc = rustToolchain;
      };
      rustSrc = lib.fileset.toSource {
        root = ./rust;
        fileset = lib.fileset.unions [
          ./rust/Cargo.toml
          ./rust/Cargo.lock
          ./rust/rustfmt.toml
          ./rust/ab-common
          ./rust/ab-protocol
          ./rust/shader-info-core
          ./rust/translate-ab
          ./rust/pipeline-ab
          # pipeline-ab embeds the bench's source.
          ./rust/adapters/pipeline-bench
        ];
      };
      rustCommon = {
        version = "0.0.0";
        src = rustSrc;
        cargoLock.lockFile = ./rust/Cargo.lock;
      };
      rustBinary =
        name:
        rustPlatform.buildRustPackage (
          rustCommon
          // {
            pname = name;
            cargoBuildFlags = [
              "-p"
              name
            ];
            # The workspace's tests run once, in checks.rust-tests.
            doCheck = false;
            meta.mainProgram = name;
          }
        );
      # A check that runs one cargo command over the whole workspace, offline.
      rustCheck =
        name: command:
        rustPlatform.buildRustPackage (
          rustCommon
          // {
            pname = name;
            nativeBuildInputs = [ pkgs.git ];
            buildPhase = ''
              runHook preBuild
              export HOME=$TMPDIR
              ${command}
              runHook postBuild
            '';
            doCheck = false;
            installPhase = "touch $out";
          }
        );

      # The Haskell package, from the committed .cabal (package.yaml is left out
      # of the source so cabal2nix cannot regenerate it; checks.hpack keeps the two
      # in step). -Werror only here, so warnings never block editing.
      hsPkgs = pkgs.haskellPackages;
      hsSrc = lib.fileset.toSource {
        root = ./.;
        fileset = lib.fileset.unions [
          ./larp-tools.cabal
          ./AGENTS.md
          ./LICENSE
          ./docs/agents
          # the module fences, which ModuleRulesTest reads
          ./.hlint.yaml
          ./config.example.toml
          ./spec
          ./app
          ./src
          ./test
          # shader info's adapter (installed as data files) and the protocol's
          # shared fixtures, which the suite reads
          ./rust/adapters/shader-info
          ./rust/ab-protocol/src
          ./rust/ab-protocol/fixtures
          ./rust/shader-info-core/src
        ];
      };
      # The suite runs git, zip and unzip on scratch repositories and folders
      # (LarpTools.GitTest, LarpTools.Publish.StepsTest). The installed tool
      # finds zip and unzip (publish) after the user's own PATH.
      larp-tools = lib.pipe (hsPkgs.callCabal2nix "larp-tools" hsSrc { }) [
        (pkgs.haskell.lib.compose.appendConfigureFlag "--ghc-option=-Werror")
        (pkgs.haskell.lib.compose.addTestToolDepends [
          pkgs.git
          pkgs.zip
          pkgs.unzip
        ])
        (pkgs.haskell.lib.compose.overrideCabal (drv: {
          buildTools = (drv.buildTools or [ ]) ++ [ pkgs.makeWrapper ];
          postInstall = (drv.postInstall or "") + ''
            wrapProgram $out/bin/larp-tools --suffix PATH : ${
              lib.makeBinPath [
                pkgs.zip
                pkgs.unzip
              ]
            }
          '';
        }))
      ];
      hsDirs = "app src test";
      # A check that runs a command in a copy of the repository's tracked files.
      repoCheck =
        name: inputs: command:
        pkgs.runCommand name { nativeBuildInputs = inputs; } ''
          cp -r ${self} src && chmod -R u+w src && cd src
          ${command}
          touch $out
        '';
    in
    {
      packages.${system} = {
        default = larp-tools;
        inherit larp-tools;
        translate-ab = rustBinary "translate-ab";
        pipeline-ab = rustBinary "pipeline-ab";
      };

      checks.${system} = {
        # The test suite runs in the package's build.
        inherit (self.packages.${system}) larp-tools translate-ab pipeline-ab;
        hlint = repoCheck "hlint" [ hsPkgs.hlint ] "hlint ${hsDirs}";
        fourmolu = repoCheck "fourmolu" [ hsPkgs.fourmolu ] "fourmolu --mode check ${hsDirs}";
        hpack = repoCheck "hpack" [ hsPkgs.hpack pkgs.diffutils ] ''
          cp larp-tools.cabal committed.cabal
          hpack --force >/dev/null
          diff -u committed.cabal larp-tools.cabal \
            || { echo "larp-tools.cabal is stale: run hpack"; exit 1; }
        '';
        nixfmt = repoCheck "nixfmt" [ pkgs.nixfmt ] "nixfmt --check flake.nix";
        markdownlint = repoCheck "markdownlint" [ pkgs.markdownlint-cli2 ] ''
          markdownlint-cli2
        '';
        rust-tests = rustCheck "rust-tests" "cargo test --workspace --offline --frozen";
        rust-clippy = rustCheck "rust-clippy" "cargo clippy --workspace --all-targets --offline --frozen -- -D warnings";
        # rustfmt over every .rs file, the adapters included (they are outside the workspace).
        rust-fmt = pkgs.runCommand "rust-fmt" { nativeBuildInputs = [ rustToolchain ]; } ''
          cd ${./rust}
          find . -name '*.rs' -not -path './target/*' -print0 \
            | xargs -0 rustfmt --check --edition 2024 --config-path rustfmt.toml
          touch $out
        '';
      };

      # `nix fmt`: Haskell, Rust and Nix, in place.
      formatter.${system} = pkgs.writeShellApplication {
        name = "larp-tools-fmt";
        runtimeInputs = [
          hsPkgs.fourmolu
          rustToolchain
          pkgs.nixfmt
          pkgs.git
          pkgs.findutils
        ];
        text = ''
          cd "$(git rev-parse --show-toplevel)"
          fourmolu --mode inplace ${hsDirs}
          find rust -name '*.rs' -not -path 'rust/target/*' -print0 \
            | xargs -0 rustfmt --edition 2024 --config-path rust/rustfmt.toml
          nixfmt flake.nix
        '';
      };

      devShells.${system}.default = hsPkgs.shellFor {
        packages = _: [ larp-tools ];
        withHoogle = false;
        nativeBuildInputs = [
          hsPkgs.cabal-install
          hsPkgs.haskell-language-server
          hsPkgs.hlint
          hsPkgs.fourmolu
          hsPkgs.hpack
          rustToolchain
          pkgs.nixfmt
          pkgs.markdownlint-cli2
        ];
      };
    };
}
