{
  inputs = {
    treefmt-nix.url = "github:numtide/treefmt-nix";
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    ghc-wasm-meta = {
      url = "git+https://github.com/haskell-wasm/ghc-wasm-meta?shallow=1";
      flake = false;
    };
    systems = {
      url = "path:./nix/systems.nix";
      flake = false;
    };
    # miso isn't on GitHub past 1.9 and nixpkgs has an old one; bump versions
    # by editing the URLs.
    miso = {
      url = "https://hackage.haskell.org/package/miso-1.14.0.0/miso-1.14.0.0.tar.gz";
      flake = false;
    };
    # JS libraries the page loads.
    three = {
      url = "https://registry.npmjs.org/three/-/three-0.187.0.tgz";
      flake = false;
    };
    browser-wasi-shim = {
      url = "https://registry.npmjs.org/@bjorn3/browser_wasi_shim/-/browser_wasi_shim-0.4.2.tgz";
      flake = false;
    };
    # hlint's rules for relude.
    relude-hints = {
      url = "file+https://raw.githubusercontent.com/kowainik/relude/v1.2.2.2/.hlint.yaml";
      flake = false;
    };
    # Connects the players of a room.
    trystero = {
      url = "file+https://esm.sh/@trystero-p2p/nostr@0.27.0/es2022/nostr.bundle.mjs";
      flake = false;
    };
  };

  outputs = {
    nixpkgs,
    systems,
    treefmt-nix,
    self,
    ...
  } @ inputs: let
    inherit (nixpkgs) lib;
    pkgsFor = lib.genAttrs (import systems) (system: import nixpkgs {inherit system;});
    eachSystem = f: lib.genAttrs (import systems) (system: f system pkgsFor.${system});
    treefmtFor = eachSystem (_system: pkgs: treefmt-nix.lib.evalModule pkgs ./nix/treefmt.nix);

    # The GHC everything uses: the wasm one from ghc-wasm-meta, and the native
    # one from nixpkgs for the dev shell and build tools.
    ghcVersion = "9.12";

    # The game and miso, added to a Haskell package set: the wasm one for the
    # build, a native one for HLS.
    localPackages = self: _: {
      miso = self.callCabal2nix "miso" inputs.miso {};
      mparkour = self.callCabal2nix "mparkour" (lib.fileset.toSource {
        root = ./.;
        # web/maps for the tests, which check that the game's maps load.
        fileset = lib.fileset.unions [./mparkour.cabal ./src ./app ./test ./web/maps];
      }) {};
    };
    wasmHaskellPackagesWith = pkgs: overrides:
      (pkgs.callPackage ./nix/wasm-haskell.nix {
        inherit (inputs) ghc-wasm-meta;
        inherit ghcVersion;
      }).extend
      (lib.composeExtensions localPackages overrides);
    # The game without optimization, so it rebuilds quickly.
    wasmHaskellPackages = pkgs:
      wasmHaskellPackagesWith pkgs (_: super: {
        mparkour = pkgs.haskell.lib.compose.disableOptimization super.mparkour;
      });
    # Optimized like cabal.project.release: -O2 for every package, with their
    # unfoldings exposed so GHC can specialise them for the game, and without
    # full laziness (see cabal.project.release).
    optimizedWasmHaskellPackages = pkgs:
      wasmHaskellPackagesWith pkgs (_: super: {
        mkDerivation = args:
          super.mkDerivation (args
            // {
              configureFlags =
                (args.configureFlags or [])
                ++ ["--enable-optimization=2" "--ghc-option=-fexpose-all-unfoldings" "--ghc-option=-fspecialise-aggressively" "--ghc-option=-fno-full-laziness"];
            });
      });
    wasmCabal = pkgs: pkgs.callPackage "${inputs.ghc-wasm-meta}/pkgs/wasm32-wasi-cabal.nix" {flavour = ghcVersion;};
    icons = pkgs: pkgs.callPackage ./nix/icons.nix {};
    # The site (nix/site.nix) built with a wasm package set.
    site = pkgs: haskellPackages:
      pkgs.callPackage ./nix/site.nix {
        wasmHaskellPackages = haskellPackages;
        inherit (inputs) three browser-wasi-shim trystero;
        icons = icons pkgs;
      };
  in {
    packages = eachSystem (_system: pkgs: let
      # The site and its server (nix/package.nix).
      game = haskellPackages: dev:
        pkgs.callPackage ./nix/package.nix {
          wasmHaskellPackages = haskellPackages;
          site = site pkgs haskellPackages;
          inherit dev;
        };
    in {
      # `nix run` serves the game on http://localhost:8000 (`nix run . -- PORT` for another port).
      default = game (wasmHaskellPackages pkgs) false;
      # `nix run .#dev`, run in the repository: the same, but the maps come
      # from web/maps, and the game reloads its map when it changes, for
      # editing courses in TrenchBroom (editor/README.md).
      dev = game (wasmHaskellPackages pkgs) true;
      # `nix run .#optimized`: optimized like the build CI deploys.
      optimized = game (optimizedWasmHaskellPackages pkgs) false;
      # `nix run .#single-file -- SITE_DIR OUT.html`: the site as one HTML file
      # that runs from disk (web/SingleFile.hs).
      single-file = pkgs.callPackage ./nix/single-file.nix {
        haskellPackages = (wasmHaskellPackages pkgs).buildHaskellPackages;
      };
    });

    # `nix flake check` runs the acceptance tests (test/Acceptance.hs)
    # natively, the end-to-end test in a browser, hlint and stan, and checks the
    # formatting, the size of the code and the length of its lines.
    checks = eachSystem (system: pkgs: let
      # Without the docs and the profiling library nixpkgs builds by default:
      # nothing here uses them, and the docs alone cost CI half a minute. (miso keeps
      # its profiling library: it comes from CI's cache.)
      native =
        (wasmHaskellPackages pkgs).buildHaskellPackages.extend
        (lib.composeExtensions localPackages (_: super:
          with pkgs.haskell.lib.compose; {
            miso = dontHaddock super.miso;
            mparkour = disableLibraryProfiling (dontHaddock super.mparkour);
          }));
    in {
      # Only what the tests need, so without miso.
      acceptance = with pkgs.haskell.lib.compose; doCheck (disableSharedLibraries (disableCabalFlag "game" (overrideCabal {executableHaskellDepends = [];} native.mparkour)));

      # On the optimized build, like the one CI deploys: some bugs only show
      # there.
      e2e = pkgs.callPackage ./nix/e2e.nix {
        site = site pkgs (optimizedWasmHaskellPackages pkgs);
        tests = lib.fileset.toSource {
          root = ./test;
          fileset = lib.fileset.unions [./test/e2e ./test/CourseRuns.hs];
        };
      };

      formatting = treefmtFor.${system}.config.build.check self;

      hlint = pkgs.runCommand "mparkour-hlint" {nativeBuildInputs = [pkgs.hlint];} ''
        cd ${lib.fileset.toSource {
          root = ./.;
          fileset = lib.fileset.unions [./.hlint.yaml ./src ./app ./test ./nix ./web/SingleFile.hs];
        }}
        ln -s ${inputs.relude-hints} $TMPDIR/relude.yaml # hlint wants that ending.
        hlint --hint=.hlint.yaml --hint=$TMPDIR/relude.yaml app nix src test web
        touch $out
      '';

      # Every line is one to maintain. Comments and blank lines don't count. Making them longer is no way out, but
      # calls of JS stay on one line.
      size = pkgs.runCommand "mparkour-size" {nativeBuildInputs = [pkgs.tokei pkgs.jq];} ''
        cd ${lib.fileset.toSource {
          root = ./.;
          fileset = lib.fileset.unions [./app ./src];
        }}
        tokei
        lines=$(tokei --output json | jq .Total.code)
        [ "$lines" -le 5000 ] || { echo "The game has $lines lines of code, and may have 5000."; exit 1; }
        ! grep -rnP '^(?!JS\().{181}' app src || { echo "These lines have more than 180 characters."; exit 1; }
        touch $out
      '';

      # Stan reads the .hie files GHC writes while it builds the game, and
      # fails the check on any observation .stan.toml doesn't turn off.
      stan =
        pkgs.haskell.lib.compose.overrideCabal (old: {
          pname = "mparkour-stan";
          doCheck = false;
          doHaddock = false;
          # The code itself isn't used, so it needs no optimization.
          configureFlags = (old.configureFlags or []) ++ ["--ghc-option=-fwrite-ide-info" "--ghc-option=-O0"];
          postBuild = ''
            cp ${./.stan.toml} .stan.toml
            ${lib.getExe native.stan} --hiedir dist
            ${lib.getExe native.stan} --hiedir dist --json-output | ${lib.getExe pkgs.jq} -e '.observations == []' > /dev/null
          '';
        })
        (pkgs.haskell.lib.compose.disableSharedLibraries native.mparkour);
    });

    devShells = eachSystem (system: pkgs: let
      native = (wasmHaskellPackages pkgs).buildHaskellPackages.extend localPackages;
    in {
      # Native GHC with the game's dependencies, cabal and HLS, for working on
      # the game. Also wasm32-wasi-ghc and wasm32-wasi-cabal for the wasm side.
      default = native.shellFor {
        packages = p: [p.mparkour];
        nativeBuildInputs = [
          self.formatter.${system}
          native.haskell-language-server
          native.stan
          pkgs.hlint
          pkgs.cabal-install
          (wasmHaskellPackages pkgs).ghc
          (wasmCabal pkgs)
        ];
      };

      # Node and Playwright with its Chromium, for the picture of links and the
      # end-to-end test: `node web/link-preview.mjs SITE_DIR`, `node test/e2e/play.mjs
      # SITE_DIR`. CI runs both on the site it deploys.
      e2e = pkgs.mkShellNoCC ({packages = [pkgs.nodejs_latest];} // import ./nix/playwright.nix pkgs);

      # Only the wasm toolchain and what packs the site, for building it with
      # wasm32-wasi-cabal and web/build-site.sh. CI uses it
      # (.github/workflows/deploy.yaml): it needs no native GHC, unlike the Nix
      # build, where nixpkgs compiles every package's Setup.hs natively.
      wasm = pkgs.mkShellNoCC {
        # The node wasm32-wasi-ghc runs, for post-link.mjs: a second one would
        # only grow the Nix store CI restores.
        packages = [(wasmHaskellPackages pkgs).ghc (wasmCabal pkgs) pkgs.nodejs_latest pkgs.binaryen pkgs.esbuild];
        THREE = inputs.three;
        BROWSER_WASI_SHIM = inputs.browser-wasi-shim;
        TRYSTERO = inputs.trystero;
        ICONS = icons pkgs;
      };
    });

    formatter = eachSystem (system: _pkgs: treefmtFor.${system}.config.build.wrapper);
  };
}
