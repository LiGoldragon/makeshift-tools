{
  description = "Makeshift tools and their self-contained test environment";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";

  inputs.ethos-zero.url = "github:LiGoldragon/ethos-zero/70b93e41271d0633e61a11f6eb26eec30ff00599";
  inputs.tree-sitter-ethos = {
    url = "github:LiGoldragon/tree-sitter-ethos";
    flake = false;
  };
  inputs.tree-sitter-datom = {
    url = "github:LiGoldragon/tree-sitter-dotos";
    flake = false;
  };

  outputs = { self, nixpkgs, ethos-zero, tree-sitter-ethos, tree-sitter-datom }:
    assert ethos-zero.rev == builtins.baseNameOf (builtins.fromJSON (builtins.readFile ./book-ethos.json)).validator;
    let
      systems = [ "x86_64-linux" "aarch64-linux" ];
      forSystems = nixpkgs.lib.genAttrs systems;
      testInputs = pkgs: with pkgs; [
        babashka
        chromium
        inotify-tools
        python3
        # setsid, which herdr-session.clj starts a Herdr server with.
        util-linux
        git
        bash
        coreutils
        nix
        tree-sitter
        pngcheck
        stdenv.cc
      ];
      testEnvironment = pkgs: {
        BOOK_ETHOS = pkgs.writeText "book-ethos-test.json" (builtins.toJSON {
          validator = "${ethos-zero.packages.${pkgs.stdenv.hostPlatform.system}.default}/bin/ethos-zero";
        });
        BOOK_GRAMMARS = pkgs.writeText "book-grammars-test.json" (builtins.toJSON (
          let authored = builtins.fromJSON (builtins.readFile ./book-grammars.json);
          in authored // {
            grammars = authored.grammars // {
              rust = authored.grammars.rust // { source = "${pkgs.tree-sitter-grammars.tree-sitter-rust.src}"; };
              bash = authored.grammars.bash // { source = "${pkgs.tree-sitter-grammars.tree-sitter-bash.src}"; };
              ethos = authored.grammars.ethos // { source = "${tree-sitter-ethos}"; };
              datom = authored.grammars.datom // { source = "${tree-sitter-datom}"; };
            };
          }
        ));
        FONTCONFIG_FILE = pkgs.makeFontsConf { fontDirectories = [ pkgs.dejavu_fonts ]; };
          BOOK_MERMAID_BUNDLE = pkgs.fetchurl {
            url = "https://cdn.jsdelivr.net/npm/mermaid@11.16.1/dist/mermaid.min.js";
            hash = "sha256-GDJ773DZb7UF/nKH2fanNi6/B/9ldt36/7Ggbz4aKVQ=";
          };
          BOOK_MERMAID_CHROMIUM = "${pkgs.chromium}/bin/chromium";
      };
      # A wrapper may load only these scripts and sibling assets. Keep the
      # package independent of documentation, tests, and other tools here.
      bookSource = nixpkgs.lib.fileset.toSource {
        root = ./.;
        fileset = nixpkgs.lib.fileset.unions [
          ./book-build.clj
          ./book-chart-style.clj
          ./book-chart-style.json
          ./book-check.clj
          ./book-code.html
          ./book-ethos.json
          ./book-fence-languages.json
          ./book-grammars.json
          ./book-mermaid.clj
          ./book-xy-chart-fit.js
          ./book-chart-witness.js
          ./book-proposal.clj
          ./book-tools.clj
        ];
      };
      runtimeInputs = pkgs: with pkgs; [ babashka git nix coreutils tree-sitter pngcheck stdenv.cc ];
      # The installed commands: each runs its packaged script with the pinned
      # babashka, tree-sitter, compiler, ethos-zero and grammars on its path.
      bookTools = pkgs:
        let
          version = "0.1.34";
          environment = testEnvironment pkgs;
          command = name: pkgs.writeShellScriptBin name ''
            export PATH=${pkgs.lib.makeBinPath (runtimeInputs pkgs)}:$PATH
            export BOOK_ETHOS=${environment.BOOK_ETHOS}
            export BOOK_GRAMMARS=${environment.BOOK_GRAMMARS}
            ${pkgs.lib.optionalString (name == "book-check" || name == "book-build") ''
              export BOOK_MERMAID_BUNDLE=${environment.BOOK_MERMAID_BUNDLE}
              export BOOK_MERMAID_CHROMIUM=${environment.BOOK_MERMAID_CHROMIUM}
              export FONTCONFIG_FILE=${environment.FONTCONFIG_FILE}
            ''}
            # tree-sitter keeps one compiled parser per language name in its cache;
            # a cache of this package's own grammars cannot hold another version's parser.
            export XDG_CACHE_HOME="''${XDG_CACHE_HOME:-$HOME/.cache}/book-tools/$(basename "$BOOK_GRAMMARS" | cut -c1-32)"
            exec bb ${bookSource}/${name}.clj "$@"
          '';
        in pkgs.symlinkJoin {
          name = "book-tools-${version}";
          inherit version;
          paths = map command [ "book-tools" "book-build" "book-check" ];
        };
    in {
      packages = forSystems (system: {
        default = bookTools nixpkgs.legacyPackages.${system};
        book-tools = bookTools nixpkgs.legacyPackages.${system};
      });

      devShells = forSystems (system:
        let pkgs = nixpkgs.legacyPackages.${system};
        in {
          default = pkgs.mkShell ((testEnvironment pkgs) // {
            packages = testInputs pkgs;
            shellHook = ''
              export XDG_CACHE_HOME="$(mktemp -d)"
              export BOOK_NOTICE_CONFIGURATION="$PWD/test/refusal-notice-off.datom"
            '';
          });
        });

      checks = forSystems (system:
        let pkgs = nixpkgs.legacyPackages.${system};
        in {
          tests = pkgs.stdenvNoCC.mkDerivation ((testEnvironment pkgs) // {
            pname = "makeshift-tools-tests";
            version = "0";
            src = self;
            nativeBuildInputs = testInputs pkgs;
            dontConfigure = true;
            buildPhase = ''
              runHook preBuild
              export HOME="$TMPDIR/home"
              mkdir -p "$HOME"
              bb test
              runHook postBuild
            '';
            installPhase = ''
              touch "$out"
            '';
          });
        });
    };
}
