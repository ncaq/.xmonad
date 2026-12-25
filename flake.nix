{
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.11";
    flake-parts = {
      url = "github:hercules-ci/flake-parts";
      inputs.nixpkgs-lib.follows = "nixpkgs";
    };
    treefmt-nix = {
      url = "github:numtide/treefmt-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    gtk2hs = {
      url = "github:ncaq/gtk2hs/260805611e54e60383c1d98c5c0a29ad9c2efe7f";
      flake = false;
    };
  };

  outputs =
    inputs:
    inputs.flake-parts.lib.mkFlake { inherit inputs; } {
      systems = [
        "aarch64-linux"
        "x86_64-linux"
      ];

      imports = [ inputs.treefmt-nix.flakeModule ];

      perSystem =
        {
          pkgs,
          config,
          lib,
          ...
        }:
        let
          # `cabal.project`の`with-compiler`で指定したGHCバージョンを尊重し、
          # 対応するnixpkgsのパッケージセットを選択します。
          # こうすることでGHCバージョンの管理が`cabal.project`に一元化されます。
          cabalHaskellGhcVersion =
            let
              m = builtins.match ".*with-compiler:[[:space:]]*ghc-([0-9.]+).*" (
                builtins.readFile ./cabal.project
              );
            in
            if m == null then throw "cabal.projectにwith-compilerが見つかりません" else builtins.head m;
          haskellPackages =
            pkgs.haskell.packages."ghc${builtins.replaceStrings [ "." ] [ "" ] cabalHaskellGhcVersion}".override
              {
                overrides = hself: hsuper: {
                  # gtk2hs packages from inputs.gtk2hs
                  # gtk2hsの固定はここだけで行い、`cabal.project`には`source-repository-package`を書きません。
                  # 書くとdevShellのcabalがNixでビルド済みのgtk2hsを使わずにソースからビルドしようとして、
                  # haskell-language-serverがプロジェクトを読み込めなくなります。
                  # callCabal2nixの第3引数でpkg-config依存のHaskellパッケージ名との衝突を解決する。
                  # cabal2nixはpkgconfig-dependsもHaskellパッケージセットから探すため、
                  # glib, cairo等のシステムライブラリ名がHaskellパッケージ名と衝突して無限再帰になる。
                  gtk2hs-buildtools = hself.callCabal2nix "gtk2hs-buildtools" (inputs.gtk2hs + "/tools") { };
                  # cabal2nixはpkgconfig-dependsの名前をそのまま関数引数にするため、
                  # システムライブラリ名がHaskellパッケージ名と衝突する。
                  # 第3引数で明示的にシステムパッケージを渡して衝突を解決する。
                  glib = hself.callCabal2nix "glib" (inputs.gtk2hs + "/glib") {
                    inherit (pkgs) glib;
                  };
                  cairo = hself.callCabal2nix "cairo" (inputs.gtk2hs + "/cairo") {
                    inherit (pkgs) cairo;
                  };
                  gio = hself.callCabal2nix "gio" (inputs.gtk2hs + "/gio") {
                    system-glib = pkgs.glib;
                  };
                  pango = hself.callCabal2nix "pango" (inputs.gtk2hs + "/pango") {
                    inherit (pkgs) pango;
                  };
                  # cabal2nixはgtk3パッケージとして生成する(gtk/ディレクトリだがcabal名がgtk3)
                  gtk3 = hself.callCabal2nix "gtk3" (inputs.gtk2hs + "/gtk") {
                    inherit (pkgs) gtk3;
                  };

                  # xmobar with flags
                  xmobar = pkgs.haskell.lib.compose.enableCabalFlag "with_datezone" (
                    pkgs.haskell.lib.compose.enableCabalFlag "with_threaded" hsuper.xmobar
                  );

                  xmonad-launch = hself.callCabal2nix "xmonad-launch" inputs.self { };
                };
              };

          xmonad-helper-bin = pkgs.runCommand "xmonad-helper-bin" { } ''
            mkdir -p $out/bin
            cp ${./bin}/* $out/bin/
            chmod +x $out/bin/*
          '';

          # cabal2nixが生成する生のパッケージはライブラリとhaddockを出力に含み、
          # 依存するHaskellライブラリの`out`と`doc`が実行時の閉包に残ります。
          # 実行ファイルだけが必要なので`justStaticExecutables`で包んで、
          # ライブラリ、haddock、GHCへの参照を閉包から外します。
          # [xmonad-launchを`justStaticExecutables`で包んでHaskellライブラリとhaddockを閉包から外す · Issue #130 · ncaq/.xmonad](https://github.com/ncaq/.xmonad/issues/130)
          xmonad-launch-static = lib.pipe haskellPackages.xmonad-launch [
            pkgs.haskell.lib.compose.justStaticExecutables
            (pkgs.haskell.lib.compose.addBuildTool pkgs.removeReferencesTo)
            (pkgs.haskell.lib.compose.overrideCabal (drv: {
              # xmonadとxmobarはCabalが生成する`Paths_*`モジュールを`version`のためだけにimportしています。
              # `Paths_*`はbindirやlibdirなどの絶対パスを文字列リテラルとして持っているため、
              # 静的リンクされた実行ファイルにxmonadとxmobarのライブラリ出力への参照が残り、
              # そこからGHC本体まで閉包に引き込まれてしまいます。
              # 実行時には使われない参照なので、nixpkgsのマニュアルの指示通り`remove-references-to`で消します。
              # [Haskell - Nixpkgs Manual](https://nixos.org/manual/nixpkgs/unstable/#haskell-packaging-helpers)
              postInstall = (drv.postInstall or "") + ''
                find "$out/bin" -type f -exec remove-references-to \
                  -t ${haskellPackages.xmonad} \
                  -t ${haskellPackages.xmobar} \
                  -t ${lib.getBin haskellPackages.xmobar} \
                  {} +
              '';
            }))
          ];

          xmonad-launch-full = pkgs.symlinkJoin {
            name = "xmonad-launch-full";
            paths = with pkgs; [
              xmonad-launch-static
              imagemagick
              oxipng
              snixembed
              stalonetray
              xinput
              xmonad-helper-bin
            ];
          };
        in
        {
          packages = {
            default = xmonad-launch-full;
          };

          checks = {
            xmonad-launch = pkgs.haskell.lib.compose.appendConfigureFlags [
              "--ghc-options=-Werror"
            ] haskellPackages.xmonad-launch;
            formatting = config.treefmt.build.check inputs.self;
          };

          treefmt = {
            # yamlfmtはprettierと競合します。
            projectRootFile = "flake.nix";
            programs = {
              actionlint.enable = true;
              deadnix.enable = true;
              fourmolu.enable = true;
              hlint.enable = true;
              nixfmt.enable = true;
              prettier.enable = true;
              shellcheck.enable = true;
              shfmt.enable = true;
              statix.enable = true;
              typos = {
                enable = true;
                # 綴りの誤りは報告するだけにして、書き換えさせない。
                # 固有名詞や識別子が別の語へ黙って書き換わると、
                # コーディングエージェントなどが変更に気付かず混乱する。
                # 報告を見て、本当の誤りなら手で直し、正しい表記なら_typos.tomlへ登録する。
                autoFix = false;
              };
              zizmor.enable = true;
            };
            settings.formatter = {
              # cabal-gildのモジュール自動発見機能に対応するため、
              # Haskellソースファイルの変更も検知してcabal-gildを実行します。
              # treefmt-nixの上流では、
              # 変更されたファイルだけを修正したいと言われてマージされていませんが、
              # ローカルで使う分には問題ありません。
              # [fix(cabal): cabal-fmt and cabal-gild discover module by ncaq · Pull Request #384 · numtide/treefmt-nix](https://github.com/numtide/treefmt-nix/pull/384)
              cabal-gild = {
                command = lib.getExe (
                  pkgs.writeShellApplication {
                    name = "cabal-gild-wrapper";
                    runtimeInputs = with pkgs; [
                      git
                      haskellPackages.cabal-gild
                      parallel
                    ];
                    text = ''
                      git ls-files -z "*.cabal" | parallel --null "cabal-gild --io {}"
                    '';
                  }
                );
                includes = [
                  "*.cabal"
                  # Haskellソースファイルの変更を検知するために含める
                  "*.hs"
                  "*.lhs"
                  "*.hsc"
                  "*.chs"
                  "*.hsig"
                  "*.lhsig"
                ];
              };
              editorconfig-checker = {
                command = pkgs.editorconfig-checker;
                includes = [ "*" ];
              };
            };
          };

          devShells.default = haskellPackages.shellFor {
            packages = p: [ p.xmonad-launch ];
            nativeBuildInputs = with pkgs; [
              # treefmtで指定したプログラムの単体版。
              actionlint
              deadnix
              editorconfig-checker
              nixfmt
              prettier
              shellcheck
              shfmt
              statix
              typos
              zizmor

              # GitHub関連ツール。
              gh
              github-mcp-server

              # プロジェクト関連ツール。
              cabal-install
              fourmolu
              gtk3
              haskellPackages.cabal-gild
              # プロジェクトと同じGHCでビルドされたものでないとプロジェクトを読み込めません。
              haskellPackages.haskell-language-server
              hlint
            ];
          };
        };
    };

  nixConfig = {
    extra-substituters = [
      "https://cache.nixos.org/"
      "https://niks3-public.ncaq.net/"
      "https://ncaq.cachix.org/"
      "https://nix-community.cachix.org/"
    ];
    extra-trusted-public-keys = [
      "cache.nixos.org-1:6NCHdD59X431o0gWypbMrAURkbJ16ZPMQFGspcDShjY="
      "niks3-public.ncaq.net-1:e/B9GomqDchMBmx3IW/TMQDF8sjUCQzEofKhpehXl04="
      "ncaq.cachix.org-1:XF346GXI2n77SB5Yzqwhdfo7r0nFcZBaHsiiMOEljiE="
      "nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs="
    ];
    allow-import-from-derivation = true;
  };
}
