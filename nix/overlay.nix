final: prev:

with final.lib;
with final.haskell.lib;
let
  stripe-spec = builtins.fetchGit {
    url = "https://github.com/stripe/openapi";
    rev = "c48cf54aab65f4966ba285bdfaf86ed52f5fb70c";
  };
  yesod-fork = builtins.fetchGit {
    url = "https://github.com/NorfairKing/yesod";
    ref = "yesod-auth-ram";
    rev = "acc23b198c53dd89b04a18c317bc11d74d2495c3";
  };

  unlicensedGeneratedStripe = final.generateOpenAPIClient {
    name = "smos-stripe-client";
    configFile = ../stripe-client-gen.yaml;
    src = stripe-spec + "/openapi/spec3.yaml";
  };

  # The generator cannot declare a license, so we add the one smos is under.
  generatedStripe = final.runCommand "generated-smos-stripe-client"
    { nativeBuildInputs = [ final.cabal2nix ]; }
    ''
      cp -r ${unlicensedGeneratedStripe} $out
      chmod -R u+w $out
      cd $out
      cp ${../LICENSE} LICENSE
      sed -i '/^version:/a license:        MIT\nlicense-file:   LICENSE' smos-stripe-client.cabal
      cabal2nix . > default.nix
    '';

in
{
  fcitx-engines = final.fcitx5;

  smosDependencyGraph = final.makeDependencyGraph {
    name = "smos-dependency-graph";
    packages = builtins.attrNames final.smosReleasePackages;
    format = "svg";
    inherit (final) haskellPackages;
  };


  smosRelease = final.symlinkJoin {
    name = "smos-release";
    paths = attrValues final.smosReleasePackages;
    passthru = final.smosReleasePackages;
  };

  smosClientZipped = final.runCommand "release.zip" { } ''
    cd ${final.smosClientRelease}
    ${final.zip}/bin/zip $out -r .
  '';

  smosClientRelease = final.symlinkJoin {
    name = "smos-client-release";
    paths = attrValues final.smosClientPackages;
  };

  # Must not have the docs site
  # Should not have test suite executables
  smosClientPackages = builtins.removeAttrs final.smosReleasePackages [
    "smos-server-gen"
    "smos-docs-site"
  ];

  smosReleasePackages =
    let
      enableStatic = pkg:
        if final.stdenv.hostPlatform.isMusl
        then
          overrideCabal pkg
            (old:
              {
                configureFlags = (old.configureFlags or [ ]) ++ [
                  "--ghc-option=-optl=-static"
                  # Static
                  "--extra-lib-dirs=${final.gmp6.override { withStatic = true; }}/lib"
                  "--extra-lib-dirs=${final.zlib.static}/lib"
                  "--extra-lib-dirs=${final.numactl.overrideAttrs (_: { dontDisableStatic = true; })}/lib"
                  "--extra-lib-dirs=${final.libffi.overrideAttrs (_: { dontDisableStatic = true; })}/lib"
                  # for -ltinfo
                  "--extra-lib-dirs=${final.ncurses.override { enableStatic = true; }}/lib"
                ];
                enableSharedExecutables = false;
                enableSharedLibraries = false;

                postInstall = (old.postInstall or "") + ''
                  for b in $out/bin/*
                  do
                    if ldd "$b"
                    then
                      echo "ldd succeeded on $b, which may mean that it is not statically linked"
                      exit 1
                    fi
                  done
                '';
              })
        else pkg;

    in
    mapAttrs
      (_: pkg: justStaticExecutables (enableStatic pkg))
      final.haskellPackages.smosPackages;

  nixosModuleDocs =
    let
      smos-module = import ./nixos-module.nix
        {
          inherit (final.smosReleasePackages) smos-docs-site smos-server smos-web-server;
          inherit (final.haskellPackages) opt-env-conf;
        }
        {
          envname = "production";
        };
      eval = final.evalNixOSConfig {
        pkgs = final;
        modules = [
          smos-module
          { system.stateVersion = "24.11"; }
        ];
      };
    in
    (final.nixosOptionsDoc {
      options = eval.options;
      # TODO: Remove this again once opt-env-conf gnerates documentation for the looper settings.
      warningsAreErrors = false;
    }).optionsJSON;

  homeManagerModuleDocs =
    let
      smos-module = { pkgs, config, lib, ... }:
        (import ./home-manager-module.nix)
          {
            inherit (final) smosReleasePackages;
            inherit (pkgs.haskellPackages) opt-env-conf;
          }
          (
            final.lib.recursiveUpdate { inherit pkgs config lib; } {
              config.xdg.dataHome = "/home/user/.local/share";
              config.home.homeDirectory = "/home/user";
            }
          );
      eval = final.evalNixOSConfig {
        pkgs = final;
        modules = [
          { config._module.check = false; }
          { system.stateVersion = "24.11"; }
          smos-module
        ];
      };
    in
    (final.nixosOptionsDoc {
      options = eval.options;
      # TODO: Remove this again once opt-env-conf gnerates documentation for the looper settings.
      warningsAreErrors = false;
    }).optionsJSON;

  smosCasts =
    let
      castsDir = ../smos-docs-site/content/casts;
      castNames =
        builtins.map (removeSuffix ".yaml")
          (
            builtins.attrNames
              (
                filterAttrs
                  (p: v: v == "regular" && hasSuffix ".yaml" p)
                  (builtins.readDir castsDir)
              )
          );
      castDerivation = name: final.mkCastDerivationFunction { pkgs = final // final.smosReleasePackages; } {
        inherit name;
        src = ../smos-docs-site/content/casts + "/${name}.yaml";
        default-rows = 30;
        default-columns = 110;
        # debug = true;
      };
      casts = genAttrs castNames castDerivation;
    in
    final.linkFarm "smos-casts" casts;

  smosStylesheet =
    let
      bulma = builtins.fetchGit {
        url = "https://github.com/jgthms/bulma";
        rev = "c02757cd3043a4b30231c72dd01cd735c3b3672c";
      };
      bulma-carousel = final.fetchzip {
        url = "https://registry.npmjs.org/bulma-carousel/-/bulma-carousel-4.0.24.tgz";
        sha256 = "sha256-kLI2ij3lxuI1rFspizlCVYxdqfIC+abpWxNOg2ShtDY=";
      };
      bulma-pricingtable = final.fetchzip {
        url = "https://registry.npmjs.org/bulma-pricingtable/-/bulma-pricingtable-0.2.0.tgz";
        sha256 = "sha256-UX327JshHOPzN0Jxx3unUcBK1ejCdgFF24hOgrNDP9c=";
      };
    in
    final.stdenv.mkDerivation {
      name = "site-stylesheet.css";
      src = ../smos-web-assets/style/mybulma.scss;
      buildCommand = ''
        # Dependency submodules are fetched manually here
        # so that we don't have to fetch the submodules of smos
        # when importing smos from derivation.
        ln -s ${bulma} bulma
        ln -s ${bulma-carousel} bulma-carousel
        ln -s ${bulma-pricingtable} bulma-pricingtable
    
        # The file we want to compile
        # We need to copy this so that the relative path within it resolves to here instead of wherever we would link it from.
        cp $src mybulma.scss
        ${final.sass}/bin/scss \
          --sourcemap=none \
          mybulma.scss:index.css --style compressed
        cp index.css $out
      '';
    };

  generatedSmosStripeCode = generatedStripe;

  sqlite =
    if final.stdenv.hostPlatform.isMusl
    then
      prev.sqlite.overrideAttrs
        (old: {
          dontDisableStatic = true;
          # notify2.test races on the test harness's pointer table, because the
          # Tcl mutex that guards it is a no-op unless TCL_THREADS is defined.
          # It fails intermittently, in practice only on musl, so the glibc
          # sqlite stays as it is in the binary cache.
          # Remove this once nixpkgs' sqlite contains the upstream fix, see
          # https://github.com/NixOS/nixpkgs/pull/580124.
          patches = (old.patches or [ ]) ++ [
            (final.fetchpatch {
              url = "https://github.com/sqlite/sqlite/commit/c3e073420ff9e35ea80c783e3664e32449b5b703.patch";
              includes = [ "src/test1.c" "test/notify2.test" ];
              hash = "sha256-oHXttbYDq510kaYZEvoxG2zdBRN0lxeO0RvyYwwfhcE=";
            })
          ];
        })
    else prev.sqlite;

  haskellPackages =
    prev.haskellPackages.override (old: {
      overrides = final.lib.composeExtensions (old.overrides or (_: _: { })) (
        self: super:
          let
            smosPackages =
              let
                ownPkg = src:
                  overrideCabal (self.callPackage src { }) (old: {
                    doBenchmark = true;
                    doHaddock = false;
                    doCoverage = false;
                    doHoogle = false;
                    doCheck = false; # Off by default, on for coverables
                    hyperlinkSource = false;
                    enableLibraryProfiling = false;
                    enableExecutableProfiling = false;
                    configureFlags = (old.configureFlags or [ ]) ++ [
                      # Optimisations
                      "--ghc-options=-O2"
                      # Extra warnings
                      "--ghc-options=-Wincomplete-uni-patterns"
                      "--ghc-options=-Wincomplete-record-updates"
                      "--ghc-options=-Wpartial-fields"
                      "--ghc-options=-Widentities"
                      "--ghc-options=-Wredundant-constraints"
                      "--ghc-options=-Wcpp-undef"
                      "--ghc-options=-Wunused-packages"
                      "--ghc-options=-Werror"
                    ];
                  });
                smosPkg = name: buildStrictly (ownPkg (../. + "/${name}"));
                smosPkgWithComp = exeName: name: self.opt-env-conf.installManpagesAndCompletions [ exeName ] (smosPkg name);
                smosPkgWithOwnComp = name: smosPkgWithComp name name;
                withTZTestData = pkg: (overrideCabal pkg) (old: {
                  testDepends = (old.testDepends or [ ]) ++ [
                    final.tzdata
                  ];
                });
                withLinksChecked = exeName: pkg:
                  overrideCabal pkg (old: {
                    postInstall = (old.postInstall or "") + ''
                      $out/bin/${exeName} &
                      sleep 1
                      ${final.linkcheck}/bin/linkcheck http://localhost:8080 --fetchers 2 --log-level Info --check-fragments
                      ${final.seocheck}/bin/seocheck http://localhost:8080   --fetchers 2 --log-level LevelInfo
                      ${final.killall}/bin/killall ${exeName}
                    '';
                  });
                withStaticResources = pkg: resources: overrideCabal pkg (old: {
                  preConfigure =
                    let
                      copyResource = path: resource:
                        ''
                          local path="${path}"
                          mkdir --parents $(dirname "''$path")
                          ln -s ${resource} "''$path"
                        '';
                      copyScript = concatStringsSep "\n" (mapAttrsToList copyResource resources);
                    in
                    (old.preConfigure or "") + ''
                      ${copyScript}
                    '';
                });

                smos-web-assets = overrideCabal (smosPkg "smos-web-assets") (old: {
                  preConfigure = (old.preConfigure or "") + ''
                    export SMOS_STYLE=${final.smosStylesheet}
                    export SMOS_CASTS="${final.smosCasts}"
                  '';
                });
                docs-site-pkg = overrideCabal (smosPkgWithOwnComp "smos-docs-site") (old: {
                  preConfigure = (old.preConfigure or "") + ''
                    export SMOS_DOCS_NIXOS_MODULE_DOCS="${final.nixosModuleDocs}/share/doc/nixos/options.json"
                    export SMOS_DOCS_HOME_MANAGER_MODULE_DOCS="${final.homeManagerModuleDocs}/share/doc/nixos/options.json"
                    export SMOS_DOCS_DEPENDENCY_GRAPH="${final.smosDependencyGraph}/smos-dependency-graph.svg"

                    # Make the static build available as a download
                    ln -s ${final.pkgsMusl.smosClientZipped} content/assets/smos-release.zip
                  '';
                });
                smos-docs-site = withLinksChecked "smos-docs-site" (withStaticResources docs-site-pkg {
                  "static/font-awesome.css" = builtins.fetchurl {
                    url = "https://stackpath.bootstrapcdn.com/font-awesome/4.7.0/css/font-awesome.min.css";
                    sha256 = "sha256:1gch64hq7xc9jqvs7npsil2hwsigdjnvf78v1vpgswq3rhjyp6kr";
                  };
                  "static/favicon.ico" = builtins.fetchurl {
                    url = "https://cs-syd.eu/logo/res/favicon.ico";
                    sha256 = "sha256:0ahvcky6lrcpk2vd41558bjgh3x80mpkz4cl7smka534ypm5arz9";
                  };
                  "static/asciinema-player.js" = builtins.fetchurl {
                    url = "https://cdn.jsdelivr.net/npm/asciinema-player@3.7.1/dist/bundle/asciinema-player.min.js";
                    sha256 = "sha256:0wcmqgi7054p8szamnhib0zwcpd1qrnfmclmbj6qwkkzc2i1fkvh";
                  };
                  "static/asciinema-player.css" = builtins.fetchurl {
                    url = "https://cdn.jsdelivr.net/npm/asciinema-player@3.7.1/dist/bundle/asciinema-player.css";
                    sha256 = "sha256:14s938lkzh250sdy9lwxjg0px7p8dx4sfc4c6p0zf1yiradc9dm2";
                  };
                });
                smos-web-server = withStaticResources (smosPkgWithOwnComp "smos-web-server") {
                  "static/favicon.ico" = builtins.fetchurl {
                    url = "https://cs-syd.eu/logo/res/favicon.ico";
                    sha256 = "sha256:0ahvcky6lrcpk2vd41558bjgh3x80mpkz4cl7smka534ypm5arz9";
                  };
                  "static/jquery.js" = builtins.fetchurl {
                    url = "https://code.jquery.com/jquery-3.7.1.min.js";
                    sha256 = "sha256:06hb7y19azzim1k53d1gw78fq6whw7s1qj7hpxf08sqz4kfr76pw";
                  };
                  "static/xterm.js" = builtins.fetchurl {
                    url = "https://cdn.jsdelivr.net/npm/xterm@5.3.0/lib/xterm.min.js";
                    sha256 = "sha256:0pb5f3rjbpg7zz1zkd72vkwsma3pnj07mq46jj95yghy48dx67gw";
                  };
                  "static/xterm.css" = builtins.fetchurl {
                    url = "https://cdn.jsdelivr.net/npm/xterm@5.3.0/css/xterm.css";
                    sha256 = "sha256:0wj83vc6sp06lqkb2v972hq8fynca00rf17za51sshrvc0n3ybw3";
                  };
                  "static/xterm-attach.js" = builtins.fetchurl {
                    url = "https://cdn.jsdelivr.net/npm/xterm-addon-attach@0.9.0/lib/xterm-addon-attach.min.js";
                    sha256 = "sha256:121ghlh0g5h3vqbh4z18yj1dag5xs20iy45rky88b0iarpndv5sr";
                  };
                  "static/xterm-fit.js" = builtins.fetchurl {
                    url = "https://cdn.jsdelivr.net/npm/xterm-addon-fit@0.8.0/lib/xterm-addon-fit.min.js";
                    sha256 = "sha256:1qabf7dkj7q6bg31na0v2143iv4w9a6pjdml9brcsyj8qsamg3n7";
                  };
                  "static/asciinema-player.js" = builtins.fetchurl {
                    url = "https://cdn.jsdelivr.net/npm/asciinema-player@3.7.1/dist/bundle/asciinema-player.min.js";
                    sha256 = "sha256:0wcmqgi7054p8szamnhib0zwcpd1qrnfmclmbj6qwkkzc2i1fkvh";
                  };
                  "static/asciinema-player.css" = builtins.fetchurl {
                    url = "https://cdn.jsdelivr.net/npm/asciinema-player@3.7.1/dist/bundle/asciinema-player.css";
                    sha256 = "sha256:14s938lkzh250sdy9lwxjg0px7p8dx4sfc4c6p0zf1yiradc9dm2";
                  };
                  "static/bulma-carousel.js" = builtins.fetchurl {
                    url = "https://cdn.jsdelivr.net/npm/bulma-carousel@4.0.24/dist/js/bulma-carousel.min.js";
                    sha256 = "sha256:0cm7wj49qmbi9kp5hs3wc6vcr1h0d5h864pa5bc401nm5kppp958";
                  };
                };
                smos = overrideCabal (withTZTestData (smosPkgWithOwnComp "smos")) (old: {
                  postBuild = (old.postBuild or "") + ''
                    # Set up mime the types
                    mkdir -p $out/share/mime/packages
                    ln -s ${../mime/smos.mime-type} $out/share/mime/packages/smos.xml
                
                    # Set up the .desktop files
                    mkdir -p $out/share/applications
                    ln -s ${../mime/smos.desktop} $out/share/applications/smos.desktop
                  '';
                });
              in
              {
                inherit smos;
                "smos-e2e" = smosPkg "smos-e2e";
                "smos-data" = smosPkg "smos-data";
                "smos-data-gen" = smosPkg "smos-data-gen";
                "smos-cursor" = smosPkg "smos-cursor";
                "smos-cursor-gen" = smosPkg "smos-cursor-gen";
                "smos-directory" = smosPkg "smos-directory";
                "smos-directory-gen" = smosPkg "smos-directory-gen";
                "smos-report" = smosPkg "smos-report";
                "smos-report-gen" = smosPkg "smos-report-gen";
                "smos-report-cursor" = smosPkg "smos-report-cursor";
                "smos-report-cursor-gen" = smosPkg "smos-report-cursor-gen";
                "smos-query" = withTZTestData (smosPkgWithOwnComp "smos-query");
                "smos-single" = smosPkgWithOwnComp "smos-single";
                "smos-scheduler" = withTZTestData (smosPkgWithOwnComp "smos-scheduler");
                "smos-archive" = smosPkgWithOwnComp "smos-archive";
                "smos-calendar-import" = smosPkgWithOwnComp "smos-calendar-import";
                "smos-api" = smosPkg "smos-api";
                "smos-api-gen" = smosPkg "smos-api-gen";
                "smos-server" = smosPkgWithOwnComp "smos-server";
                "smos-server-gen" = smosPkg "smos-server-gen";
                "smos-client" = smosPkg "smos-client";
                "smos-sync" = smosPkgWithOwnComp "smos-sync";
                "smos-sync-gen" = smosPkg "smos-sync-gen";
                "smos-cli" = smosPkg "smos-cli";
                "smos-github" = smosPkgWithOwnComp "smos-github";
                "smos-jobhunt" = smosPkgWithOwnComp "smos-jobhunt";
                "smos-notify" = smosPkgWithOwnComp "smos-notify";
                "smos-stripe-client" = self.callPackage final.generatedSmosStripeCode { };
                inherit smos-web-assets;
                inherit smos-web-server;
                inherit smos-docs-site;
              };
            fixGHC = pkg:
              if final.stdenv.hostPlatform.isMusl
              then
                pkg.override
                  {
                    # To make sure that executables that need template
                    # haskell can be linked statically.
                    enableRelocatedStaticLibs = true;
                    enableShared = false;
                    enableDwarf = false;
                  }
              else pkg;
          in
          {
            ghc = fixGHC super.ghc;
            buildHaskellPackages = old.buildHaskellPackages.override (oldBuildHaskellPackages: {
              ghc = fixGHC oldBuildHaskellPackages.ghc;
            });

            inherit smosPackages;
            zip = dontCheck (enableCabalFlag (super.zip.override { bzlib-conduit = null; }) "disable-bzip2");

            # The test suite depends on postgres, which we don't need and fails
            # to build with static linking as-is.
            # If this doesn't work, we can also try to get postgres to build afteral:
            # https://github.com/nh2/static-haskell-nix/blob/88f1e2d57e3f4cd6d980eb3d8f99d5e60040ad54/survey/default.nix#L642
            esqueleto = dontCheck super.esqueleto;

            # Not actually broken, but the test suite is SUPER slow so we turn it off.
            servant-auth-server = unmarkBroken (dontCheck super.servant-auth-server);
            HaskellNet = doJailbreak (self.callCabal2nix "HaskellNet"
              (builtins.fetchGit {
                url = "https://github.com/codedownio/HaskellNet";
                rev = "f91e223b1299e33c24fb3054e115629d53822f39";
              })
              { });

            # Test suite segfaults
            shakespeare = dontCheck super.shakespeare;

            # The static build runs cabal2nix from the musl package set, and the
            # test suite of its language-nix dependency needs nix, which needs git,
            # which needs rustc, which needs jemalloc.
            # jemalloc's test suite fails on musl, whose sbrk always fails, unless
            # jemalloc is configured with --disable-dss, as upstream recommends in
            # https://github.com/jemalloc/jemalloc/issues/3056.
            # https://github.com/NixOS/nixpkgs/pull/590228 does that in nixpkgs.
            # Even with that fix, these tests would build that whole toolchain for
            # musl only to test a dependency, so they stay off.
            language-nix-unstable =
              if final.stdenv.hostPlatform.isMusl
              then dontCheck super.language-nix-unstable
              else super.language-nix-unstable;

            # yesod-auth does not build against crypton 1.1, which uses ram instead
            # of memory, until https://github.com/yesodweb/yesod/pull/1940 is released.
            # Remove this once nixpkgs has a yesod-auth release with the fix.
            yesod-auth = self.callCabal2nix "yesod-auth" (yesod-fork + "/yesod-auth") { };
          } // smosPackages
      );
    }
    );
}
