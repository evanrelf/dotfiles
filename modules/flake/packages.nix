{ inputs, ... }:

{
  perSystem = { pkgs, system, ... }:
    let
      pkgs-stable = inputs.nixpkgs.legacyPackages.${system};

      pkgs-master = inputs.nixpkgs-master.legacyPackages.${system};

      gprefix = drv:
        pkgs.runCommandLocal "gprefix-${drv.name}" { } ''
          mkdir -p "$out/bin"
          for bin in ${drv}/bin/*; do
            ln -s "$bin" "$out/bin/g$(basename $bin)"
          done
          ln -s ${drv}/share "$out/share"
        '';

      go = { name, src ? inputs.${name}.outPath, vendorHash ? null }:
        pkgs.buildGoModule (attrs: {
          inherit name src vendorHash;
        });

      rust = rustNaersk;

      crane =
        inputs.crane.mkLib pkgs;

      rustCrane = { name, src, cargoLock ? null }:
        let
          commonArgs = {
            pname = name;
            version = "0.0.0";
            src = crane.cleanCargoSource src;
            strictDeps = true;
          };
          cargoArtifacts = crane.buildDepsOnly commonArgs;
        in
        crane.buildPackage (commonArgs // { inherit cargoArtifacts; });

      rustNaersk = { name, src, cargoLock ? null }:
        pkgs.naersk.buildPackage { inherit name src; };

      rustNixpkgs = { name, src, cargoLock ? { } }:
        pkgs.rustPlatform.buildRustPackage (attrs: {
          inherit name src;
          cargoLock = (attrs.cargoLock or { }) // {
            lockFile = "${attrs.src}/Cargo.lock";
          } // cargoLock;
        });

      # TODO: Add `zig` function to easily package Zig projects.
    in
    {
      packages = {
        coreutils-gprefix =
          (pkgs.coreutils.override {
            singleBinary = false;
            withPrefix = true;
          }).overrideAttrs (attrs: {
            doCheck = false;
          });

        evanrelf-fish =
          let
            fish-colored-man =
              pkgs-master.fishPlugins.buildFishPlugin {
                pname = "fish-colored-man";
                version = "0-unstable-2021-07-15";
                src = pkgs.fetchFromGitHub {
                  owner = "decors";
                  repo = "fish-colored-man";
                  rev = "1ad8fff696d48c8bf173aa98f9dff39d7916de0e";
                  hash = "sha256-uoZ4eSFbZlsRfISIkJQp24qPUNqxeD0JbRb/gVdRYlA=";
                };
              };
          in
          pkgs-master.wrapFish {
            pluginPkgs = with pkgs-master.fishPlugins; [
              fish-colored-man
              fzf
            ];
          };

        evanrelf-prompt =
          rustCrane {
            name = "evanrelf-prompt";
            src = ../../src/evanrelf-prompt;
          };

        findutils-gprefix =
          gprefix pkgs.findutils;

        gawkInteractive-gprefix =
          gprefix pkgs.gawkInteractive;

        gnugrep-gprefix =
          gprefix pkgs.gnugrep;

        gnused-gprefix =
          gprefix pkgs.gnused;

        hsl =
          rust {
            name = "hsl";
            src = inputs.hsl.outPath;
          };

        indigo =
          inputs.indigo.packages.${system}.default;

        infer-indent =
          rust {
            name = "infer-indent";
            src = ../../src/infer-indent;
          };

        jj-hunk =
          pkgs.rustPlatform.buildRustPackage (attrs: {
            pname = "jj-hunk";
            version = "0.5.1";
            src = pkgs.fetchFromGitHub {
              owner = "laulauland";
              repo = "jj-hunk";
              tag = "v${attrs.version}";
              hash = "sha256-Pe0rLEUMXmq+8eUMmjuu5KvFJ/aN53bTQ6/1rE2YcT0=";
            };
            cargoHash = "sha256-tO4oGY92AieYb1SY3ylWSkOlcIKadbZLKOY6nTzXo48=";
            nativeCheckInputs = [ pkgs.jujutsu ];
          });

        jujutsu =
          pkgs-master.jujutsu;

        kakoune =
          let
            sources = {
              better-haskell-kak = inputs.better-haskell-kak.outPath;
              byline-kak = inputs.byline-kak.outPath;
            };
          in
          pkgs.wrapKakoune pkgs.kakoune-unwrapped {
            plugins =
              builtins.attrValues
                (builtins.mapAttrs
                  (name: src: pkgs.kakouneUtils.buildKakounePluginFrom2Nix {
                    inherit name src;
                  })
                  sources);
          };

        pancase =
          rust {
            name = "pancase";
            src = inputs.pancase.outPath;
          };

        reach =
          rustCrane {
            name = "reach";
            src = inputs.reach.outPath;
          };

        roc =
          # NOTE: `roc version` displays the wrong version number.
          pkgs-master.roc.overrideAttrs (attrs: {
            version = "0.1.0";
            src = pkgs.fetchFromGitHub {
              owner = "roc-lang";
              repo = "roc";
              tag = "0.1.0";
              hash = "sha256-eYy8v4RcU7+yzFRZSS17on/hErx1Czv6hIZnUdPL3ZQ=";
            };
            dontCheck = true;
          });

        shrink-conflicts =
          rust {
            name = "shrink-conflicts";
            src = pkgs.fetchFromGitHub {
              owner = "asayers";
              repo = "shrink-conflicts";
              rev = "34e4f28677bc1cdba181c39b3b6f3e829ec26102";
              hash = "sha256-V7vGiBq8jfc8eSFHwStoblnNN0fRLXL1UBlkQWst3Fo=";
            };
          };

        zig =
          inputs.zig-overlay.packages.${system}.default;
      };
    };
}
