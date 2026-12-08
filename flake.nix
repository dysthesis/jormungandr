{
  description = "Personal Emacs configuration";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs";
    flake-parts.url = "github:hercules-ci/flake-parts";
    emacs-overlay = {
      url = "github:nix-community/emacs-overlay";
      flake = false;
    };
    iosevka-cadmus = {
      url = "github:dysthesis/iosevka-cadmus/6a1a3212cb5dce2ab0c48c8192ac3e3e2a5cd2b8";
      inputs.flake-parts.follows = "flake-parts";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs = inputs @ {flake-parts, ...}:
    flake-parts.lib.mkFlake {inherit inputs;} {
      systems = [
        "x86_64-linux"
        "aarch64-linux"
        "aarch64-darwin"
      ];

      perSystem = {
        pkgs,
        self',
        system,
        ...
      }: let
        inherit (pkgs.callPackage (inputs.emacs-overlay + "/parse.nix") {}) parsePackagesFromUsePackage;
      in {
        packages.default = pkgs.callPackage ./nix {
          emacs = pkgs.emacs-pgtk;
          fonts = [
            inputs.iosevka-cadmus.packages.${system}.iosevka-cadmus-emacs-nerd-font
            pkgs.atkinson-hyperlegible-next
            pkgs.nerd-fonts.symbols-only
          ];
          inherit parsePackagesFromUsePackage;
        };

        packages.libafl = pkgs.rustPlatform.buildRustPackage {
          pname = "jormungandr-fuzz";
          version = "0.1.0";
          src = ./fuzz;
          cargoLock.lockFile = ./fuzz/Cargo.lock;
          meta.mainProgram = "jormungandr-fuzz";
        };

        apps = pkgs.lib.optionalAttrs pkgs.stdenv.hostPlatform.isLinux {
          fuzz = let
            runner = pkgs.writeShellApplication {
              name = "fuzz";
              runtimeInputs = with pkgs; [bubblewrap weston git nil coreutils];
              inheritPath = false;
              runtimeEnv = {
                FUZZ_EMACS = pkgs.lib.getExe self'.packages.default;
                FUZZ_EL = "${./tests/fuzz.el}";
                FUZZ_FIXTURES = "${./tests/fixtures/fuzz}";
              };
              text = pkgs.lib.removePrefix "#!/usr/bin/env bash\n" (builtins.readFile ./tests/fuzz.sh);
            };
          in {
            type = "app";
            program = pkgs.lib.getExe runner;
            meta.description = "Fuzz editing in a sandboxed Emacs frame";
          };
          libafl = {
            type = "app";
            program = pkgs.lib.getExe (pkgs.writeShellApplication {
              name = "libafl";
              runtimeEnv.FUZZ_RUNNER = self'.apps.fuzz.program;
              text = ''exec ${pkgs.lib.getExe self'.packages.libafl} "$@"'';
            });
            meta.description = "Fuzz the sandboxed Emacs frame, steered by coverage";
          };
        };

        checks = let
          emacs = pkgs.lib.getExe self'.packages.default;
          ert = name: file:
            pkgs.runCommand "jormungandr-${name}-check" {} ''
              export HOME=$TMPDIR XDG_STATE_HOME=$TMPDIR/state
              ${emacs} --fg-daemon=${name}-check -l ${file} \
                --eval "(let ((noninteractive t)) (ert-run-tests-batch-and-exit))"
              touch $out
            '';
        in {
          modules = assert import ./tests/modules.nix {
            inherit (pkgs) lib;
            inherit parsePackagesFromUsePackage;
          };
            pkgs.runCommand "jormungandr-modules-check" {} "touch $out";
          tangle = pkgs.runCommand "jormungandr-tangle-check" {nativeBuildInputs = [pkgs.emacs-pgtk];} ''
            export HOME=$TMPDIR TANGLE_SCRIPT=${./nix/tangle.el}
            emacs -Q --batch -l ${./tests/tangle-tests.el} -f ert-run-tests-batch-and-exit
            touch $out
          '';
          fuzz = pkgs.runCommand "jormungandr-fuzz-check" {nativeBuildInputs = [pkgs.emacs-pgtk];} ''
            export HOME=$TMPDIR
            emacs -Q --batch -l ${./tests/fuzz.el} -l ${./tests/fuzz-tests.el} \
              --eval "(let ((fuzz--exiting t)) (ert-run-tests-batch-and-exit))"
            touch $out
          '';
          # Magit runs git when it loads; the check loads it to validate options.
          default = pkgs.runCommand "jormungandr-check" {nativeBuildInputs = [pkgs.git pkgs.jujutsu];} ''
            export HOME=$TMPDIR XDG_STATE_HOME=$TMPDIR/state
            ${emacs} --fg-daemon=check -l ${./tests/check.el}
            touch $out
          '';

          # Results must not depend on module load order.
          order = pkgs.runCommand "jormungandr-order-check" {} ''
            export HOME=$TMPDIR XDG_STATE_HOME=$TMPDIR/state
            for order in forward reverse; do
              rm -rf $XDG_STATE_HOME
              export BEHAVIOUR_OUT=$TMPDIR/$order.eld
              if [ $order = reverse ]; then export JORMUNGANDR_REVERSE=1; fi
              ${emacs} --fg-daemon=order-$order -l ${./tests/behaviour.el}
            done
            diff -u $TMPDIR/forward.eld $TMPDIR/reverse.eld
            touch $out
          '';

          # Fail if any command in a real frame takes over 100 ms.
          session = pkgs.runCommand "jormungandr-session-check" {nativeBuildInputs = [pkgs.git];} ''
            export HOME=$TMPDIR XDG_STATE_HOME=$TMPDIR/state
            export XDG_RUNTIME_DIR=$TMPDIR/run WAYLAND_DISPLAY=wayland-check
            mkdir -m 700 $XDG_RUNTIME_DIR
            ${pkgs.weston}/bin/weston --backend=headless --socket=$WAYLAND_DISPLAY &
            while [ ! -e $XDG_RUNTIME_DIR/$WAYLAND_DISPLAY ]; do sleep 0.1; done
            ${emacs} -l ${./tests/org-tests.el} --eval "(add-hook 'window-setup-hook (lambda () (let ((noninteractive t)) (ert-run-tests-batch-and-exit))) 90)"
            ${emacs} -l ${./tests/session.el}
            touch $out
          '';

          rust = pkgs.runCommand "jormungandr-rust-check" {} ''
            export HOME=$TMPDIR XDG_STATE_HOME=$TMPDIR/state
            export RUST_FIXTURE=${./tests/fixtures/rust}
            ${emacs} --fg-daemon=rust-check -l ${./tests/rust-tests.el} \
              --eval "(let ((noninteractive t)) (ert-run-tests-batch-and-exit))"
            touch $out
          '';

          # Against a live rust-analyzer, with tools on PATH as in a devshell.
          rust-session =
            pkgs.runCommand "jormungandr-rust-session-check" {
              nativeBuildInputs = with pkgs; [cargo rustc rustfmt rust-analyzer stdenv.cc lldb];
              RUST_SRC_PATH = "${pkgs.rustPlatform.rustLibSrc}";
            } ''
              export HOME=$TMPDIR XDG_STATE_HOME=$TMPDIR/state
              export CARGO_HOME=$TMPDIR/cargo CARGO_NET_OFFLINE=true
              export RUST_FIXTURE=${./tests/fixtures/rust}
              export XDG_RUNTIME_DIR=$TMPDIR/run WAYLAND_DISPLAY=wayland-check
              mkdir -m 700 $XDG_RUNTIME_DIR
              ${pkgs.weston}/bin/weston --backend=headless --socket=$WAYLAND_DISPLAY &
              while [ ! -e $XDG_RUNTIME_DIR/$WAYLAND_DISPLAY ]; do sleep 0.1; done
              ${emacs} -l ${./tests/rust-session.el} -l ${./tests/session.el}
              touch $out
            '';

          lang = ert "lang" ./tests/lang-tests.el;
          complete = ert "complete" ./tests/complete-tests.el;
          org = ert "org" ./tests/org-tests.el;
          keys = ert "keys" ./tests/keys-tests.el;
          colours = ert "colour" ./tests/colour-tests.el;
          latency = ert "latency" ./tests/latency-tests.el;
          defer = ert "defer" ./tests/defer-tests.el;
          claude = ert "claude" ./tests/claude-tests.el;
          ui = ert "ui" ./tests/ui-tests.el;
          pair = ert "pair" ./tests/pair-tests.el;

          # Against a live tinymist, in a frame that can show PDF pages.
          typst = pkgs.runCommand "jormungandr-typst-check" {nativeBuildInputs = [pkgs.tinymist pkgs.typstyle];} ''
            export HOME=$TMPDIR XDG_STATE_HOME=$TMPDIR/state
            export XDG_RUNTIME_DIR=$TMPDIR/run WAYLAND_DISPLAY=wayland-check
            mkdir -m 700 $XDG_RUNTIME_DIR
            ${pkgs.weston}/bin/weston --backend=headless --socket=$WAYLAND_DISPLAY &
            while [ ! -e $XDG_RUNTIME_DIR/$WAYLAND_DISPLAY ]; do sleep 0.1; done
            # A question in a test would wait for input that never comes.
            timeout 300 ${emacs} -l ${./tests/typst-tests.el} --eval "(add-hook 'window-setup-hook (lambda () (let ((noninteractive t)) (ert-run-tests-batch-and-exit))) 90)"
            touch $out
          '';

          # Against a live Lean server.
          lean = pkgs.runCommand "jormungandr-lean-check" {nativeBuildInputs = [pkgs.lean4];} ''
            # Lean reads the time zone database.
            export TZDIR=${pkgs.tzdata}/share/zoneinfo
            export HOME=$TMPDIR XDG_STATE_HOME=$TMPDIR/state
            timeout 300 ${emacs} --fg-daemon=lean-check -l ${./tests/lean-tests.el} \
              --eval "(let ((noninteractive t)) (ert-run-tests-batch-and-exit))"
            touch $out
          '';

          # Against real Git and Jujutsu repositories.
          vc = pkgs.runCommand "jormungandr-vc-check" {nativeBuildInputs = [pkgs.git pkgs.jujutsu];} ''
            export HOME=$TMPDIR XDG_STATE_HOME=$TMPDIR/state
            ${emacs} --fg-daemon=vc-check -l ${./tests/vc-tests.el} \
              --eval "(let ((noninteractive t)) (ert-run-tests-batch-and-exit))"
            touch $out
          '';
        };

        devShells.default = pkgs.mkShell {
          packages = with pkgs; [
            nixd
            nil
            npins
            rust-analyzer
            direnv
            just
            # Use a pre-release revision until statix publishes a new release.
            (statix.overrideAttrs (_o: rec {
              src = fetchFromGitHub {
                owner = "oppiliappan";
                repo = "statix";
                rev = "43681f0da4bf1cc6ecd487ef0a5c6ad72e3397c7";
                hash = "sha256-LXvbkO/H+xscQsyHIo/QbNPw2EKqheuNjphdLfIZUv4=";
              };

              cargoDeps = pkgs.rustPlatform.importCargoLock {
                lockFile = src + "/Cargo.lock";
                allowBuiltinFetchGit = true;
              };
            }))
            deadnix
            alejandra
            defuddle-cli
          ];
        };
      };
    };
}
