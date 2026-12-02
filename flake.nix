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
      # Match Laplace's Cadmus source revision.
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
            # One-cell icon glyphs for nerd-icons.
            pkgs.nerd-fonts.symbols-only
          ];
          inherit parsePackagesFromUsePackage;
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
          default = pkgs.runCommand "jormungandr-check" {} ''
            export HOME=$TMPDIR XDG_STATE_HOME=$TMPDIR/state
            ${emacs} --fg-daemon=check -l ${./tests/check.el}
            touch $out
          '';

          # Modules must not depend on load order. Load them forwards and
          # backwards and compare what a user can observe.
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

          # Type sessions in a real frame under a headless compositor and
          # fail if any command keeps the user waiting over 100 ms.
          session = pkgs.runCommand "jormungandr-session-check" {} ''
            export HOME=$TMPDIR XDG_STATE_HOME=$TMPDIR/state
            export XDG_RUNTIME_DIR=$TMPDIR/run WAYLAND_DISPLAY=wayland-check
            mkdir -m 700 $XDG_RUNTIME_DIR
            ${pkgs.weston}/bin/weston --backend=headless --socket=$WAYLAND_DISPLAY &
            while [ ! -e $XDG_RUNTIME_DIR/$WAYLAND_DISPLAY ]; do sleep 0.1; done
            ${emacs} -l ${./tests/org-tests.el} --eval "(add-hook 'window-setup-hook (lambda () (let ((noninteractive t)) (ert-run-tests-batch-and-exit))) 90)"
            ${emacs} -l ${./tests/session.el}
            touch $out
          '';

          # Rust connection policy, with no language server on PATH.
          rust = pkgs.runCommand "jormungandr-rust-check" {} ''
            export HOME=$TMPDIR XDG_STATE_HOME=$TMPDIR/state
            export RUST_FIXTURE=${./tests/fixtures/rust}
            ${emacs} --fg-daemon=rust-check -l ${./tests/rust-tests.el} \
              --eval "(let ((noninteractive t)) (ert-run-tests-batch-and-exit))"
            touch $out
          '';

          # Type Rust sessions against a live rust-analyzer. The tools
          # come from the check's PATH, as from a project devshell.
          rust-session =
            pkgs.runCommand "jormungandr-rust-session-check" {
              # As a project devshell would: Cargo, the compiler and linker,
              # the server and the debugger.
              nativeBuildInputs = with pkgs; [cargo rustc rust-analyzer stdenv.cc lldb];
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
