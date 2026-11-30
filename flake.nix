{
  description = "Personal Emacs configuration";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs";
    flake-parts.url = "github:hercules-ci/flake-parts";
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
      }: {
        packages.default = pkgs.callPackage ./nix {
          emacs = pkgs.emacs-pgtk;
          fonts = [
            inputs.iosevka-cadmus.packages.${system}.iosevka-cadmus-emacs-nerd-font
            pkgs.atkinson-hyperlegible-next
          ];
          modules = [
            "base"
            "evil"
            "evil-pickers"
            "palette"
            "ui"
            "solaire"
            "complete"
            "vertico"
            "embark"
            "python"
            "rust"
          ];
        };

        checks = {
          default = pkgs.runCommand "jormungandr-check" {} ''
            export HOME=$TMPDIR XDG_STATE_HOME=$TMPDIR/state
            ${pkgs.lib.getExe self'.packages.default} --fg-daemon=check -l ${./tests/check.el}
            touch $out
          '';

          keys = pkgs.runCommand "jormungandr-keys-check" {} ''
            export HOME=$TMPDIR XDG_STATE_HOME=$TMPDIR/state
            ${pkgs.lib.getExe self'.packages.default} --fg-daemon=keys-check \
              -l ${./tests/keys-tests.el} --eval "(let ((noninteractive t)) (ert-run-tests-batch-and-exit))"
            touch $out
          '';
          colours = pkgs.runCommand "jormungandr-colour-check" {} ''
            export HOME=$TMPDIR XDG_STATE_HOME=$TMPDIR/state
            ${pkgs.lib.getExe self'.packages.default} --fg-daemon=colour-check \
              -l ${./tests/colour-tests.el} --eval "(let ((noninteractive t)) (ert-run-tests-batch-and-exit))"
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
