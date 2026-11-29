{
  description = "Personal Emacs configuration";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs";
    flake-parts.url = "github:hercules-ci/flake-parts";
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
        ...
      }: {
        # Any Emacs >= 31.1 works: `.override { emacs = ...; }'.
        packages.default = pkgs.callPackage ./nix {
          emacs = pkgs.emacs-pgtk;
          modules = [
            "base"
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

        checks.default = pkgs.runCommand "jormungandr-check" {} ''
          export HOME=$TMPDIR XDG_STATE_HOME=$TMPDIR/state
          ${pkgs.lib.getExe self'.packages.default} --fg-daemon=check -l ${./tests/check.el}
          touch $out
        '';

        checks.colours = pkgs.runCommand "jormungandr-colour-check" {} ''
          export HOME=$TMPDIR XDG_STATE_HOME=$TMPDIR/state
          ${pkgs.lib.getExe self'.packages.default} --fg-daemon=colour-check \
            -l ${./tests/colour-tests.el} --eval "(let ((noninteractive t)) (ert-run-tests-batch-and-exit))"
          touch $out
        '';

        devShells.default = pkgs.mkShell {
          packages = with pkgs; [
            nixd
            nil
            npins
            rust-analyzer
            direnv
            just
            # FIXME: remove on new release of statix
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
