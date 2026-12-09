{
  lib,
  emacs,
  emacsPackagesFor,
  makeWrapper,
  runCommand,
  fetchFromGitHub,
  fetchurl,
  symlinkJoin,
  ripgrep,
  fd,
  parsePackagesFromUsePackage,
  fonts ? [],
}: let
  epkgs = (emacsPackagesFor emacs).overrideScope (final: prev: {
    # Emacs 31 includes xref 1.7.0, with edit mode; the ELPA copy of the
    # same version lacks it and would shadow it.  ELPA project requires it.
    xref = null; # builtin
    # Not in the pinned ELPA/MELPA set.
    org-modern-indent = final.melpaBuild {
      pname = "org-modern-indent";
      version = "0.5.3";
      src = fetchFromGitHub {
        owner = "jdtsmith";
        repo = "org-modern-indent";
        rev = "86bd83ee1ad95f123810eb3b116beb543db1960a";
        hash = "sha256-vQzYk5qejCBehpbxkMceOMsmeLyjnAstpezZw/ZR1jQ=";
      };
      patches = [
        # Keep shared advice while another Org buffer still uses it.
        ./org-modern-indent-multibuffer.patch
        # Draw +org's guide prefixes, which hold display properties that
        # Emacs ignores inside a display string.
        ./org-modern-indent-display.patch
      ];
      packageRequires = [final.compat];
    };
    evil = prev.evil.overrideAttrs (old: {
      patches =
        (old.patches or [])
        ++ [
          # A block insert whose text deleted a line end told change hooks of
          # an impossible change, and left the buffer with no Evil state.
          ./evil-block-insert-change-region.patch
          # An insert repeat error prevented Evil from entering Normal state.
          ./evil-insert-repeat-error.patch
          # Case inversion ran change hooks twice for each character.
          ./evil-invert-case-one-change.patch
        ];
    });
    # Its 230 query directories on load-path slowed every later library
    # load.  The package reads queries by file name, so hide them.
    evil-textobj-tree-sitter = prev.evil-textobj-tree-sitter.overrideAttrs (old: {
      patches = (old.patches or []) ++ [./evil-textobj-tree-sitter.patch];
      postInstall =
        (old.postInstall or "")
        + ''
          for dir in $out/share/emacs/site-lisp/elpa/*/{queries,treesit-queries}; do
            touch $dir/.nosearch
          done
        '';
    });
    # Its etc directory put 17 directories of shell scripts and terminfo
    # on load-path.  Ghostel reads them by file name, so hide them.
    ghostel = prev.ghostel.overrideAttrs (old: {
      postInstall =
        (old.postInstall or "")
        + ''
          for dir in $out/share/emacs/site-lisp/elpa/*/etc; do
            touch $dir/.nosearch
          done
        '';
    });
    # Not in nixpkgs.
    claude-code-ide = final.melpaBuild {
      pname = "claude-code-ide";
      version = "0.3.0";
      src = fetchFromGitHub {
        owner = "manzaltu";
        repo = "claude-code-ide.el";
        rev = "3e742ae7da47ef61091cc45d0f9e11172c376431";
        hash = "sha256-Rp5AeVdI+oV5FFDAaGk9a3WUX1PU4TlfGRtBv7kHaTw=";
      };
      patches = [./claude-code-ide-tools-type.patch];
      packageRequires = with final; [transient web-server websocket];
    };
    # diff-hl calls the 0.6 process helper, which 0.5 lacks.  0.6 also
    # keeps jj warnings out of project file lists.
    vc-jj = prev.vc-jj.overrideAttrs (_: rec {
      version = "0.6";
      src = fetchurl {
        url = "https://elpa.gnu.org/packages/vc-jj-${version}.tar";
        hash = "sha256-awNB54TikXtvH3BlMxc85MNMAhbvBALg0oMO1AhHGVA=";
      };
    });
    # A jj warning on stderr, such as a deprecated configuration key,
    # became part of the workspace root and broke every command.
    majutsu = prev.majutsu.overrideAttrs (old: {
      patches = (old.patches or []) ++ [./majutsu-jj-stderr.patch];
    });
    # Its idle prefetch failed on a window that had no page yet, as on a
    # first display while Emacs was busy.
    pdf-tools = prev.pdf-tools.overrideAttrs (old: {
      patches = (old.patches or []) ++ [./pdf-tools-prefetch-no-page.patch];
    });
    # Its quit waited 0.2 s for process output inside a response handler.
    dape = patchElpa prev.dape [./dape-shutdown-no-wait.patch];
    # A newline above a line whose diagnostic text was deleted failed on
    # the deleted overlay.
    flymake = patchElpa prev.flymake [./flymake-eol-deleted-source.patch];
    # Moving back a paragraph to a blank first line failed.
    org = patchElpa prev.org [./org-backward-paragraph-first-line.patch];
    # Its autoloads defined a compilation mode before compile.el loaded,
    # which stopped the package quickstart.  It also added its newline
    # rule for pairs to every buffer, not its own.
    typst-ts-mode = patchElpa prev.typst-ts-mode [
      ./typst-ts-mode-compile-autoload.patch
      ./typst-ts-mode-local-pair-hook.patch
    ];
  });

  # ELPA packages install from the archive without unpacking it.
  patchElpa = package: patches:
    package.overrideAttrs (old: {
      src = runCommand old.src.name {} ''
        tar xf ${old.src}
        ${lib.concatMapStrings (patch: ''
            patch -d ${old.pname}-${old.version} -p1 < ${patch}
          '')
          patches}
        tar cf $out ${old.pname}-${old.version}
      '';
    });

  plus = epkgs.melpaBuild {
    pname = "plus";
    version = "0";
    src = ../src/lib;
    turnCompilationWarningToError = true;
  };

  discovered = import ./modules.nix {inherit lib parsePackagesFromUsePackage;} ../src/modules;

  module = {
    name,
    dir,
    needs,
    grammars,
    ...
  }: let
    dep = name:
      if lib.hasPrefix "+" name
      then mods.${lib.removePrefix "+" name}
      else epkgs.${name};
  in
    epkgs.melpaBuild {
      pname = "+${name}";
      version = "0";
      src = runCommand "+${name}-src" {nativeBuildInputs = [emacs];} ''
        cp -r ${dir} $out
        chmod -R u+w $out
        cd $out
        # Child modules ship separately.
        for sub in */; do
          if [ -e "$sub/README.org" ]; then rm -r "$sub"; fi
        done
        HOME=$TMPDIR emacs -Q --batch -l ${./tangle.el} \
          ${lib.escapeShellArgs [name (toString needs)]}
      '';
      files = ''(:defaults "README.org")'';
      packageRequires =
        [plus]
        ++ map dep needs
        ++ lib.optional (grammars != [])
        (epkgs.treesit-grammars.with-grammars (g: map (n: g."tree-sitter-${n}") grammars));
      turnCompilationWarningToError = true;
    };

  mods = lib.mapAttrs (_: module) discovered;

  # The Emacs wrapper adds package fonts to its Fontconfig search path.
  withModules = epkgs.withPackages (_: builtins.attrValues mods ++ fonts);

  # Otherwise activating the ELPA Flymake loads package.el on every start.
  init = runCommand "jormungandr-init" {} ''
    install -Dm444 ${../src/early-init.el} $out/early-init.el
    install -Dm444 ${../src/init.el} $out/init.el
    HOME=$TMPDIR ${withModules}/bin/emacs -Q --batch \
      --eval "(setq package-quickstart-file \"$out/package-quickstart.el\")" \
      -l package -f package-quickstart-refresh
  '';
in
  symlinkJoin {
    name = "jormungandr-${emacs.version}";
    paths = [withModules];
    nativeBuildInputs = [makeWrapper];
    postBuild = ''
      # Searches use ripgrep and fd; a version on PATH takes precedence.
      wrapProgram $out/bin/emacs --add-flags --init-directory=${init} \
        --suffix PATH : ${lib.makeBinPath [ripgrep fd]}
    '';
    passthru = {inherit epkgs init mods plus discovered;};
    meta.mainProgram = "emacs";
  }
