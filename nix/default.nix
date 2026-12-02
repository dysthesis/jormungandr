{
  lib,
  emacs,
  emacsPackagesFor,
  makeWrapper,
  runCommand,
  fetchFromGitHub,
  symlinkJoin,
  parsePackagesFromUsePackage,
  fonts ? [],
}: let
  epkgs = (emacsPackagesFor emacs).overrideScope (final: prev: {
    # Not present in the pinned ELPA/MELPA set. Keep this available to
    # use-package dependency extraction, like any other package.
    org-modern-indent = final.melpaBuild {
      pname = "org-modern-indent";
      version = "0.5.3";
      src = fetchFromGitHub {
        owner = "jdtsmith";
        repo = "org-modern-indent";
        rev = "86bd83ee1ad95f123810eb3b116beb543db1960a";
        hash = "sha256-vQzYk5qejCBehpbxkMceOMsmeLyjnAstpezZw/ZR1jQ=";
      };
      # Keep shared advice while another Org buffer still uses it.
      patches = [
        ./org-modern-indent-multibuffer.patch
        ./org-modern-indent-display.patch
      ];
      packageRequires = [final.compat];
    };
    # Each text object or motion compared every pair of matches to drop
    # duplicates: 0.9 s in a file with 2,500 functions.  Text objects
    # also failed in Tree-sitter modes that the package's own table does
    # not list, so take the language from the buffer's parser.
    # The wrapper also put its 230 query directories on load-path, which
    # made every later library load slower: 18 to 63 ms for find-dired.
    # The package reads its queries by file name, so hide them.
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
    # Not in nixpkgs. Fix the type of its tools option, which the
    # +claude module sets; see the patch.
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
    # Quitting a debug session waited 0.2 s inside a response handler.
    # ELPA packages install from the archive without unpacking it, so
    # patch the archive.
    dape = prev.dape.overrideAttrs (old: {
      src = runCommand old.src.name {} ''
        tar xf ${old.src}
        patch -d ${old.pname}-${old.version} -p1 < ${./dape-shutdown-no-wait.patch}
        tar cf $out ${old.pname}-${old.version}
      '';
    });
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

  mods = lib.listToAttrs (lib.mapAttrsToList (name: spec: lib.nameValuePair name (module spec)) discovered);

  # The Emacs wrapper adds package fonts to its Fontconfig search path.
  withModules = epkgs.withPackages (_: builtins.attrValues mods ++ fonts);

  # Precompute package activation. Without this file, activating the ELPA
  # Flymake that replaces the built-in one loads package.el and its
  # dependencies on every start.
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
      wrapProgram $out/bin/emacs --add-flags --init-directory=${init}
    '';
    passthru = {inherit epkgs init mods plus discovered;};
    meta.mainProgram = "emacs";
  }
