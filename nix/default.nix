# Build Emacs with the given modules.
#
# Each src/modules/NAME/README.org becomes an Emacs package `+NAME'.
# Its `#+needs:' line lists Emacs packages and other modules (`+NAME'),
# and becomes Package-Requires.  A module compiles against those alone,
# with warnings as errors, so an undeclared dependency fails its build.
{
  lib,
  emacs,
  emacsPackagesFor,
  makeWrapper,
  runCommand,
  symlinkJoin,
  # Modules to install; their dependencies come with them.
  modules,
}: let
  epkgs = emacsPackagesFor emacs;

  plus = epkgs.melpaBuild {
    pname = "plus";
    version = "0";
    src = ../src/lib;
    turnCompilationWarningToError = true;
  };

  # Values of every `#+KEY:' line, split on whitespace.
  keyword = key: text:
    lib.concatMap
    (line: let
      m = builtins.match "[[:space:]]*#\\+([[:alnum:]_-]+):(.*)" line;
    in
      if m != null && lib.toLower (builtins.elemAt m 0) == key
      then lib.filter (w: lib.isString w && w != "") (builtins.split "[[:space:]]+" (builtins.elemAt m 1))
      else [])
    (lib.splitString "\n" text);

  module = name: let
    dir = ../src/modules + "/${name}";
    needs = keyword "needs" (builtins.readFile (dir + "/README.org"));
    dep = n:
      if lib.hasPrefix "+" n
      then mods.${lib.removePrefix "+" n}
      else epkgs.${n};
  in
    epkgs.melpaBuild {
      pname = "+${name}";
      version = "0";
      src = runCommand "+${name}-src" {nativeBuildInputs = [emacs];} ''
        cp -r ${dir} $out
        chmod -R u+w $out
        cd $out
        HOME=$TMPDIR emacs -Q --batch -l ${./tangle.el} \
          ${lib.escapeShellArgs [name (toString needs)]}
      '';
      files = ''(:defaults "README.org")'';
      packageRequires = [plus] ++ map dep needs;
      turnCompilationWarningToError = true;
    };

  mods =
    lib.mapAttrs (name: _: module name)
    (lib.filterAttrs (_: type: type == "directory") (builtins.readDir ../src/modules));

  init = runCommand "jormungandr-init" {} ''
    install -Dm444 ${../src/early-init.el} $out/early-init.el
    install -Dm444 ${../src/init.el} $out/init.el
  '';

  withModules = epkgs.withPackages (_: map (m: mods.${m}) modules);
in
  symlinkJoin {
    name = "jormungandr-${emacs.version}";
    paths = [withModules];
    nativeBuildInputs = [makeWrapper];
    postBuild = ''
      wrapProgram $out/bin/emacs --add-flags --init-directory=${init}
    '';
    passthru = {inherit epkgs init mods plus;};
    meta.mainProgram = "emacs";
  }
