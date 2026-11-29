# Build Emacs with the given modules.
#
# A directory under src/modules with a README.org is a module: NAME/
# becomes an Emacs package `+NAME'.  Its `#+needs:' line lists Emacs
# packages and other modules (`+NAME'), and becomes Package-Requires.
# A module compiles against those alone, with warnings as errors, so an
# undeclared dependency fails its build.
#
# A module can contain modules: lang/rust/ is the module `+rust', and
# it needs `+lang' without saying so.  Names are flat, so two modules
# must not have the same name.  `#+grammars:' lists tree-sitter grammars
# from nixpkgs (`rust' is tree-sitter-rust) to install with the module.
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

  # Every module below DIR, as { name, dir, parent }.
  find = dir: parent:
    lib.concatLists (lib.mapAttrsToList
      (name: type: let
        sub = dir + "/${name}";
      in
        lib.optionals (type == "directory" && builtins.pathExists (sub + "/README.org"))
        ([{inherit name parent; dir = sub;}] ++ find sub name))
      (builtins.readDir dir));

  found = let
    all = find ../src/modules null;
    names = map (m: m.name) all;
    twice = lib.filter (n: lib.count (x: x == n) names > 1) (lib.unique names);
  in
    if twice == []
    then all
    else throw "modules with the same name: ${toString twice}";

  module = {
    name,
    dir,
    parent,
  }: let
    text = builtins.readFile (dir + "/README.org");
    needs = keyword "needs" text;
    implicit = lib.optional (parent != null) "+${parent}";
    grammars = keyword "grammars" text;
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
        # Modules inside this one are packages of their own.
        for sub in */; do
          if [ -e "$sub/README.org" ]; then rm -r "$sub"; fi
        done
        HOME=$TMPDIR emacs -Q --batch -l ${./tangle.el} \
          ${lib.escapeShellArgs [name (toString needs) (toString implicit)]}
      '';
      files = ''(:defaults "README.org")'';
      packageRequires =
        [plus]
        ++ map dep (implicit ++ needs)
        ++ lib.optional (grammars != [])
        (epkgs.treesit-grammars.with-grammars (g: map (n: g."tree-sitter-${n}") grammars));
      turnCompilationWarningToError = true;
    };

  mods = lib.listToAttrs (map (m: lib.nameValuePair m.name (module m)) found);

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
