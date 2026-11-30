{
  lib,
  emacs,
  emacsPackagesFor,
  makeWrapper,
  runCommand,
  symlinkJoin,
  modules,
  fonts ? [],
}: let
  epkgs = emacsPackagesFor emacs;

  plus = epkgs.melpaBuild {
    pname = "plus";
    version = "0";
    src = ../src/lib;
    turnCompilationWarningToError = true;
  };

  # Match Org keywords without regard to case.
  keyword = key: text:
    lib.concatMap
    (line: let
      m = builtins.match "[[:space:]]*#\\+([[:alnum:]_-]+):(.*)" line;
    in
      if m != null && lib.toLower (builtins.elemAt m 0) == key
      then lib.filter (w: lib.isString w && w != "") (builtins.split "[[:space:]]+" (builtins.elemAt m 1))
      else [])
    (lib.splitString "\n" text);

  find = dir:
    lib.concatLists (lib.mapAttrsToList
      (name: type: let
        sub = dir + "/${name}";
      in
        lib.optionals (type == "directory" && builtins.pathExists (sub + "/README.org"))
        ([
            {
              inherit name;
              dir = sub;
            }
          ]
          ++ find sub))
      (builtins.readDir dir));

  found = let
    all = find ../src/modules;
    names = map (m: m.name) all;
    twice = lib.filter (n: lib.count (x: x == n) names > 1) (lib.unique names);
  in
    if twice == []
    then all
    else throw "modules with the same name: ${toString twice}";

  module = {
    name,
    dir,
  }: let
    text = builtins.readFile (dir + "/README.org");
    needs = keyword "needs" text;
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

  mods = lib.listToAttrs (map (m: lib.nameValuePair m.name (module m)) found);

  # The Emacs wrapper adds package fonts to its Fontconfig search path.
  withModules = epkgs.withPackages (_: map (m: mods.${m}) modules ++ fonts);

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
    passthru = {inherit epkgs init mods plus;};
    meta.mainProgram = "emacs";
  }
