# Discover modules and derive dependencies without building Emacs.
{
  lib,
  parsePackagesFromUsePackage,
}: root: let
  keyword = key: text:
    lib.concatMap
    (line: let
      match = builtins.match "[[:space:]]*#\\+([[:alnum:]_-]+):(.*)" line;
    in
      if match != null && lib.toLower (builtins.elemAt match 0) == key
      then lib.filter (word: lib.isString word && word != "") (builtins.split "[[:space:]]+" (builtins.elemAt match 1))
      else [])
    (lib.splitString "\n" text);

  find = dir:
    lib.concatLists (lib.mapAttrsToList
      (name: type: let
        sub = dir + "/${name}";
      in
        lib.optionals (type == "directory")
        (lib.optional (builtins.pathExists (sub + "/README.org")) {
            inherit name;
            dir = sub;
          }
          ++ find sub))
      (builtins.readDir dir));

  found = find root;
  names = map (module: module.name) found;
  duplicates = lib.filter (name: lib.count (other: other == name) names > 1) (lib.unique names);
  read = {
    name,
    dir,
  }: let
    text = builtins.readFile (dir + "/README.org");
    enable = map lib.toLower (keyword "enable" text);
    needs = lib.unique (lib.filter (package: package != "use-package") (parsePackagesFromUsePackage {
      configText = text;
      isOrgModeFile = true;
      alwaysTangle = true;
      alwaysEnsure = true;
    }));
  in {
    inherit name dir needs;
    enabled =
      if enable == [] || enable == ["true"]
      then true
      else if enable == ["false"]
      then false
      else throw "${name}: expected one #+enable: true or false";
    grammars = keyword "grammars" text;
  };
  all = lib.listToAttrs (map (module: lib.nameValuePair module.name (read module)) found);
  enabled = lib.filterAttrs (_: module: module.enabled) all;
  validate = module:
    builtins.foldl' (ok: dependency:
      if !lib.hasPrefix "+" dependency
      then ok
      else let
        name = lib.removePrefix "+" dependency;
      in
        if !builtins.hasAttr name all
        then throw "${module.name}: unknown module ${dependency}"
        else if !all.${name}.enabled
        then throw "${module.name}: requires disabled module ${dependency}"
        else ok)
    true
    module.needs;
in
  if duplicates != []
  then throw "modules share a name: ${toString duplicates}"
  else assert lib.all validate (builtins.attrValues enabled); enabled
