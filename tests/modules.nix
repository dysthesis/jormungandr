{
  lib,
  parsePackagesFromUsePackage,
}: let
  discover = import ../nix/modules.nix {inherit lib parsePackagesFromUsePackage;};
  modules = discover ./fixtures/modules/discovery;
  fails = root: !(builtins.tryEval (builtins.deepSeq (discover root) true)).success;
in
  assert builtins.attrNames modules == ["alpha" "beta" "child"];
  assert modules.alpha.grammars == ["rust" "python"];
  assert modules.alpha.needs == ["+beta" "consult" "real-package"];
  assert modules.beta.needs == [];
  assert fails ./fixtures/modules/duplicate;
  assert fails ./fixtures/modules/invalid;
  assert fails ./fixtures/modules/repeated;
  assert fails ./fixtures/modules/disabled;
  assert fails ./fixtures/modules/missing; true
