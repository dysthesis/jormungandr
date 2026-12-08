{ lib ? null }:

let
  label = "READY";
  values = [ "lower" "UPPER" ];
  wrap = name: "[${label}] ${name}";
in
{
  inherit values;

  names = builtins.map wrap values;
  settings = {
    enabled = true;
    items = [ 1 2 3 ];
    message = if lib == null then "lower" else "UPPER";
  };

  # Half-written attributes for the server to diagnose.
  unfinished = [ "one" "two" ;
  caption = "stray
}
