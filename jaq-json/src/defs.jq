# Arrays
def transpose: [range([.[] | length] | max) as $i | [.[][$i]]];

# Indexing
def in(xs)    : . as $x | xs | has     ($x);
def inside(xs): . as $x | xs | contains($x);
def  index($i): indices($i)[ 0];
def rindex($i): indices($i)[-1];

# Formatting
def @json: tojson;

# Streaming
def tostream:
  path(def rec: (.[]? | rec), .; rec) as $p | getpath($p) |
  reduce path(.[]?) as $q ([$p, .]; [$p + $q]);
def fromstream(f): { x: null, e: false } as $init | foreach f as $i ($init;
  if .e then $init end |
  if $i | length == 2
  then setpath(["e"]; $i[0] | length == 0) | setpath(["x"] + $i[0]; $i[1])
  else setpath(["e"]; $i[0] | length == 1) end;
  if .e then .x else empty end);
def truncate_stream(stream): . as $n | null | stream |
  if .[0] | length > $n then .[0] |= .[$n:] else empty end;

# Arrays -> Objects
def from_entries: reduce .[] as $x ({};
  .[$x | .key // .Key // .name // .Name | if . == [][0] then error("from_entries: missing key") end] =
  ($x | if has("value") then .value else .Value end)
);
def with_entries(f): to_entries | map(f) | from_entries;
