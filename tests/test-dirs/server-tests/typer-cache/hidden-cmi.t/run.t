  $ $MERLIN server stop-server
  $ mkdir visible
  $ $OCAMLC -c hidden/dep.mli

  $ errors () {
  >   ocamlmerlin server errors -I visible -H hidden -filename test.ml < test.ml |
  >     jq -c '.cache.typer, [.value[].message]'
  > }

  $ errors
  "miss"
  ["Unbound module Dep"]
TODO: This should hit the cache
  $ errors
  "miss"
  ["Unbound module Dep"]

  $ cp hidden/dep.cmi visible/
  $ touch -t 203001010000 visible
  $ errors
  "miss"
  []

  $ $MERLIN server stop-server
