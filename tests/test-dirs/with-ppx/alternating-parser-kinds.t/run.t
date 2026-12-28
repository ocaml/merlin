The source is an interface in A and an implementation in B. Switching back
to A recovers the correct parse but recomputes both phases.

  $ echo 'val value : int' > mode.ml
  $ set_suffix() {
  >   echo "SUFFIX $1 $2" > .merlin
  >   echo USE_PPX_CACHE >> .merlin
  > }
  $ set_suffix .foo .ml
  $ $MERLIN server errors -filename mode.ml < mode.ml | jq '.value | length'
  0
  $ set_suffix .ml .mli
  $ $MERLIN server errors -filename mode.ml < mode.ml | jq '.value | length'
  1
  $ set_suffix .foo .ml
  $ $MERLIN server errors -filename mode.ml -log-file merlin_logs < mode.ml \
  >   | jq '.value | length'
  0
  $ grep 'Phase cache' -A 1 merlin_logs | sed "s/[0-9]*//g"
  # . Phase cache - Reader phase
  Cache invalidation
  --
  # . Phase cache - PPX phase
  Cache invalidation

  $ $MERLIN server stop-server
