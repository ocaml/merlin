Make sure that this test doesn't depend on previous state
  $ $MERLIN server stop-server

  $ cat > a.ml <<EOF
  > module M = struct
  >   type t =
  >     { ababagalamaga1: int
  >     ; ababagalamaga2: int
  >     }
  > end 
  > 
  > let f (t: M.t) = t.
  > EOF

  $ cat > .merlin <<EOF
  > USE_PPX_CACHE
  > EOF


The inlay-hints command will populate the reader cache, but not set for_completion position
  $ $MERLIN server inlay-hints -start start -end end -filename a.ml -log-file merlin_logs 1> /dev/null <a.ml


The complete-prefix command returns the field names
  $ $MERLIN server complete-prefix -position end -log-file merlin_logs -filename a.ml -prefix ababa <a.ml | jq '.value.entries'
  [
    {
      "name": "ababagalamaga2",
      "kind": "Label",
      "desc": "M.t -> int",
      "info": "",
      "deprecated": false
    },
    {
      "name": "ababagalamaga1",
      "kind": "Label",
      "desc": "M.t -> int",
      "info": "",
      "deprecated": false
    }
  ]

The completion query misses the cache without overwriting it
  $ cat merlin_logs | grep 'Phase cache' -A 1 | sed "s/[0-9]*//g"
  # . Phase cache - Reader phase
  Cache miss (not updating cache)
  --
  # . Phase cache - PPX phase
  Cache miss (not updating cache)

A subsequent non-completion query on the unchanged buffer still hits both caches
  $ $MERLIN server inlay-hints -start start -end end -filename a.ml -log-file merlin_logs 1> /dev/null <a.ml
  $ cat merlin_logs | grep 'Phase cache' -A 1 | sed "s/[0-9]*//g"
  # . Phase cache - Reader phase
  Cache hit
  # . Phase cache - PPX phase
  Cache hit

Stop server
  $ $MERLIN server stop-server
