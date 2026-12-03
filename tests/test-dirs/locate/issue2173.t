  $ mkdir src liba libb

  $ cat >liba/dep.ml <<'EOF'
  > let x = "A"
  > EOF

  $ cat >libb/dep.ml <<'EOF'
  > let x = "B"
  > EOF

  $ cp liba/dep.ml src/dep.ml
  $ $OCAMLC -c -bin-annot -o liba/libaDep.cmo src/dep.ml

  $ cp libb/dep.ml src/dep.ml
  $ $OCAMLC -c -bin-annot -o libb/libbDep.cmo src/dep.ml

  $ cat >main.ml <<'EOF'
  > let _ = LibaDep.x
  > let _ = LibbDep.x
  > EOF

  $ $MERLIN single locate -look-for ml -position 1:16 \
  > -build-path liba -source-path liba \
  > -build-path libb -source-path libb \
  > -filename main.ml < main.ml | jq .value
  {
    "file": "$TESTCASE_ROOT/liba/dep.ml",
    "pos": {
      "line": 1,
      "col": 4
    }
  }

  $ $MERLIN single locate -look-for ml -position 2:16 \
  > -build-path liba -source-path liba \
  > -build-path libb -source-path libb \
  > -filename main.ml < main.ml | jq .value
  {
    "file": "$TESTCASE_ROOT/libb/dep.ml",
    "pos": {
      "line": 1,
      "col": 4
    }
  }
