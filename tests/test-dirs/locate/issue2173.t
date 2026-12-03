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
  "Several source files in your path have the same name, and merlin doesn't know which is the right one: $TESTCASE_ROOT/liba/dep.ml, $TESTCASE_ROOT/libb/dep.ml"

  $ $MERLIN single locate -look-for ml -position 2:16 \
  > -build-path liba -source-path liba \
  > -build-path libb -source-path libb \
  > -filename main.ml < main.ml | jq .value
  "Several source files in your path have the same name, and merlin doesn't know which is the right one: $TESTCASE_ROOT/liba/dep.ml, $TESTCASE_ROOT/libb/dep.ml"
