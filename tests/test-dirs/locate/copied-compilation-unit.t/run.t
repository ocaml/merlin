The compiled copy of Platform comes from platform.alt.ml, not platform.ml.

  $ mkdir generated
  $ echo 'let selected = 1' > platform.ml
  $ echo 'let selected = "alt"' > platform.alt.ml
  $ (echo '# 1 "platform.alt.ml"'; cat platform.alt.ml) > generated/platform.ml
  $ $OCAMLC -bin-annot -c generated/platform.ml
  $ cat > .merlin <<EOF
  > B generated
  > S .
  > SUFFIX .alt.ml .alt.mli
  > EOF
  $ echo 'let v = Platform.selected' > main.ml

Locating the value follows the line directive.

  $ $MERLIN single locate -look-for ml -position 1:20 -filename main.ml < main.ml | jq '.value.file'
  "$TESTCASE_ROOT/platform.alt.ml"

Locating the compilation unit instead picks the unrelated platform.ml.

  $ $MERLIN single locate -look-for ml -position 1:11 -filename main.ml < main.ml | jq '.value.file'
  "$TESTCASE_ROOT/platform.ml"
