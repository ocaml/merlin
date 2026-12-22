  $ touch .merlin

  $ cat > test.ml <<EOF
  > let x = 1
  > let y = x + 1
  > EOF

  $ cat > other.ml <<EOF
  > val x : int
  > EOF

Basic -file usage in single and server modes (reads file and derives -filename):
  $ $MERLIN single locate -look-for ml -position '2:8' -file test.ml | jq -c '{class, file: (.value.file | endswith("test.ml")), pos: .value.pos}'
  {"class":"return","file":true,"pos":{"line":1,"col":4}}

  $ $MERLIN server locate -look-for ml -position '2:8' -file test.ml | jq -c '{class, file: (.value.file | endswith("test.ml")), pos: .value.pos}'
  {"class":"return","file":true,"pos":{"line":1,"col":4}}

-filename takes precedence over deriving from -file (in either order):
  $ $MERLIN single errors -file other.ml -filename other.mli | jq -c '{class, value}'
  {"class":"return","value":[]}

  $ $MERLIN single errors -filename other.mli -file other.ml | jq -c '{class, value}'
  {"class":"return","value":[]}

Without -filename, other.ml is parsed as .ml (so `val` is a syntax error):
  $ ocamlmerlin single errors -file other.ml | jq -c '.value[].message'
  "Value declarations are only allowed in signatures"

Without -file, input is still taken from stdin:
  $ $MERLIN single type-enclosing -position '2:8' -index 0 -filename test.ml < test.ml | jq -c '.value[0].type'
  "int"

path-of-source's own -file flag still works:
  $ $MERLIN single path-of-source -file test.ml < /dev/null | jq -c '{class, found: (.value | endswith("test.ml"))}'
  {"class":"return","found":true}

Nonexistent -file fails cleanly:
  $ ocamlmerlin single errors -file nonexistent.ml
  Exception: Sys_error("nonexistent.ml: No such file or directory")
  [1]

  $ ocamlmerlin server errors -file nonexistent.ml
  Exception: Sys_error("nonexistent.ml: No such file or directory")
  [1]

  $ $MERLIN server stop-server
