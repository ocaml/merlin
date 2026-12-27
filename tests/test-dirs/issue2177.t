A cursor inside a string with a multi-byte character used to make Merlin fail
while rebuilding the identifier under the cursor. Column 10 is in the middle of
the two bytes of é.

  $ cat >main.ml <<'EOF'
  > let s = "héllo"
  > EOF

  $ LOC=1:10

  $ $MERLIN single occurrences -identifier-at $LOC -filename main.ml < main.ml | jq '.value'
  []

  $ $MERLIN single locate -position $LOC -filename main.ml < main.ml | jq '.value'
  "Not in environment 'héllo'"

  $ $MERLIN single document -position $LOC -filename main.ml < main.ml | jq '.value'
  "Not in environment 'héllo'"

Identifiers with non-ASCII letters are found:

  $ cat >ident.ml <<'EOF'
  > let héllo = ()
  > let () = héllo
  > module Àbc = struct let x = 1 end
  > let _ = Àbc.x
  > let f ~lâbel = lâbel
  > let _ = f ~lâbel:1
  > EOF

  $ LOC=2:12
  $ show_location ident.ml $LOC
  let héllo = ()
  let () = hé█lo
  module Àbc = struct let x = 1 end
  let _ = Àbc.x
  let f ~lâbel = lâbel
  let _ = f ~lâbel:1

  $ $MERLIN single occurrences -identifier-at $LOC -filename ident.ml < ident.ml | jq '.value' | extract_ranges ident.ml
  ---------- Range 0 ----------
   ···héllo···
  ---------- Range 1 ----------
        ···héllo···

  $ $MERLIN single locate -position $LOC -filename ident.ml < ident.ml | jq -c '.value.pos'
  {"line":1,"col":4}

  $ $MERLIN single type-enclosing -position $LOC -filename ident.ml < ident.ml | jq '[.value[0]]' | extract_ranges ident.ml
  ---------- Range 0 ----------
        ···héllo···

A capitalized non-ASCII name is a module, not a label:

  $ LOC=4:10
  $ show_location ident.ml $LOC
  let héllo = ()
  let () = héllo
  module Àbc = struct let x = 1 end
  let _ = À█c.x
  let f ~lâbel = lâbel
  let _ = f ~lâbel:1

  $ $MERLIN single locate -position $LOC -filename ident.ml < ident.ml | jq -c '.value.pos'
  {"line":3,"col":7}

  $ LOC=4:13
  $ show_location ident.ml $LOC
  let héllo = ()
  let () = héllo
  module Àbc = struct let x = 1 end
  let _ = Àbc.█
  let f ~lâbel = lâbel
  let _ = f ~lâbel:1

  $ $MERLIN single locate -position $LOC -filename ident.ml < ident.ml | jq -c '.value.pos'
  {"line":3,"col":25}

Characters that cannot start an identifier are not taken as one. Column 10 is
in the middle of 日:

  $ cat >cjk.ml <<'EOF'
  > let s = "日本"
  > EOF

  $ LOC=1:10

  $ $MERLIN single locate -position $LOC -filename cjk.ml < cjk.ml | jq '.value'
  "Not a valid identifier"

  $ $MERLIN single occurrences -identifier-at $LOC -filename cjk.ml < cjk.ml | jq '.value'
  []
