  $ cat >main.ml <<'EOF'
  > let s = "héllo"
  > EOF

  $ $MERLIN single occurrences -identifier-at 1:10 -filename main.ml < main.ml
  {
    "class": "return",
    "value": [],
    "notifications": []
  }

  $ $MERLIN single locate -position 1:10 -filename main.ml < main.ml
  {
    "class": "return",
    "value": "Not in environment 'héllo'",
    "notifications": []
  }

  $ $MERLIN single document -position 1:10 -filename main.ml < main.ml
  {
    "class": "return",
    "value": "Not in environment 'héllo'",
    "notifications": []
  }

  $ cat >ident.ml <<'EOF'
  > let héllo = ()
  > let () = héllo
  > module Àbc = struct let x = 1 end
  > let _ = Àbc.x
  > let f ~lâbel = lâbel
  > let _ = f ~lâbel:1
  > EOF

  $ $MERLIN single occurrences -identifier-at 2:11 -filename ident.ml < ident.ml
  {
    "class": "return",
    "value": [
      {
        "start": {
          "line": 1,
          "col": 4
        },
        "end": {
          "line": 1,
          "col": 10
        },
        "stale": false
      },
      {
        "start": {
          "line": 2,
          "col": 9
        },
        "end": {
          "line": 2,
          "col": 15
        },
        "stale": false
      }
    ],
    "notifications": []
  }

  $ $MERLIN single locate -position 2:11 -filename ident.ml < ident.ml
  {
    "class": "return",
    "value": {
      "file": "$TESTCASE_ROOT/ident.ml",
      "pos": {
        "line": 1,
        "col": 4
      }
    },
    "notifications": []
  }

  $ $MERLIN single locate -position 4:9 -filename ident.ml < ident.ml
  {
    "class": "return",
    "value": {
      "file": "$TESTCASE_ROOT/ident.ml",
      "pos": {
        "line": 3,
        "col": 7
      }
    },
    "notifications": []
  }

  $ $MERLIN single locate -position 4:14 -filename ident.ml < ident.ml
  {
    "class": "return",
    "value": {
      "file": "$TESTCASE_ROOT/ident.ml",
      "pos": {
        "line": 3,
        "col": 25
      }
    },
    "notifications": []
  }

  $ $MERLIN single type-enclosing -position 2:11 -filename ident.ml < ident.ml | jq '.value[0]'
  {
    "start": {
      "line": 2,
      "col": 9
    },
    "end": {
      "line": 2,
      "col": 15
    },
    "type": "unit",
    "tail": "no"
  }

  $ cat >cjk.ml <<'EOF'
  > let s = "日本"
  > EOF

  $ $MERLIN single locate -position 1:10 -filename cjk.ml < cjk.ml
  {
    "class": "return",
    "value": "Not a valid identifier",
    "notifications": []
  }

  $ $MERLIN single occurrences -identifier-at 1:10 -filename cjk.ml < cjk.ml
  {
    "class": "return",
    "value": [],
    "notifications": []
  }
