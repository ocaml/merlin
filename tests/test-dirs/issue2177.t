  $ cat >main.ml <<'EOF'
  > let s = "héllo"
  > EOF

  $ $MERLIN single occurrences -identifier-at 1:10 -filename main.ml < main.ml
  {
    "class": "error",
    "value": "Invalid encoding of identifier h�.",
    "notifications": []
  }

  $ $MERLIN single locate -position 1:10 -filename main.ml < main.ml
  {
    "class": "error",
    "value": "Invalid encoding of identifier h�.",
    "notifications": []
  }

  $ $MERLIN single document -position 1:10 -filename main.ml < main.ml
  {
    "class": "error",
    "value": "Invalid encoding of identifier h�.",
    "notifications": []
  }
