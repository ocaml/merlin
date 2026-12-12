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
    "value": "didn't manage to find h�",
    "notifications": []
  }

  $ $MERLIN single document -position 1:10 -filename main.ml < main.ml
  {
    "class": "return",
    "value": "didn't manage to find h�",
    "notifications": []
  }
