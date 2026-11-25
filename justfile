app := "lean-rest-client"

alias b := build
alias e := exe
alias r := run

@build:
  lake build

@exe:
  lake exe leanio-demo

@run *args:
  .lake/build/bin/{{app}} {{args}}
