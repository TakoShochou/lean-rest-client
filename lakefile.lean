import Lake

open System Lake DSL

package «lean-rest-client» where
  version := v!"0.1.0"
  buildType := .debug

require Cli from git
  "https://github.com/leanprover/lean4-cli" @ "v4.36.0"

lean_lib LeanRestClient

@[default_target] lean_exe «lean-rest-client» where root := `Main
