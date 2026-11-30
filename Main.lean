import Cli
import LeanRestClient.Basic

open Cli (Parsed Cmd)
open LeanRestClient (getService)

def getCmd :=
  Cmd.mk
    "get"
    none
    "Send a GET request"
    none
    #[]
    args
    none
    (λ (p : Parsed) ↦ getService <| p.positionalArg! "url" |>.value)
  where
    args : Array Cli.Arg := #[
      { name := "url"
        description := "Request URL"
        type := String
      }
    ]

def runRootCmd (_p : Parsed) : IO UInt32 := pure 0

def rootCmd : Cmd :=
  Cmd.mk
    "restii"
    "0.0.1"
    "REST client written in Lean 4"
    none
    #[]
    #[]
    none
    runRootCmd
    #[getCmd]

def main (args : List String) : IO UInt32 :=
  rootCmd.validate args
