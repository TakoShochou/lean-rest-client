import LeanRestClient
import Cli
open Cli (Parsed Cmd)

def runGetCmd (p : Parsed) : IO UInt32 := do
  IO.println $ "runGetCmd"
  IO.println p
  pure 0

def runRootCmd (_p : Parsed) : IO UInt32 := do
  IO.println "runRootCmd"
  pure 0

def getCmd :=
  Cmd.mk
    "get"
    none
    "Send a GET request"
    none
    #[]
    args
    none
    runGetCmd
  where
    args : Array Cli.Arg := #[
      { name := "url"
        description := "Request URL"
        type := String
      }
    ]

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
