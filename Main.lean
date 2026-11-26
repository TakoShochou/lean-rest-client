import LeanRestClient
import Cli
import Std.Http
import Std.Async

open Cli (Parsed Cmd)
open Std.Net (SocketAddress)
open Std.Http (URI Method Request Headers Transport)
open Std.Async (await)
open Std.Async.TCP (Socket.Client)

structure Port (default : UInt16) where
  value : UInt16
instance  {default : UInt16} : Inhabited (Port default) where
  default := ⟨default⟩
instance {default : UInt16} : CoeOut (Port default) UInt16 where
  coe x := x.value
instance {default : UInt16} : ToString (Port default) where
  toString p := toString p.value.toNat

def runGetCmd (p : Parsed) : IO UInt32 := do
  let target ← Request.get (.absoluteForm (← uri)) |>.empty |>.block
  let port : Port 80 := getPort target.line.uri.authority?.get!.port
  let addrInfo ← Std.Async.DNS.getAddrInfo
    (toString target.line.uri.authority?.get!.host)
    (toString port)
    |>.block
  let req := toString target.line |>.toUTF8
  IO.println "request:"
  IO.println <| String.fromUTF8? req |>.getD ""
  let sock ← Socket.Client.mk
  let _ ← sock.connect (sockAddr addrInfo[0]! port) |>.block
  let _ ←  sock.sendAll #[req] |>.block
  let result ← sock.recv? 100000 |>.block
  match result with
  | .some x =>
    IO.println "response:"
    IO.println <| String.fromUTF8? x |>.getD ""
    pure ()
  | _ => throw <| IO.userError "failed getting response"

  pure 0
  where
    uri : IO URI :=
      match URI.parse? (p.positionalArg! "url" |>.value) with
      | some x => pure x
      | _ => throw <| IO.Error.invalidArgument none 1 "failed parsing url"
    getPort (p : URI.Port) : Port 80 := match p with
      | .value x => ⟨x⟩
      | _ => default
    sockAddr (addr : Std.Net.IPAddr) (port : UInt16): SocketAddress :=
      match addr with
      | .v4 x => .v4 {addr := x, port := port}
      | .v6 x => .v6 {addr := x, port := port}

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
