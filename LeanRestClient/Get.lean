module

public import Std.Http.Protocol.H1
public import Std.Http

public section

namespace LeanRestClient.Get

set_option linter.all true

open
  Std.Async
  Std.Async.TCP
  Std.Net
  Std.Http
  Std.Http.Protocol.H1

/-- Client side HTTP1.1 state machine -/
abbrev ClientState := Machine .sending

/-- sends request -/
def sendRequest
  (sock : Socket.Client)
  (req : Request.Head)
: IO ClientState := do
  let mut machine : ClientState := {
    config := {},
    reader := {state := .needStartLine}
  }
  unless machine.isWaitingMessage do
    throw <| IO.Error.mkResourceBusy 16 "failed sending the request. socket was not ready."
  machine := machine.send req |>.userClosedBody
  let (next, result) := machine.step
  machine := next
  unless result.output.isEmpty do
    sock.sendAll result.output.data |>.block
  pure machine

/-- receives response
TODO replace .block with .await
TODO https://lean-lang.org/doc/reference/latest/IO/Async
TODO https://lean-lang.org/doc/api/Std/Async/Basic.html
@see https://lean-lang.org/doc/reference/latest/IO/Tasks-and-Threads/
-/
partial def recieveResponse
  (sock : Socket.Client)
  (machine : ClientState)
  (consumer : ByteArray → Async Unit)
: IO (Response.Head × ClientState) :=
  go machine .none
  where
    go (machine : ClientState) (req? : Option Response.Head)
    : IO (Response.Head × ClientState) := do
      if machine.failed then throw <| IO.Error.userError "TODO"
      if machine.isReaderComplete || machine.isReaderClosed then
        match req? with
        | .some x => return (x, machine)
        | .none => throw <| IO.Error.userError "TODO"
      let (machine, chunk?) := if machine.canPullBodyNow then machine.pullBody else (machine, .none)
      if let some chunk := chunk? then consumer chunk.chunk.data |>.block
      let (next, result) := machine.step
      unless result.output.isEmpty do sock.sendAll result.output.data |>.block
      let (req?, needInput) ← processEvents result.events req?
      if needInput then
        match ← (sock.recv? 4096 |>.block) with
        | .some x => go (next.feed x) req?
        | .none => go next.noMoreInput req?
      else
        go next req?
    processEvents (events : Array (Event .sending)) (req? : Option Response.Head)
    : IO (Option Response.Head × Bool)
    := do
      flip events.foldlM (req?, false)
        (λ (req?, needInput) event ↦ do
          match event with
          | .endHeaders head => return (some head, needInput)
          | .needMoreData _ => return (req?, true)
          | .failed error => throw <| IO.Error.userError s!"TODO{error}"
          | _ => return (req?, needInput)
        )
/--
https://github.com/leanprover/lean4/pull/16856
https://github.com/leanprover/lean4/pull/12146
https://leanprover-community.github.io/mathlib4_docs/Std/Http/Protocol/H1.html
https://leanprover-community.github.io/mathlib4_docs/Std/Http/Protocol/H1.html
-/
def getService (url : String): IO UInt32 := do
  IO.println s!"get url={url}"

  let port : UInt16 := 80 -- TODO
  let addr : SocketAddress ← getAddrInfo port
  let sock : Socket.Client ← Socket.Client.mk
  sock.connect addr |>.block

  let mut machine : ClientState ← sendRequest sock (← reqHead)

  let mut resBody ← IO.mkRef ByteArray.empty
  let consumer : ByteArray → Async Unit :=
    λ x ↦ resBody.modify (λ y ↦ y ++ x)
  let (resHead, _) ← recieveResponse sock machine consumer
  clear% machine

  IO.println s!"[RESPONSE HEADER]\n\n{resHead}\n\n"
  if let some body := String.fromUTF8? $ ← resBody.get then
    IO.println s!"[RESPONSE BODY]\n\n{body}"
  pure 0

  where
    target : IO RequestTarget := do
      let target := RequestTarget.parse? url
      if target.isNone then
        throw <| IO.Error.mkInvalidArgument 22 "invalid url"
      pure <| target.get!
    host : IO String := do
      match (← target).authority? with
      | some x => pure ∘ toString <| x
      | none => throw <| IO.Error.mkInvalidArgument 22 "invalid url"
    getAddrInfo (port : UInt16) : IO SocketAddress := do
      let addrInfo ← DNS.getAddrInfo (← host) (toString port) |>.block
      match addrInfo[0]! with
      | .v4 x => pure <| .v4 {addr := x, port := port}
      | .v6 x => pure <| .v6 {addr := x, port := port}
    reqHead : IO Request.Head := do
      pure {
        method := .get
        version := .v11
        uri := ← target
        headers := Headers.empty
          -- TODO host
          |>.insert .connection (.ofString! "close")
      }

end LeanRestClient.Get
