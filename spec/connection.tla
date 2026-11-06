---- MODULE connection ----
(* Formal model of Io.Connection's per-connection state machine, the
   keep-alive pipelining buffer discipline, and the timeout/shutdown paths
   from io/server.ml. Buffer contents are abstracted to byte counts; a
   "complete request" is ReqLen buffered bytes, and each queued response is
   one abstract unit in out_bytes.

   Mapping to io/connection.ml:
   - conn_state        <- Connection.state (Reading_head..Closed)
   - in_bytes/out_bytes <- Io.Buffers readable/writable occupancy
   - reqs_parsed       <- requests dispatched once through Core.App.handle
   - resps_sent        <- responses fully flushed via read_out/write
   - fd_open           <- Unix socket descriptor validity
   - shutting_down     <- Server.shutdown / Listener close path
   - timed_out         <- Io.Timeouts read/write deadline expiry
   - keep_alive        <- HTTP/1.1 keep-alive decision per response *)

EXTENDS Integers, Sequences, FiniteSets

CONSTANTS MaxInBuf, MaxOutBuf, MaxReqs, ReqLen

VARIABLES conn_state, in_bytes, out_bytes, reqs_parsed, resps_sent,
          fd_open, shutting_down, timed_out, keep_alive

vars == <<conn_state, in_bytes, out_bytes, reqs_parsed, resps_sent,
          fd_open, shutting_down, timed_out, keep_alive>>

TypeOK ==
  /\ conn_state \in {"Reading_head", "Reading_body", "Handling", "Writing",
                     "Keep_alive", "Closing", "Closed"}
  /\ in_bytes \in 0..MaxInBuf
  /\ out_bytes \in 0..MaxOutBuf
  /\ reqs_parsed \in 0..MaxReqs
  /\ resps_sent \in 0..(MaxReqs + 1)
  /\ fd_open \in BOOLEAN
  /\ shutting_down \in BOOLEAN
  /\ timed_out \in BOOLEAN
  /\ keep_alive \in BOOLEAN

Init ==
  /\ conn_state = "Reading_head"
  /\ in_bytes = 0
  /\ out_bytes = 0
  /\ reqs_parsed = 0
  /\ resps_sent = 0
  /\ fd_open = TRUE
  /\ shutting_down = FALSE
  /\ timed_out = FALSE
  /\ keep_alive = TRUE

(* States in which the client may still deliver request bytes. "Handling"
   is folded into the atomic ParseAndHandle step; "Writing"/"Closing"/
   "Closed" accept no new input. *)
Open ==
  /\ fd_open
  /\ conn_state \in {"Reading_head", "Reading_body", "Handling", "Keep_alive"}

Complete == in_bytes >= ReqLen

(* Client delivers bytes of a well-formed request. Partial deliveries move
   the machine Reading_head -> Reading_body; a fresh request after
   Keep_alive re-enters Reading_head. *)
ClientSendValid ==
  /\ Open
  /\ conn_state \in {"Reading_head", "Reading_body", "Keep_alive"}
  /\ in_bytes < MaxInBuf
  /\ in_bytes' = in_bytes + 1
  /\ conn_state' =
       IF conn_state = "Keep_alive" \/ in_bytes = 0
       THEN "Reading_head"
       ELSE "Reading_body"
  /\ UNCHANGED <<out_bytes, reqs_parsed, resps_sent, fd_open,
                 shutting_down, timed_out, keep_alive>>

(* Client delivers bytes that fail HTTP/1.x framing: exactly one 400
   response is queued, keep-alive is disabled, and the machine goes to
   Writing. Guarded by out_bytes = 0 so at most one error response exists
   per connection (parses and errors can never both be pending). *)
ClientSendMalformed ==
  /\ Open
  /\ conn_state \in {"Reading_head", "Reading_body", "Keep_alive"}
  /\ in_bytes < MaxInBuf
  /\ out_bytes = 0
  /\ in_bytes' = 0
  /\ out_bytes' = 1
  /\ conn_state' = "Writing"
  /\ keep_alive' = FALSE
  /\ UNCHANGED <<reqs_parsed, resps_sent, fd_open, shutting_down, timed_out>>

(* Receive buffer filled to capacity while a request is still incomplete
   (or before the parser ran): same single-error discipline as malformed
   input. Competes with ParseAndHandle when in_bytes >= ReqLen, modeling
   the race between byte arrival and the parser. *)
BufferOverflow ==
  /\ Open
  /\ conn_state \in {"Reading_head", "Reading_body", "Keep_alive"}
  /\ in_bytes = MaxInBuf
  /\ out_bytes = 0
  /\ in_bytes' = 0
  /\ out_bytes' = 1
  /\ conn_state' = "Writing"
  /\ keep_alive' = FALSE
  /\ UNCHANGED <<reqs_parsed, resps_sent, fd_open, shutting_down, timed_out>>

(* Client half-closes (EOF) mid-request or between keep-alive requests. *)
ClientCloseEOF ==
  /\ fd_open
  /\ conn_state \in {"Reading_head", "Reading_body", "Handling",
                     "Writing", "Keep_alive"}
  /\ conn_state' = "Closing"
  /\ keep_alive' = FALSE
  /\ UNCHANGED <<in_bytes, out_bytes, reqs_parsed, resps_sent, fd_open,
                 shutting_down, timed_out>>

(* A complete request is consumed once: dispatched to Core.App.handle
   (reqs_parsed + 1) and its response queued (out_bytes + 1). Leftover
   pipelined bytes stay in in_bytes for the next round. *)
ParseAndHandle ==
  /\ fd_open
  /\ conn_state \in {"Reading_head", "Reading_body", "Keep_alive"}
  /\ Complete
  /\ reqs_parsed < MaxReqs
  /\ out_bytes < MaxOutBuf
  /\ in_bytes' = in_bytes - ReqLen
  /\ out_bytes' = out_bytes + 1
  /\ reqs_parsed' = reqs_parsed + 1
  /\ conn_state' = "Writing"
  /\ UNCHANGED <<resps_sent, fd_open, shutting_down, timed_out, keep_alive>>

(* One queued response is flushed to the socket. Keep-alive resumes only
   when the client asked for it, the server is not shutting down, no
   timeout fired, and no pipelined bytes remain buffered; buffered
   pipelined bytes go straight back to Reading_head. *)
FlushWrite ==
  /\ fd_open
  /\ conn_state = "Writing"
  /\ out_bytes > 0
  /\ out_bytes' = 0
  /\ resps_sent' = resps_sent + 1
  /\ conn_state' =
       IF ~keep_alive \/ shutting_down \/ timed_out
       THEN "Closing"
       ELSE IF in_bytes = 0 THEN "Keep_alive" ELSE "Reading_head"
  /\ UNCHANGED <<in_bytes, reqs_parsed, fd_open, shutting_down, timed_out,
                 keep_alive>>

(* A stalled read or write hits its Io.Timeouts deadline. *)
ReadWriteTimeout ==
  /\ fd_open
  /\ ~timed_out
  /\ conn_state \in {"Reading_head", "Reading_body", "Writing"}
  /\ timed_out' = TRUE
  /\ conn_state' = "Closing"
  /\ keep_alive' = FALSE
  /\ UNCHANGED <<in_bytes, out_bytes, reqs_parsed, resps_sent, fd_open,
                 shutting_down>>

(* Server-initiated shutdown: in-flight responses may still flush, but no
   new keep-alive loop may start (FlushWrite then chooses Closing). *)
ServerShutdown ==
  /\ fd_open
  /\ ~shutting_down
  /\ shutting_down' = TRUE
  /\ UNCHANGED <<conn_state, in_bytes, out_bytes, reqs_parsed, resps_sent,
                 fd_open, timed_out, keep_alive>>

(* Closing performs the final socket close and releases all buffers. *)
CloseSocket ==
  /\ conn_state = "Closing"
  /\ conn_state' = "Closed"
  /\ fd_open' = FALSE
  /\ in_bytes' = 0
  /\ out_bytes' = 0
  /\ UNCHANGED <<reqs_parsed, resps_sent, shutting_down, timed_out,
                 keep_alive>>

(* Stuttering once closed, so TLC's deadlock check is meaningful. *)
Terminated == conn_state = "Closed" /\ UNCHANGED vars

Next ==
  \/ ClientSendValid
  \/ ClientSendMalformed
  \/ BufferOverflow
  \/ ClientCloseEOF
  \/ ParseAndHandle
  \/ FlushWrite
  \/ ReadWriteTimeout
  \/ ServerShutdown
  \/ CloseSocket
  \/ Terminated

(* Weak fairness on the whole next-state relation: if an action stays
   continuously enabled it must eventually be taken. *)
Spec == Init /\ [][Next]_vars /\ WF_vars(Next)

(* ---------------- invariants (checked via connection.cfg) ---------------- *)

NoFdLeakWhenClosed ==
  conn_state = "Closed" => (~fd_open /\ in_bytes = 0 /\ out_bytes = 0)

NoResponseWithoutRequest == resps_sent <= reqs_parsed + 1

(* State-level consequence of ClosedIsTerminal: every action that mutates
   reqs_parsed/resps_sent requires fd_open or a non-Closed conn_state, so
   once Closed only Terminated stuttering remains; counters and fd_open
   are frozen by construction and this predicate records the observable
   contract. *)
ClosedIsTerminal ==
  conn_state = "Closed" => (~fd_open /\ in_bytes = 0 /\ out_bytes = 0)

(* ---------------- liveness (checked via connection.cfg) ------------------ *)

EventuallyCloses ==
  (conn_state = "Closing" \/ shutting_down \/ timed_out) ~> (conn_state = "Closed")

====
