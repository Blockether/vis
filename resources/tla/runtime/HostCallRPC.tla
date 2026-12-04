---- MODULE HostCallRPC ----
EXTENDS Naturals, FiniteSets, Sequences

\* WorkerLifecycle owns replacement and old socket closure.
\* BlockExecution owns retirement. An interrupt acknowledgement does not prove unwind.
\* ExtensionReload owns leases on real outbound replies, not the local wait.
\* c is a CallbackId. A reply is scoped to its TransportEpoch and direction.
CONSTANT Profiles, MaxEpoch, UseSnapshot, UseInvocation, CheckClaim, CheckAdmission,
         CheckThreadDoor, CheckEpoch, CheckDirection, AsyncPump, RegisterBeforeSubmit
VARIABLES profile, epoch, channel, admitted, callbacks, work, abandoned,
          control, snapshot, queuedAtSnapshot, missed, oldReply, workEpoch, io, cut
vars == <<profile, epoch, channel, admitted, callbacks, work, abandoned,
          control, snapshot, queuedAtSnapshot, missed, oldReply, workEpoch, io, cut>>

Ids == 1..3
CancelProfiles == {"cancel", "multi", "retry", "timeout"}
CanLoseTransport == profile \in CancelProfiles \/ profile = "disconnect"
ActiveIds == CASE profile = "cancel" -> Ids [] profile = "multi" -> {1, 3} [] OTHER -> {1}
WorkLine == 4
ControlLine == 5
PositiveLine == 6
NegativeLine == 7
HostTokens == Ids \cup {WorkLine, ControlLine}
GuestTokens == Ids \cup {WorkLine, PositiveLine, NegativeLine}
EmptyIO == [hostEOF |-> FALSE, guestEOF |-> FALSE, workersStopped |-> FALSE,
            writerStopped |-> FALSE, lifecycleDrain |-> FALSE, oldWork |-> "idle", writes |-> <<>>,
            toGuest |-> <<>>, toHost |-> <<>>, servingOrder |-> <<>>]
EmptyCut == [attempt |-> 0, activation |-> "notStarted", frame |-> FALSE, injected |-> FALSE,
             retryReady |-> FALSE, lateAck |-> FALSE,
             guest |-> "idle", reply |-> "none", result |-> "none", observer |-> "none",
             cancellation |-> FALSE, batch |-> <<>>, sending |-> 0]
Front(q, token) == IF Len(q) = 0 THEN FALSE ELSE Head(q) = token
Sessions == {"session1", "session2"}
Invocation(c) == IF c = 2 THEN "other" ELSE "target"
Outer == CASE profile = "unassigned" -> "session2"
           [] profile \in {"thread-allow", "thread-deny", "thread-untrusted"} -> ""
           [] OTHER -> "session1"
Payload == IF Outer = "" THEN "session1" ELSE "session2"
TrustedThreadDoor == profile = "thread-allow" \/ profile = "thread-untrusted"
TrustedPeer == profile # "thread-untrusted"
Caller == IF Outer = "" /\ ((TrustedPeer /\ TrustedThreadDoor) \/ ~CheckThreadDoor) THEN Payload ELSE Outer
Namespace == IF Caller = "" THEN "none" ELSE Caller

EmptyCallback == [pc |-> "idle", serving |-> FALSE, taskCancelled |-> FALSE, wait |-> "none", send |-> "none",
                  owners |-> {}, permit |-> FALSE, scope |-> "none", effect |-> FALSE]
Init == /\ profile \in Profiles
        /\ epoch = 1 /\ channel = "up" /\ admitted = "new"
        /\ callbacks = [c \in Ids |-> EmptyCallback]
        /\ work = "idle" /\ workEpoch = 0 /\ abandoned = FALSE
        /\ control = "idle" /\ snapshot = {} /\ queuedAtSnapshot = {} /\ missed = {}
        /\ oldReply = "none" /\ io = EmptyIO /\ cut = EmptyCut

TypeOK == /\ profile \in Profiles /\ epoch \in 1..MaxEpoch /\ channel \in {"up", "down"}
          /\ admitted \in {"new", "assigned", "revoked"}
          /\ callbacks \in [Ids -> [pc: {"idle", "registered", "wire", "submitting", "queued", "running", "start",
                                        "allowed", "denied", "nested", "ready", "done"},
                                  serving: BOOLEAN, taskCancelled: BOOLEAN, wait: {"none", "waiting", "reply", "eof", "sendFailed"},
                                  send: {"none", "claimed", "queued", "wire", "read", "failed"},
                                  owners: SUBSET {"normal", "cancel"}, permit: BOOLEAN,
                                  scope: Sessions \cup {"none"}, effect: BOOLEAN]]
          /\ work \in {"idle", "picked", "pending", "queued", "wire", "guest", "reply", "ok", "eof", "sendFailed", "wrongDirection"}
          /\ workEpoch \in 0..MaxEpoch /\ abandoned \in BOOLEAN
          /\ control \in {"idle", "starting", "running", "snapshot", "pending", "queued", "sent",
                         "result", "claimed", "done"}
          /\ io.hostEOF \in BOOLEAN /\ io.guestEOF \in BOOLEAN
          /\ io.workersStopped \in BOOLEAN /\ io.writerStopped \in BOOLEAN /\ io.lifecycleDrain \in BOOLEAN
          /\ io.oldWork \in {"idle", "picked", "pending", "queued", "ok", "eof", "sendFailed"}
          /\ Len(io.writes) <= Cardinality(HostTokens)
          /\ Len(io.toGuest) <= Cardinality(HostTokens)
          /\ Len(io.toHost) <= Cardinality(GuestTokens)
          /\ \A i \in DOMAIN io.writes : io.writes[i] \in HostTokens
          /\ \A i \in DOMAIN io.toGuest : io.toGuest[i] \in HostTokens
          /\ \A i \in DOMAIN io.toHost : io.toHost[i] \in GuestTokens
          /\ cut.attempt \in 0..2 /\ cut.activation \in {"notStarted", "active", "ended"}
          /\ cut.frame \in BOOLEAN /\ cut.retryReady \in BOOLEAN /\ cut.lateAck \in BOOLEAN
          /\ cut.injected \in BOOLEAN /\ cut.cancellation \in BOOLEAN
          /\ cut.guest \in {"idle", "queued", "positive", "negative", "written"}
          /\ cut.reply \in {"none", "positive", "negative", "eof"}
          /\ cut.result \in {"none", "positive", "negative", "error"}
          /\ cut.observer \in {"none", "waiting", "positive", "negative", "error", "timeout"}
          /\ Len(io.servingOrder) <= Cardinality(Ids)
          /\ \A i \in DOMAIN io.servingOrder : io.servingOrder[i] \in Ids
          /\ Len(cut.batch) <= Cardinality(Ids) /\ cut.sending \in 0..3
          /\ \A i \in DOMAIN cut.batch : cut.batch[i] \in Ids
          /\ snapshot \subseteq Ids /\ queuedAtSnapshot \subseteq Ids /\ missed \subseteq Ids
          /\ oldReply \in {"none", "owed", "dropped", "misdelivered"}

HostPending == {"pending", "queued", "wire", "guest", "reply"}

\* worker.clj:1305–1328. The host can revoke after a handler passes its check.
Assign == /\ channel = "up" /\ admitted = "new" /\ admitted' = "assigned"
          /\ cut' = [cut EXCEPT !.frame = profile \in CancelProfiles, !.activation = IF profile \in {"cancel", "multi", "timeout"} THEN "active" ELSE "notStarted"]
          /\ UNCHANGED <<profile, epoch, channel, callbacks, work, abandoned, control, snapshot,
                        queuedAtSnapshot, missed, oldReply, workEpoch, io>>

Revoke == /\ admitted = "assigned" /\ profile \in {"namespace", "thread-allow"}
          /\ admitted' = "revoked"
          /\ UNCHANGED <<profile, epoch, channel, callbacks, work, abandoned, control, snapshot,
                        queuedAtSnapshot, missed, oldReply, workEpoch, io, cut>>

\* extensions.clj:2373–2379; Worker.java:206–215. The host frame precedes guest call registration.
ActivateTarget == /\ channel = "up" /\ profile = "retry" /\ cut.frame /\ cut.activation = "notStarted"
                  /\ cut' = [cut EXCEPT !.activation = "active"]
                  /\ UNCHANGED <<profile, epoch, channel, admitted, callbacks, work, abandoned, control,
                                snapshot, queuedAtSnapshot, missed, oldReply, workEpoch, io>>

\* Worker.java:214–221. The guest call can end before the host frame closes.
EndTarget == /\ profile = "retry" /\ cut.activation = "active"
             /\ callbacks[1].wait # "waiting"
             /\ cut' = [cut EXCEPT !.activation = "ended"]
             /\ UNCHANGED <<profile, epoch, channel, admitted, callbacks, work, abandoned, control,
                           snapshot, queuedAtSnapshot, missed, oldReply, workEpoch, io>>

\* host.clj:129-137. The frame can disappear between a false result and the retry.
CloseHostFrame == /\ profile = "retry" /\ cut.frame /\ cut.activation = "ended"
                  /\ cut' = [cut EXCEPT !.frame = FALSE]
                  /\ UNCHANGED <<profile, epoch, channel, admitted, callbacks, work, abandoned, control,
                                snapshot, queuedAtSnapshot, missed, oldReply, workEpoch, io>>

\* Worker.java:119–132,264–295. Registration precedes the synchronized write.
GuestRegister(c) == /\ ~io.guestEOF /\ admitted # "new" /\ callbacks[c].pc = "idle"
                    /\ (profile \in CancelProfiles /\ Invocation(c) = "target") => cut.activation = "active"
                    /\ profile # "cancel" \/ IF c = 3 THEN cut.injected /\ callbacks[1].wait = "reply"
                                         ELSE c # 1 \/ ~cut.injected
                    /\ callbacks' = [callbacks EXCEPT ![c].pc = "registered", ![c].wait = "waiting"]
                    /\ UNCHANGED <<profile, epoch, channel, admitted, work, abandoned, control,
                                  snapshot, queuedAtSnapshot, missed, oldReply, workEpoch, io, cut>>

GuestWrite(c) == /\ callbacks[c].pc = "registered" /\ callbacks[c].wait = "waiting" /\ channel = "up"
                 /\ callbacks' = [callbacks EXCEPT ![c].pc = "wire"]
                 /\ io' = [io EXCEPT !.toHost = Append(@, c)]
                 /\ UNCHANGED <<profile, epoch, channel, admitted, work, abandoned, control, snapshot,
                               queuedAtSnapshot, missed, oldReply, workEpoch, cut>>

GuestSendFailure(c) == /\ callbacks[c].pc = "registered" /\ callbacks[c].wait = "waiting"
                       /\ channel = "down" \/ profile = "disconnect"
                       /\ callbacks' = [callbacks EXCEPT ![c].pc = "done", ![c].wait = "sendFailed"]
                       /\ UNCHANGED <<profile, epoch, channel, admitted, work, abandoned, control,
                                     snapshot, queuedAtSnapshot, missed, oldReply, workEpoch, io, cut>>

\* worker_peer.clj:170–188. The pump registers the task before it submits the task.
PumpRegister(c) == /\ ~io.hostEOF /\ Front(io.toHost, c)
                 /\ callbacks' = [callbacks EXCEPT ![c].pc = "submitting", ![c].serving = RegisterBeforeSubmit]
                 /\ (IF ~CheckDirection /\ c = 1 /\ work \in HostPending
                     THEN work' = "wrongDirection" ELSE UNCHANGED work)
                 /\ io' = [io EXCEPT !.toHost = Tail(@),
                                      !.servingOrder = IF RegisterBeforeSubmit THEN Append(@, c) ELSE @]
                 /\ UNCHANGED <<profile, epoch, channel, admitted, abandoned, control, snapshot,
                               queuedAtSnapshot, missed, oldReply, workEpoch, cut>>

SubmitHandler(c) == /\ callbacks[c].pc = "submitting" /\ ~io.workersStopped
                    /\ callbacks' = [callbacks EXCEPT ![c].pc = "queued"]
                    /\ UNCHANGED <<profile, epoch, channel, admitted, work, abandoned, control, snapshot,
                                  queuedAtSnapshot, missed, oldReply, workEpoch, io, cut>>

RejectHandler(c) == /\ callbacks[c].pc = "submitting" /\ io.workersStopped
                    /\ callbacks' = [callbacks EXCEPT ![c].pc = "done", ![c].serving = FALSE]
                    /\ io' = [io EXCEPT !.servingOrder = SelectSeq(@, LAMBDA id : id # c)]
                    /\ UNCHANGED <<profile, epoch, channel, admitted, work, abandoned, control, snapshot,
                                  queuedAtSnapshot, missed, oldReply, workEpoch, cut>>

StartHandler(c) == /\ ~io.workersStopped /\ callbacks[c].pc = "queued"
                   /\ ~callbacks[c].taskCancelled
                   /\ callbacks' = [callbacks EXCEPT ![c].pc = "running"]
                   /\ UNCHANGED <<profile, epoch, channel, admitted, work, abandoned, control, snapshot,
                                 queuedAtSnapshot, missed, oldReply, workEpoch, io, cut>>

\* A handler that already runs can enter after executor shutdown. Only the mutant registers here.
EnterServing(c) == /\ callbacks[c].pc = "running"
                   /\ callbacks' = [callbacks EXCEPT ![c].pc = "start", ![c].serving = IF RegisterBeforeSubmit THEN @ ELSE TRUE]
                   /\ io' = [io EXCEPT !.servingOrder = IF RegisterBeforeSubmit THEN @ ELSE Append(@, c)]
                   /\ UNCHANGED <<profile, epoch, channel, admitted, work, abandoned, control, snapshot,
                                 queuedAtSnapshot, missed, oldReply, workEpoch, cut>>

\* worker.clj:234–259; host.clj:345–375. Record the check at dispatch, not at effect time.
CanDispatch == Caller = "session1" /\ admitted = "assigned"
Authorize(c) == /\ callbacks[c].pc = "start"
                /\ callbacks' = IF CanDispatch \/ ~CheckAdmission
                                 THEN [callbacks EXCEPT ![c].pc = "allowed", ![c].permit = CanDispatch,
                                                        ![c].scope = Namespace]
                                 ELSE [callbacks EXCEPT ![c].pc = "denied"]
                /\ UNCHANGED <<profile, epoch, channel, admitted, work, abandoned, control,
                               snapshot, queuedAtSnapshot, missed, oldReply, workEpoch, io, cut>>
\* host.clj:372–375. A claimed reply does not roll back an effect or stop all handlers.
Effect(c) == /\ callbacks[c].pc = "allowed" /\ profile # "nested"
             /\ callbacks' = [callbacks EXCEPT ![c].pc = "ready", ![c].effect = TRUE]
             /\ UNCHANGED <<profile, epoch, channel, admitted, work, abandoned, control,
                            snapshot, queuedAtSnapshot, missed, oldReply, workEpoch, io, cut>>

\* worker_peer.clj:132–152. Work uses ID 1 in the direction opposite to the callback with ID 1.
PickWork == /\ channel = "up" /\ work = "idle"
            /\ profile = "disconnect" \/ (profile = "nested" /\ callbacks[1].pc = "allowed")
            /\ work' = "picked" /\ workEpoch' = epoch
            /\ callbacks' = IF profile = "nested" THEN [callbacks EXCEPT ![1].pc = "nested"] ELSE callbacks
            /\ UNCHANGED <<profile, epoch, channel, admitted, abandoned, control, snapshot,
                          queuedAtSnapshot, missed, oldReply, io, cut>>

RegisterWork == /\ work = "picked" /\ work' = "pending"
                /\ UNCHANGED <<profile, epoch, channel, admitted, callbacks, abandoned, control,
                              snapshot, queuedAtSnapshot, missed, oldReply, workEpoch, io, cut>>

QueueWork == /\ work = "pending" /\ ~io.writerStopped /\ work' = "queued"
             /\ io' = [io EXCEPT !.writes = Append(@, WorkLine)]
             /\ UNCHANGED <<profile, epoch, channel, admitted, callbacks, abandoned, control, snapshot,
                           queuedAtSnapshot, missed, oldReply, workEpoch, cut>>

\* worker_peer.clj:147–158,217–218. Submit after writer shutdown throws.
RejectWork == /\ work = "pending" /\ io.writerStopped /\ work' = "sendFailed"
              /\ UNCHANGED <<profile, epoch, channel, admitted, callbacks, abandoned, control, snapshot,
                            queuedAtSnapshot, missed, oldReply, workEpoch, io, cut>>

\* Worker.java:298–330. Abstract the guest handler that returns a value.
ReadWork == /\ ~io.guestEOF /\ Front(io.toGuest, WorkLine)
            /\ work' = IF work = "wire" THEN "guest" ELSE work
            /\ io' = [io EXCEPT !.toGuest = Tail(@)]
            /\ UNCHANGED <<profile, epoch, channel, admitted, callbacks, abandoned, control, snapshot,
                          queuedAtSnapshot, missed, oldReply, workEpoch, cut>>

GuestAnswersWork == /\ work = "guest" /\ channel = "up"
                    /\ work' = "reply" /\ io' = [io EXCEPT !.toHost = Append(@, WorkLine)]
                    /\ UNCHANGED <<profile, epoch, channel, admitted, callbacks, abandoned, control,
                                  snapshot, queuedAtSnapshot, missed, oldReply, workEpoch, cut>>

\* Inline serving would tie up the host pump until the callback answers.
PumpWorkReply == /\ ~io.hostEOF /\ Front(io.toHost, WorkLine)
                 /\ AsyncPump \/ callbacks[1].pc # "nested"
                 /\ work' = IF work = "reply" THEN "ok" ELSE work
                 /\ callbacks' = IF profile = "nested" THEN [callbacks EXCEPT ![1].pc = "ready"] ELSE callbacks
                 /\ io' = [io EXCEPT !.toHost = Tail(@)]
                 /\ UNCHANGED <<profile, epoch, channel, admitted, abandoned, control, snapshot,
                               queuedAtSnapshot, missed, oldReply, workEpoch, cut>>

LocalCancelWait == /\ profile = "disconnect" /\ ~abandoned /\ work \in HostPending
                   /\ abandoned' = TRUE
                   /\ UNCHANGED <<profile, epoch, channel, admitted, callbacks, work, control, snapshot,
                                 queuedAtSnapshot, missed, oldReply, workEpoch, io, cut>>

\* worker.clj:1386–1402,1420. The caller waits on a separate control future.
StartCancel == /\ channel = "up" /\ profile \in CancelProfiles /\ cut.frame /\ control = "idle"
               /\ control' = "starting"
               /\ cut' = [cut EXCEPT !.attempt = 1, !.observer = "waiting"]
               /\ UNCHANGED <<profile, epoch, channel, admitted, callbacks, work, abandoned, snapshot,
                             queuedAtSnapshot, missed, oldReply, workEpoch, io>>

\* FutureTask can be cancelled before it starts, not after it has started its body.
RunControlFuture == /\ control = "starting" /\ ~cut.cancellation /\ control' = "running"
                    /\ UNCHANGED <<profile, epoch, channel, admitted, callbacks, work, abandoned,
                                  snapshot, queuedAtSnapshot, missed, oldReply, workEpoch, io, cut>>

\* worker.clj:1403–1417. Only Task kind :cancel takes this snapshot.
TakeCancelSnapshot == /\ control = "running"
                      /\ snapshot' = {c \in Ids : callbacks[c].serving}
                      /\ queuedAtSnapshot' = {c \in Ids : callbacks[c].pc \in {"queued", "running"} /\ Invocation(c) = "target"}
                      /\ control' = "snapshot"
                      /\ UNCHANGED <<profile, epoch, channel, admitted, callbacks, work, abandoned,
                                    missed, oldReply, workEpoch, io, cut>>

RegisterControl == /\ control = "snapshot" /\ control' = "pending"
                   /\ UNCHANGED <<profile, epoch, channel, admitted, callbacks, work, abandoned,
                                 snapshot, queuedAtSnapshot, missed, oldReply, workEpoch, io, cut>>

QueueControl == /\ control = "pending" /\ ~io.writerStopped /\ control' = "queued"
                /\ io' = [io EXCEPT !.writes = Append(@, ControlLine)]
                /\ UNCHANGED <<profile, epoch, channel, admitted, callbacks, work, abandoned, snapshot,
                              queuedAtSnapshot, missed, oldReply, workEpoch, cut>>

RejectControl == /\ control = "pending" /\ io.writerStopped /\ control' = "result"
                 /\ cut' = [cut EXCEPT !.result = "error"]
                 /\ UNCHANGED <<profile, epoch, channel, admitted, callbacks, work, abandoned, snapshot,
                               queuedAtSnapshot, missed, oldReply, workEpoch, io>>

\* Worker.java:316–330. The guest pump submits the interrupt handler.
ReadInterrupt == /\ ~io.guestEOF /\ Front(io.toGuest, ControlLine)
                 /\ cut' = [cut EXCEPT !.guest = "queued"]
                 /\ io' = [io EXCEPT !.toGuest = Tail(@)]
                 /\ UNCHANGED <<profile, epoch, channel, admitted, callbacks, work, abandoned, control,
                               snapshot, queuedAtSnapshot, missed, oldReply, workEpoch>>

\* Worker.java:181–189,225–230. A missing guest call returns false; true means injection, not unwind.
InjectOrReject == /\ cut.guest = "queued" /\ ~io.guestEOF
                  /\ cut' = [cut EXCEPT !.guest = IF cut.activation = "active" THEN "positive" ELSE "negative",
                                          !.injected = cut.activation = "active"]
                  /\ UNCHANGED <<profile, epoch, channel, admitted, callbacks, work, abandoned, control,
                                snapshot, queuedAtSnapshot, missed, oldReply, workEpoch, io>>

WriteAck == /\ cut.guest \in {"positive", "negative"} /\ channel = "up"
            /\ io' = [io EXCEPT !.toHost = Append(@, IF cut.guest = "positive" THEN PositiveLine ELSE NegativeLine)]
            /\ cut' = [cut EXCEPT !.guest = "written"]
            /\ UNCHANGED <<profile, epoch, channel, admitted, callbacks, work, abandoned, control,
                          snapshot, queuedAtSnapshot, missed, oldReply, workEpoch>>

\* worker_peer.clj:205–210. A late reply can settle the promise after the caller times out.
PumpAck == /\ ~io.hostEOF /\ Len(io.toHost) > 0 /\ Head(io.toHost) \in {PositiveLine, NegativeLine}
           /\ cut' = [cut EXCEPT !.reply = IF Head(io.toHost) = PositiveLine THEN "positive" ELSE "negative",
                                !.lateAck = cut.observer = "timeout" /\ cut.result = "error"]
           /\ io' = [io EXCEPT !.toHost = Tail(@)]
           /\ UNCHANGED <<profile, epoch, channel, admitted, callbacks, work, abandoned, control,
                         snapshot, queuedAtSnapshot, missed, oldReply, workEpoch>>

\* worker_peer.clj:159–168. The request thread reads the promise after the pump delivers it.
ReadControlReply == /\ control = "sent" /\ cut.reply # "none"
                    /\ control' = "result"
                    /\ cut' = [cut EXCEPT !.result = IF cut.reply = "eof" THEN "error" ELSE cut.reply]
                    /\ UNCHANGED <<profile, epoch, channel, admitted, callbacks, work, abandoned,
                                  snapshot, queuedAtSnapshot, missed, oldReply, workEpoch, io>>

\* worker.clj:1420–1425. A deadline can expire while the socket stays open.
TimeOutControl == /\ profile = "timeout" /\ channel = "up" /\ cut.observer = "waiting" /\ control # "done"
                  /\ cut' = [cut EXCEPT !.observer = "timeout"]
                  /\ UNCHANGED <<profile, epoch, channel, admitted, callbacks, work, abandoned, control,
                                snapshot, queuedAtSnapshot, missed, oldReply, workEpoch, io>>

\* worker.clj:1428; cancellation.clj:66–69,92–104. A future not started can be cancelled.
CancelControlFuture == /\ cut.observer = "timeout" /\ ~cut.cancellation
                       /\ cut' = [cut EXCEPT !.cancellation = TRUE]
                       /\ control' = IF control = "starting" THEN "done" ELSE control
                       /\ UNCHANGED <<profile, epoch, channel, admitted, callbacks, work, abandoned,
                                     snapshot, queuedAtSnapshot, missed, oldReply, workEpoch, io>>

\* worker_peer.clj:70–80,159. The write wait preserves interrupt; the reply wait can throw.
InterruptControlWait == /\ cut.cancellation /\ control = "sent"
                        /\ control' = "result"
                        /\ cut' = [cut EXCEPT !.result = "error"]
                        /\ UNCHANGED <<profile, epoch, channel, admitted, callbacks, work, abandoned,
                                      snapshot, queuedAtSnapshot, missed, oldReply, workEpoch, io>>

\* With at most three inserts, the Clojure map iterates in insertion order.
KeepIds(q, ids) == SelectSeq(q, LAMBDA c : c \in ids)

\* worker.clj:262–270,1405–1417. One atomic removal claims all selected IDs.
CancelSelection == {c \in Ids : /\ callbacks[c].serving
                                /\ ~UseInvocation \/ Invocation(c) = "target"
                                /\ ~UseSnapshot \/ c \in snapshot}

ClaimCancelReplies == /\ control = "result" /\ control' = "claimed"
                      /\ cut' = [cut EXCEPT !.batch = KeepIds(io.servingOrder, CancelSelection)]
                      /\ io' = [io EXCEPT !.servingOrder = KeepIds(@, Ids \ CancelSelection)]
                      /\ callbacks' = [c \in Ids |-> IF c \in CancelSelection
                                      THEN [callbacks[c] EXCEPT !.serving = FALSE, !.send = "claimed",
                                                               !.owners = @ \cup {"cancel"}]
                                      ELSE callbacks[c]]
                      /\ missed' = IF cut.result = "positive"
                                   THEN {c \in queuedAtSnapshot : /\ callbacks[c].wait = "waiting"
                                                                 /\ callbacks[c].owners = {}
                                                                 /\ c \notin CancelSelection}
                                   ELSE missed
                      /\ UNCHANGED <<profile, epoch, channel, admitted, work, abandoned, snapshot,
                                    queuedAtSnapshot, oldReply, workEpoch>>

\* worker.clj:267–269. Interrupt one handler, then wait for its write before moving to the next.
InterruptSelectedHandler(c) == /\ control = "claimed" /\ cut.sending = 0 /\ Front(cut.batch, c)
                               /\ cut' = [cut EXCEPT !.sending = c]
                               /\ callbacks' = [callbacks EXCEPT ![c].taskCancelled = TRUE]
                               /\ UNCHANGED <<profile, epoch, channel, admitted, work,
                                             abandoned, control, snapshot, queuedAtSnapshot, missed,
                                             oldReply, workEpoch, io>>

CancelSendReturns(c) == /\ cut.sending = c /\ callbacks[c].send \in {"wire", "read", "failed"}
                        /\ cut' = IF callbacks[c].send = "failed"
                                  THEN [cut EXCEPT !.batch = <<>>, !.sending = 0, !.result = "error"]
                                  ELSE [cut EXCEPT !.batch = Tail(@), !.sending = 0]
                        /\ UNCHANGED <<profile, epoch, channel, admitted, callbacks, work, abandoned,
                                      control, snapshot, queuedAtSnapshot, missed, oldReply, workEpoch,
                                      io>>

FinishControl == /\ control = "claimed" /\ cut.batch = <<>> /\ control' = "done"
                 /\ UNCHANGED <<profile, epoch, channel, admitted, callbacks, work, abandoned, snapshot,
                               queuedAtSnapshot, missed, oldReply, workEpoch, io, cut>>

ObserveControl == /\ control = "done" /\ cut.observer = "waiting"
                  /\ cut' = [cut EXCEPT !.observer = cut.result]
                  /\ UNCHANGED <<profile, epoch, channel, admitted, callbacks, work, abandoned, control,
                                snapshot, queuedAtSnapshot, missed, oldReply, workEpoch, io>>

\* worker.clj:1392–1393,1440–1451. A false reply or nil starts the retry delay.
\* While there is no live worker, the loop checks the frame every 10 ms and
\* sends no request. The host call clears the frame when it ends (host.clj:129–137).
\* The model omits these polls for safety checks because they have no guest effect.
WaitToRetry == /\ profile = "retry" /\ cut.observer = "negative" /\ cut.attempt = 1 /\ ~cut.retryReady
               /\ cut' = [cut EXCEPT !.retryReady = TRUE]
               /\ UNCHANGED <<profile, epoch, channel, admitted, callbacks, work, abandoned, control,
                             snapshot, queuedAtSnapshot, missed, oldReply, workEpoch, io>>

RetryCancel == /\ profile = "retry" /\ cut.frame /\ cut.attempt = 1 /\ cut.retryReady
               /\ cut.observer = "negative" /\ control = "done" /\ channel = "up"
               /\ control' = "starting"
               /\ cut' = [cut EXCEPT !.attempt = 2, !.retryReady = FALSE, !.observer = "waiting", !.guest = "idle",
                                      !.reply = "none", !.result = "none"]
               /\ UNCHANGED <<profile, epoch, channel, admitted, callbacks, work, abandoned, snapshot,
                             queuedAtSnapshot, missed, oldReply, workEpoch, io>>

\* worker_peer.clj:220–226; worker.clj:260. A losing normal handler just returns.
NormalClaim(c) == /\ callbacks[c].pc \in {"ready", "denied"}
                  /\ callbacks[c].serving \/ ~CheckClaim
                  /\ callbacks' = [callbacks EXCEPT ![c].pc = "done", ![c].serving = FALSE,
                                                    ![c].send = "claimed", ![c].owners = @ \cup {"normal"}]
                  /\ io' = [io EXCEPT !.servingOrder = KeepIds(@, Ids \ {c})]
                  /\ UNCHANGED <<profile, epoch, channel, admitted, work, abandoned, control, snapshot,
                                queuedAtSnapshot, missed, oldReply, workEpoch, cut>>
LosingHandlerReturns(c) == /\ callbacks[c].pc \in {"ready", "denied"} /\ ~callbacks[c].serving
                           /\ callbacks' = [callbacks EXCEPT ![c].pc = "done"]
                           /\ UNCHANGED <<profile, epoch, channel, admitted, work, abandoned, control,
                                          snapshot, queuedAtSnapshot, missed, oldReply, workEpoch, io, cut>>
MaySendReply(c) == /\ callbacks[c].send = "claimed"
                   /\ "cancel" \notin callbacks[c].owners \/ cut.sending = c

\* worker_peer.clj:22–33,51–80. All host writes go on the same FIFO executor.
QueueReply(c) == /\ MaySendReply(c) /\ ~io.writerStopped
                 /\ callbacks' = [callbacks EXCEPT ![c].send = "queued"]
                 /\ io' = [io EXCEPT !.writes = Append(@, c)]
                 /\ UNCHANGED <<profile, epoch, channel, admitted, work, abandoned, control, snapshot,
                               queuedAtSnapshot, missed, oldReply, workEpoch, cut>>

RejectReply(c) == /\ MaySendReply(c) /\ io.writerStopped
                  /\ callbacks' = [callbacks EXCEPT ![c].send = "failed"]
                  /\ UNCHANGED <<profile, epoch, channel, admitted, work, abandoned, control, snapshot,
                                queuedAtSnapshot, missed, oldReply, workEpoch, io, cut>>

\* worker_peer.clj:62–80. Flush only the head. A waiter may get a write error before either pump sees EOF.
FlushHost(ok) == /\ Len(io.writes) > 0
                 /\ LET token == Head(io.writes) IN
                    /\ ok \/ channel = "down" \/ (profile \in {"disconnect", "timeout"} /\ ~ok)
                    /\ ok => channel = "up"
                    /\ io' = [io EXCEPT !.writes = Tail(@), !.toGuest = IF ok THEN Append(@, token) ELSE @]
                    /\ work' = IF token = WorkLine /\ work = "queued" THEN IF ok THEN "wire" ELSE "sendFailed" ELSE work
                    /\ control' = IF token = ControlLine THEN IF ok THEN "sent" ELSE "result" ELSE control
                    /\ cut' = IF token = ControlLine /\ ~ok THEN [cut EXCEPT !.result = "error"] ELSE cut
                    /\ callbacks' = IF token \in Ids
                                    THEN [callbacks EXCEPT ![token].send = IF ok THEN "wire" ELSE "failed"]
                                    ELSE callbacks
                 /\ UNCHANGED <<profile, epoch, channel, admitted, abandoned, snapshot,
                               queuedAtSnapshot, missed, oldReply, workEpoch>>

\* Worker.java:316–332. The guest takes the next line, independently of the write caller.
GuestReadsReply(c) == /\ ~io.guestEOF /\ Front(io.toGuest, c)
                      /\ callbacks' = IF callbacks[c].wait = "waiting"
                                      THEN [callbacks EXCEPT ![c].send = "read", ![c].wait = "reply"] ELSE callbacks
                      /\ io' = [io EXCEPT !.toGuest = Tail(@)]
                      /\ UNCHANGED <<profile, epoch, channel, admitted, work, abandoned, control,
                                    snapshot, queuedAtSnapshot, missed, oldReply, workEpoch, cut>>

\* worker.clj:978–998. Lifecycle stop first drains existing promises, then closes the socket.
DrainForStop == /\ profile = "disconnect" /\ channel = "up" /\ ~io.lifecycleDrain
                /\ io' = [io EXCEPT !.lifecycleDrain = TRUE]
                /\ work' = IF work \in HostPending THEN "eof" ELSE work
                /\ UNCHANGED <<profile, epoch, channel, admitted, callbacks, abandoned, control,
                              snapshot, queuedAtSnapshot, missed, oldReply, workEpoch, cut>>

\* Loss does not itself drain either pending map. Either pump can see EOF first.
LoseTransport == /\ channel = "up" /\ CanLoseTransport /\ channel' = "down"
                 /\ UNCHANGED <<profile, epoch, admitted, callbacks, work, abandoned, control, snapshot,
                               queuedAtSnapshot, missed, oldReply, workEpoch, io, cut>>

\* worker_peer.clj:213–218. The host drains its own pending, then shuts down its executors.
ObserveHostEOF == /\ channel = "down" /\ ~io.hostEOF
                  /\ io' = [io EXCEPT !.hostEOF = TRUE, !.toHost = <<>>]
                  /\ work' = IF work \in HostPending THEN "eof" ELSE work
                  /\ cut' = IF control \in {"pending", "queued", "sent"} /\ cut.reply = "none"
                            THEN [cut EXCEPT !.reply = "eof"] ELSE cut
                  /\ UNCHANGED <<profile, epoch, channel, admitted, callbacks, abandoned, control,
                                snapshot, queuedAtSnapshot, missed, oldReply, workEpoch>>

StopHostWorkers == /\ io.hostEOF /\ ~io.workersStopped
                   /\ io' = [io EXCEPT !.workersStopped = TRUE]
                   /\ UNCHANGED <<profile, epoch, channel, admitted, callbacks, work, abandoned,
                                 control, snapshot, queuedAtSnapshot, missed, oldReply, workEpoch, cut>>

StopHostWriter == /\ io.workersStopped /\ ~io.writerStopped
                  /\ io' = [io EXCEPT !.writerStopped = TRUE]
                  /\ UNCHANGED <<profile, epoch, channel, admitted, callbacks, work, abandoned, control,
                                snapshot, queuedAtSnapshot, missed, oldReply, workEpoch, cut>>

\* Worker.java:333–338. The guest drain is separate from the host drain.
ObserveGuestEOF == /\ channel = "down" /\ ~io.guestEOF
                   /\ io' = [io EXCEPT !.guestEOF = TRUE, !.toGuest = <<>>]
                   /\ callbacks' = [c \in Ids |-> IF callbacks[c].wait = "waiting"
                                                 THEN [callbacks[c] EXCEPT !.wait = "eof"] ELSE callbacks[c]]
                   /\ UNCHANGED <<profile, epoch, channel, admitted, work, abandoned, control, snapshot,
                                 queuedAtSnapshot, missed, oldReply, workEpoch, cut>>

\* worker.clj:890–909; worker_peer.clj:35–49. The new peer cannot settle an old promise.
Reconnect == /\ profile = "disconnect" /\ io.writerStopped /\ io.guestEOF /\ epoch < MaxEpoch
             /\ epoch' = epoch + 1 /\ channel' = "up" /\ admitted' = "new"
             /\ io' = [EmptyIO EXCEPT !.oldWork = work]
             /\ oldReply' = IF callbacks[1].pc \in {"running", "start", "allowed", "ready", "denied"}
                               \/ callbacks[1].send \in {"claimed", "queued", "wire"}
                            THEN "owed" ELSE "none"
             /\ callbacks' = [c \in Ids |-> EmptyCallback]
             /\ work' = "idle" /\ abandoned' = FALSE /\ workEpoch' = 0
             /\ UNCHANGED <<profile, control, snapshot, queuedAtSnapshot, missed, cut>>

RegisterOldWork == /\ io.oldWork = "picked" /\ io' = [io EXCEPT !.oldWork = "pending"]
                   /\ UNCHANGED <<profile, epoch, channel, admitted, callbacks, work, abandoned,
                                 control, snapshot, queuedAtSnapshot, missed, oldReply, workEpoch, cut>>

FailOldWrite == /\ io.oldWork \in {"pending", "queued"} /\ io' = [io EXCEPT !.oldWork = "sendFailed"]
                /\ UNCHANGED <<profile, epoch, channel, admitted, callbacks, work, abandoned, control,
                              snapshot, queuedAtSnapshot, missed, oldReply, workEpoch, cut>>

\* An old handler can finish but can only send on the old socket.
RouteOldReply == /\ oldReply = "owed" /\ callbacks[1].wait = "waiting"
                 /\ oldReply' = IF CheckEpoch THEN "dropped" ELSE "misdelivered"
                 /\ callbacks' = IF CheckEpoch THEN callbacks ELSE [callbacks EXCEPT ![1].wait = "reply"]
                 /\ UNCHANGED <<profile, epoch, channel, admitted, work, abandoned, control,
                                snapshot, queuedAtSnapshot, missed, workEpoch, io, cut>>

\* A live peer may wait indefinitely. Work has no reply timeout.
Pause == UNCHANGED vars
Next == \/ Assign \/ Revoke \/ ActivateTarget \/ EndTarget \/ CloseHostFrame
        \/ PickWork \/ RegisterWork \/ QueueWork \/ RejectWork \/ ReadWork
        \/ GuestAnswersWork \/ PumpWorkReply \/ LocalCancelWait
        \/ DrainForStop \/ LoseTransport \/ ObserveHostEOF \/ ObserveGuestEOF \/ StopHostWorkers \/ StopHostWriter
        \/ Reconnect \/ RegisterOldWork \/ FailOldWrite \/ RouteOldReply
        \/ StartCancel \/ RunControlFuture \/ TakeCancelSnapshot \/ RegisterControl \/ QueueControl \/ RejectControl
        \/ ReadInterrupt \/ InjectOrReject \/ WriteAck \/ PumpAck \/ ReadControlReply
        \/ TimeOutControl \/ CancelControlFuture \/ InterruptControlWait
        \/ ClaimCancelReplies \/ FinishControl \/ ObserveControl \/ WaitToRetry \/ RetryCancel
        \/ FlushHost(TRUE) \/ FlushHost(FALSE)
        \/ \E c \in ActiveIds : GuestRegister(c) \/ GuestWrite(c) \/ GuestSendFailure(c)
                               \/ PumpRegister(c) \/ SubmitHandler(c) \/ RejectHandler(c) \/ StartHandler(c) \/ EnterServing(c) \/ Authorize(c) \/ Effect(c)
                               \/ NormalClaim(c) \/ LosingHandlerReturns(c) \/ GuestReadsReply(c)
                               \/ QueueReply(c) \/ RejectReply(c)
                               \/ InterruptSelectedHandler(c) \/ CancelSendReturns(c)
        \/ Pause

\* Fairness states the progress assumptions, not deadlines on a live socket.
Flush == FlushHost(TRUE) \/ FlushHost(FALSE)
ReadCallbackReply == \E c \in ActiveIds : GuestReadsReply(c)
QueueSelected == \E c \in ActiveIds : cut.sending = c /\ (QueueReply(c) \/ RejectReply(c))
SendSelected == \E c \in ActiveIds : InterruptSelectedHandler(c) \/ CancelSendReturns(c)
Spec == /\ Init /\ [][Next]_vars
        /\ WF_vars(RegisterWork) /\ WF_vars(QueueWork) /\ WF_vars(RejectWork) /\ WF_vars(Flush)
        /\ WF_vars(PickWork) /\ WF_vars(ReadWork) /\ WF_vars(GuestAnswersWork) /\ WF_vars(PumpWorkReply)
        /\ WF_vars(ObserveHostEOF) /\ WF_vars(ObserveGuestEOF)
        /\ WF_vars(StopHostWorkers) /\ WF_vars(StopHostWriter)
        /\ WF_vars(RegisterOldWork) /\ WF_vars(FailOldWrite)
        /\ WF_vars(NormalClaim(1)) /\ WF_vars(QueueReply(1)) /\ WF_vars(RejectReply(1))
        /\ WF_vars(ReadCallbackReply) /\ WF_vars(ClaimCancelReplies) /\ WF_vars(FinishControl)
        /\ WF_vars(QueueSelected) /\ WF_vars(SendSelected)

DispatchUsesAuthority == \A c \in Ids : callbacks[c].scope # "none" =>
                         (callbacks[c].permit /\ callbacks[c].scope = "session1")
ThreadDoorUsesAllowlist == \A c \in Ids : callbacks[c].permit /\ Outer = "" =>
                            TrustedPeer /\ TrustedThreadDoor /\ callbacks[c].scope = Payload
OneReplyWinner == \A c \in Ids : Cardinality(callbacks[c].owners) <= 1
CancelOnlyTarget == \A c \in Ids : "cancel" \in callbacks[c].owners => Invocation(c) = "target"
CancelOnlySnapshot == \A c \in Ids : "cancel" \in callbacks[c].owners => c \in snapshot
NoCleanupClaim == profile = "cancel" => "cancel" \notin callbacks[3].owners
ConnectedOnly == channel = "up"
CancelOwnsBatch == \A i \in DOMAIN cut.batch : "cancel" \in callbacks[cut.batch[i]].owners
SerialCancelSends == /\ cut.sending = 0 \/ Front(cut.batch, cut.sending)
                     /\ \A i \in DOMAIN cut.batch : callbacks[cut.batch[i]].send = "queued" => cut.sending = cut.batch[i]
ReplyHasWinner == \A c \in Ids : callbacks[c].wait = "reply" => callbacks[c].owners # {}
ReplyUsesDirection == work # "wrongDirection"
NoStaleSettlement == /\ oldReply # "misdelivered"
                     /\ work = "ok" => workEpoch = epoch
HostEOFDrainsSent == io.hostEOF => work \notin {"wire", "guest", "reply"}
GuestEOFDrains == io.guestEOF => \A c \in Ids : callbacks[c].wait # "waiting"
EOFObserved == (channel = "down") ~> (io.hostEOF /\ io.guestEOF)
NestedSettles == (profile = "nested" /\ callbacks[1].pc = "nested") ~>
                   (work = "ok" /\ callbacks[1].wait = "reply")
PickedWorkFailsOnClose == (channel = "down" /\ work \in {"picked", "pending", "queued"}) ~>
                           (work \in {"sendFailed", "eof"} \/ io.oldWork \in {"sendFailed", "eof"})
AcknowledgedCancelFinishes == (cut.result = "positive" /\ control \in {"result", "claimed"}) ~>
                               (control = "done")
SelectedReplySettles == (profile = "cancel" /\ "cancel" \in callbacks[1].owners) ~>
                         (callbacks[1].wait \in {"reply", "eof"})

\* A submitted callback can still be queued when the cancel control takes its snapshot.
NoMissedQueuedCallback == cut.observer = "positive" =>
                           \A c \in missed : callbacks[c].wait # "waiting" \/ callbacks[c].owners # {}

\* A failure on one of these checks shows that the named schedule exists.
NoRetryWitness == ~(cut.attempt = 2 /\ cut.observer = "positive")
NoConnectedTimeoutWitness == ~(channel = "up" /\ cut.observer = "timeout" /\ control = "queued")
TimeoutWithLateAckReachable == channel = "up" /\ cut.observer = "timeout" /\ cut.cancellation
                               /\ cut.lateAck /\ cut.reply = "positive" /\ control = "done"
NoLateAckWitness == ~TimeoutWithLateAckReachable
NoSerialBatchWitness == ~(profile = "multi" /\ channel = "up" /\ control = "claimed"
                         /\ Len(cut.batch) = 1
                         /\ "cancel" \in callbacks[1].owners /\ "cancel" \in callbacks[3].owners
                         /\ callbacks[1].send \in {"wire", "read"} /\ cut.sending = 3)
NoHostDrainFirstWitness == ~(io.hostEOF /\ ~io.guestEOF /\ callbacks[1].wait = "waiting")
NoGuestDrainFirstWitness == ~(io.guestEOF /\ ~io.hostEOF /\ work \in HostPending)
====
