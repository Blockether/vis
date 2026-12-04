---- MODULE RuntimeSelectionPrompt_LatestRecovery ----
EXTENDS Naturals
CONSTANTS Gateways, TurnLimit
VARIABLES b, s
vars == <<b, s>>

\* Historical check: a gateway with only the default guest did not read an extra runtime_id.
LegacyInit(req) ==
    /\ s = "unused"
    /\ b = [request |-> req, created |-> FALSE, retry |-> FALSE, turn |-> "idle",
             prompt |-> "none", tool |-> "none", run |-> "none"]
BaselineInit == LegacyInit("omitted")
RawLegacyInit == LegacyInit("guest-b")
\* Current create and retry: gateway/server/sessions.clj:181-185,229-258 and gateway/state.clj:8444-8493.
LegacyCreate == /\ ~b.created /\ b' = [b EXCEPT !.created = TRUE]
LegacyRetry == /\ b.created /\ ~b.retry /\ b' = [b EXCEPT !.retry = TRUE]
\* The legacy actions have one runtime and one tool:
\* runtime/python_surface.clj:52-66; loop/transcript.clj:2270-2285.
LegacyPrompt == /\ b.created /\ b.turn = "idle"
                /\ b' = [b EXCEPT !.prompt = "guest-a", !.turn = "prompt"]
LegacyRequest == /\ b.turn = "prompt"
                  /\ b' = [b EXCEPT !.tool = "tool-a", !.turn = "sent"]
LegacyFinish == /\ b.turn = "sent" /\ b' = [b EXCEPT !.turn = "done"]
\* The current /run route accepts only the default guest: gateway/server/turns.clj:231-258; loop.clj:436-460.
LegacyRun == /\ b.created /\ b.turn \in {"idle", "done"}
              /\ b' = [b EXCEPT !.run = "guest-a"]
BaselineNext == (LegacyCreate \/ LegacyRetry \/ LegacyPrompt \/ LegacyRequest \/ LegacyFinish
                \/ LegacyRun \/ UNCHANGED b) /\ UNCHANGED s
BaselineTypeOK == /\ b.request \in {"omitted", "guest-b"}
                  /\ {b.created, b.retry} \subseteq BOOLEAN
                  /\ b.turn \in {"idle", "prompt", "sent", "done"}
                  /\ b.prompt \in {"none", "guest-a"} /\ b.tool \in {"none", "tool-a"}
                  /\ b.run \in {"none", "guest-a"}
DefaultGuestOnly == /\ (b.turn \in {"sent", "done"} => b.prompt = "guest-a" /\ b.tool = "tool-a")
              /\ (b.run # "none" => b.created /\ b.run = "guest-a")
ExplicitLegacyChoice == (b.created /\ b.request # "omitted") => b.request = "guest-a"

\* The modern check includes current code and PROPOSAL rules. Only optional
\* packages have saved digests. The two slot A refs are model inputs.
GuestARevision1 == <<"guest-a", "v1">>
GuestARevision2 == <<"guest-a", "v2">>
GuestBRevision1 == <<"guest-b", "v1">>
NoneRef == <<"none", "none">>
Refs == {NoneRef, GuestARevision1, GuestARevision2, GuestBRevision1}
RuntimeIds == {"guest-a", "guest-b"}
Requests == RuntimeIds \cup {"omitted", "unsupported"}
TurnSteps == {"idle", "boot", "ready", "sent", "lost", "error"}
ReplySteps == {"none", "accepted", "reused", "refused"}
Epochs == {"old", "new"}
Routes == {"initial", "replacement"}
ReopenResults == {"none", "refused", "opened"}

\* runtime/activation.clj:27-52,93-98 fixes the process boot view.
\* The legacy gateway in this check has no runtime feature or runtime_id readback.
ProposalInit ==
    /\ b = "unused"
    /\ \E g \in Gateways, epoch \in Epochs :
        /\ (g = "legacy" => epoch = "old")
        /\ s = [gateway |-> g, boot |-> epoch, desired |-> epoch, probe |-> "none",
                 route |-> "initial", probedRoute |-> "initial", routeOK |-> TRUE,
                 first |-> NoneRef, session |-> NoneRef, reply |-> "none", actual |-> "none",
                 requestOK |-> TRUE, step |-> "idle", turns |-> 0, prompt |-> NoneRef,
                 sections |-> 0, tool |-> NoneRef, worker |-> NoneRef, run |-> "none",
                 inherited |-> NoneRef, carried |-> NoneRef,
                 reopened |-> "none", reopenedRef |-> NoneRef, exactAvailable |-> FALSE]
ProposalTypeOK ==
    /\ s.gateway \in Gateways /\ {s.boot, s.desired} \subseteq Epochs
    /\ s.probe \in {"none", "legacy", "runtime-id"}
    /\ {s.route, s.probedRoute} \subseteq Routes /\ s.routeOK \in BOOLEAN
    /\ {s.inherited, s.carried, s.reopenedRef} \subseteq Refs
    /\ s.reopened \in ReopenResults /\ s.exactAvailable \in BOOLEAN
    /\ {s.first, s.session, s.prompt, s.tool, s.worker} \subseteq Refs
    /\ s.reply \in ReplySteps /\ s.requestOK \in BOOLEAN
    /\ s.actual \in RuntimeIds \cup {"none", "unsupported"}
    /\ s.step \in TurnSteps /\ s.turns \in 0..TurnLimit /\ s.sections \in 0..2
    /\ s.run \in {"none", "guest-a", "refused", "wrong-session"}

Default(req) == IF req = "omitted" THEN "guest-a" ELSE req
Catalog(epoch, r) == CASE r = "guest-a" -> IF epoch = "old" THEN GuestARevision1 ELSE GuestARevision2
                       [] r = "guest-b" /\ epoch = "old" -> GuestBRevision1
                       [] OTHER -> NoneRef
Advertised(req, sameRoute) ==
    Default(req) = "guest-a" \/ (s.probe = "runtime-id" /\ sameRoute)
Negotiated(req) == Advertised(req, s.probedRoute = s.route)
ServerSelection(req) == IF s.gateway = "legacy" THEN GuestARevision1 ELSE Catalog(s.boot, Default(req))
WireRuntime(r) == IF s.gateway = "legacy" THEN "none" ELSE r
Probe == /\ s.probe = "none" \/ s.probedRoute # s.route
         /\ s' = [s EXCEPT !.probedRoute = s.route,
                           !.probe = IF s.gateway = "legacy" THEN "legacy" ELSE "runtime-id"]
\* PROPOSAL: after the route changes, a receipt from the old gateway cannot permit a create for another guest.
MoveCreateRoute(g) == /\ s.session = NoneRef /\ s.route = "initial"
                      /\ s' = [s EXCEPT !.route = "replacement", !.gateway = g]
SelectNextCatalog == /\ s.gateway = "modern" /\ s.desired = "old"
                     /\ s' = [s EXCEPT !.desired = "new"]

\* gateway/state.clj:8460-8463,8476-8493. A replay keeps the first session and its
\* runtime for the cache lifetime. A failed create removes its cache entry.
Admission(req, gated) ==
    LET d == ServerSelection(req) IN
    /\ gated
    /\ s.session = NoneRef /\ d # NoneRef
    /\ s' = [s EXCEPT !.first = IF @ = NoneRef THEN d ELSE @,
                      !.session = d, !.actual = WireRuntime(d[1]), !.reply = "accepted",
                      !.requestOK = d[1] = Default(req),
                      !.routeOK = Default(req) = "guest-a" \/ s.probedRoute = s.route]
Replay(req, reuse, boundReply) ==
    LET d == IF reuse THEN s.session ELSE ServerSelection(req) IN
    /\ Negotiated(req) /\ s.session # NoneRef /\ s.reopened = "none" /\ d # NoneRef
    /\ s' = [s EXCEPT !.session = d, !.actual = WireRuntime(IF boundReply THEN d[1] ELSE Default(req)), !.reply = "reused"]
Deny(req) ==
    /\ ~Negotiated(req) \/ (s.session = NoneRef /\ ServerSelection(req) = NoneRef)
    /\ s' = [s EXCEPT !.reply = "refused", !.actual = "none"]

\* loop/environment.clj:540-550,885-889 binds the session adapter.
\* loop/iteration.clj:2460-2477 reuses a parent prefix only for the same runtime ID.
\* The model keeps a separate parent ref and removes its runtime section. The
\* code does not do that edit: it uses the compatible prefix or builds a new one.
\* PROPOSAL: Send checks readiness at send. The code checks earlier for a guest other than the default.
InheritPrefix(parentRef) ==
    /\ s.session # NoneRef /\ s.turns = 0 /\ s.inherited = NoneRef
    /\ parentRef # NoneRef
    /\ s' = [s EXCEPT !.inherited = parentRef]
StartTurn ==
    /\ s.session # NoneRef /\ s.reopened # "refused"
    /\ s.step = "idle" /\ s.turns < TurnLimit
    /\ s' = [s EXCEPT !.step = "boot", !.turns = @ + 1]
NextArtifact == Catalog(s.desired, s.session[1])

\* runtime/activation.clj:54-91 claims the exact saved digest or refuses it.
\* The model selects availability. The store keeps a pin for saved session rows.
Reopen(retained, exactOnly) ==
    LET d == IF retained THEN s.session ELSE IF exactOnly THEN NoneRef ELSE NextArtifact IN
    /\ s.session # NoneRef /\ s.step = "idle" /\ s.reopened = "none"
    /\ s.gateway = "modern" /\ s.boot = "old" /\ s.desired = "new"
    /\ s' = [s EXCEPT !.boot = s.desired, !.reopened = IF d = NoneRef THEN "refused" ELSE "opened",
                      !.exactAvailable = retained, !.reopenedRef = d]
WorkerRef == IF s.reopened = "opened" THEN s.reopenedRef ELSE s.session
ReadyWorker(d) ==
    /\ s.step \in {"boot", "lost"} /\ d # NoneRef
    /\ s' = [s EXCEPT !.step = IF @ = "lost" THEN "sent" ELSE "ready", !.worker = d]
WorkerFails(fallback) ==
    /\ s.step \in {"boot", "lost"}
    /\ s' = [s EXCEPT !.step = IF fallback THEN (IF @ = "lost" THEN "sent" ELSE "ready") ELSE "error",
                      !.worker = IF fallback THEN GuestARevision1 ELSE NoneRef]
BuildPrompt(d, oneSection, stripInherited) ==
    /\ s.step = "ready" /\ d # NoneRef /\ s.sections < 2
    /\ s' = [s EXCEPT !.prompt = d, !.sections = IF oneSection THEN 1 ELSE @ + 1,
                      !.carried = IF stripInherited THEN NoneRef ELSE s.inherited]
BuildTool(d) ==
    /\ s.step = "ready" /\ d # NoneRef
    /\ s' = [s EXCEPT !.tool = d]
Send(ready) == /\ s.step \in {"boot", "ready"} /\ s.prompt # NoneRef /\ s.tool # NoneRef
               /\ ready
               /\ s' = [s EXCEPT !.step = "sent"]
LoseWorker == /\ s.step \in {"ready", "sent"}
              /\ s' = [s EXCEPT !.step = IF @ = "ready" THEN "boot" ELSE "lost", !.worker = NoneRef]
CloseTurn == /\ s.step \in {"sent", "error"}
             /\ s' = [s EXCEPT !.step = "idle", !.prompt = NoneRef, !.tool = NoneRef,
                               !.worker = NoneRef, !.sections = 0, !.carried = NoneRef]

\* gateway/server/turns.clj:247-258 rejects a session with another guest on /run.
\* loop.clj:436-460 holds the session lock while it runs the block.
RunWithoutId(requireDefaultGuest) ==
    /\ s.session # NoneRef /\ s.reopened # "refused" /\ s.step = "idle"
    /\ s' = [s EXCEPT !.run = IF requireDefaultGuest /\ s.session[1] # "guest-a" THEN "refused"
                              ELSE IF s.session[1] = "guest-a" THEN "guest-a" ELSE "wrong-session"]
BootProgress == (ReadyWorker(IF s.step = "lost" THEN NextArtifact ELSE WorkerRef) \/ WorkerFails(FALSE)) /\ UNCHANGED b
ProposalStep ==
    \/ Probe \/ SelectNextCatalog \/ (\E g \in Gateways : MoveCreateRoute(g))
    \/ (\E req \in Requests : Admission(req, Negotiated(req)) \/ Replay(req, TRUE, TRUE) \/ Deny(req))
    \/ StartTurn \/ BootProgress \/ LoseWorker \/ CloseTurn
    \/ (\E parentRef \in Refs : InheritPrefix(parentRef))
    \/ (\E retained \in BOOLEAN : Reopen(retained, TRUE))
    \/ BuildPrompt(WorkerRef, TRUE, TRUE) \/ BuildTool(WorkerRef)
    \/ Send(s.step = "ready" /\ s.worker # NoneRef) \/ RunWithoutId(TRUE)
ProposalNext == (ProposalStep \/ UNCHANGED s) /\ UNCHANGED b
ProposalSpec == /\ ProposalInit /\ [][ProposalNext]_vars /\ WF_vars(BootProgress)
BootSettles == (s.step \in {"boot", "lost"}) ~> (s.step \in {"ready", "sent", "error"})

SupportedSelection == s.requestOK
OneSessionRuntime == s.session = s.first
ReplyMatchesSession == (s.reply \in {"accepted", "reused"}) => s.actual = WireRuntime(s.session[1])
OneRuntimeSection == /\ s.sections <= 1 /\ (s.step = "sent" => s.sections = 1)
ProviderPromptMatches == s.step = "sent" => s.prompt = s.session
ProviderToolMatches == s.step = "sent" => s.tool = s.session
WorkerMatches == s.step \in {"ready", "sent"} => s.worker = s.session
RunIsDefaultGuestOnly == s.run # "wrong-session"
CapabilityFromReceiver == s.routeOK
ProviderHasWorker == s.step = "sent" => s.worker # NoneRef
NoInheritedRuntime == s.step = "sent" => s.carried = NoneRef
ReopenExactOrRefuse == CASE s.reopened = "opened" -> s.exactAvailable /\ s.reopenedRef = s.first
                          [] s.reopened = "refused" -> ~s.exactAvailable /\ s.reopenedRef = NoneRef
                          [] OTHER -> TRUE
====
