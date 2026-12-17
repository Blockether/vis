/- Lean 4.24.0, no dependencies. Run `lean ExtensionReload.lean`.
   Model of how one turn uses extension scopes while reloads come: session.rs and
   providers.rs (Hold, retire, stop, stop_unapproved, is_revoked, after_op),
   extension_scope.rs (Scopes, ScopeRow, load_current, extension_scope), relay.rs
   (release_session) and runtime.rs (renew_scope, admit, evaluate). One event is
   the code between two awaits. Any other event can come between. An event that
   its lock or phase forbids does nothing: that task still waits.

   Assumed, not proved:
   - Rust does these transitions: the executor is local, and the tokio locks exclude.
   - A stopped worker runs no extension code. A restart in flight can still start
     and bind a worker before it sees `closed`, and then aborts it.
   - A load reads all approvals at one instant (`read`). `stop_unapproved` reads
     them once for all held scopes; Rust does one scope after the other.
   - Each extension has one worker. An approval is for a name here and in
     `stop_unapproved`: a new approved version lets the old one end its block.
   Not modelled: time, fairness, automations, views, provider leases, the session
   worker, its file grants, the reply of a hook. A hook that crashes or times out
   counts as asked.
   This is a safety proof, not a liveness proof.
   The theorems named `gap...` are traces that break a stronger claim. -/
import Std

namespace ExtensionReload

/-- `Key`. A root is a list of folders. `rest` is the runtime and the sources.
    Session 0 is the host scope "". -/
structure Key where
  sid : Nat
  root : Option (List Nat)
  rest : Nat
  deriving DecidableEq

/-- `provider_scope::covers`: a reload of `root` ends a scope at `held`. -/
def covers : Option (List Nat) → Option (List Nat) → Bool
  | none, _ => true
  | some root, some held => root.isPrefixOf held
  | some _, none => false

/-- Why the turn loads: its start, try `n` of `admit`, or the after-hooks. -/
inductive Purpose where
  | start | before (n : Nat) | after
  deriving DecidableEq

/-- A load that holds the gate of its session. `turn` is set when the turn
    awaits it. `snap` is what it knows as approved. -/
structure Load where
  key : Key
  turn : Option Purpose
  snap : List Nat

inductive Phase where
  | off
  /-- `renew_scope` passed its check of `released` and waits for the gate. -/
  | waiting (p : Purpose)
  | loading (p : Purpose)
  /-- The load returned generation `g`. `context_facts` and `bindings` await. -/
  | facts (p : Purpose) (g : Nat)
  | idle
  /-- The block holds its scope. `live` is what `renew_scope` returned in try `n`. -/
  | before (live : Bool) (n : Nat)
  | running (live : Bool)
  | after
  deriving DecidableEq

inductive Kind where
  | before | tool | after
  deriving DecidableEq

/-- One call of extension `ext` in generation `gen`. `ok`: its worker was not
    stopped. -/
structure Use where
  kind : Kind
  ext : Nat
  gen : Nat
  ok : Bool
  deriving DecidableEq

structure State where
  approved : List Nat
  /-- The kept scopes. Each scope is one generation of `Extensions`. -/
  rows : List Nat
  next : Nat
  key : Nat → Key
  exts : Nat → List Nat
  retired : Nat → Bool
  /-- `Extensions::stop` ran: all its workers ended for good. -/
  stopped : Nat → Bool
  /-- The worker of one extension ended for good: a cancelled tool, or its approval
      is gone. -/
  dead : Nat → Nat → Bool
  /-- A worker crashed and did not restart yet. -/
  down : Nat → Bool
  loads : List Load
  /-- The holds of the block. -/
  block : List Nat
  /-- The holds of async after-hooks and slash commands. -/
  tasks : List Nat
  phase : Phase
  /-- The scope of the turn. `none`: its first load failed (`missing`). -/
  cat : Option Nat
  released : Bool
  /-- The hooks that are not asked yet. -/
  todo : List Nat
  /-- A record for the proof: what this block called, the last call first. -/
  log : List Use

/-- The turn. `guards` have a before-hook for blocks, `afters` an after-hook, and
    `asyncs` of these run in the background. `loose` files need no approval. `old`
    is the original behaviour: a reload stops all workers at once, and the turn
    never renews its scope. -/
structure Cfg where
  key : Key
  guards : Nat → Bool
  afters : Nat → Bool
  asyncs : Nat → Bool
  loose : Nat → Bool
  old : Bool

inductive Event where
  | install (e : Nat) | revoke (e : Nat)
  | turnStart
  /-- A block starts. The last one ended, because the worker slot is one lock. -/
  | start
  /-- The turn gets the gate of its session. -/
  | load
  /-- The load of a session reads the approvals. -/
  | read (sid : Nat)
  /-- `bad` are the extensions that failed alone. `ok = false` fails the load. -/
  | loadDone (sid : Nat) (bad : List Nat) (ok : Bool)
  | factsDone
  /-- The next before-hook ends and does not block. -/
  | hook
  /-- All before-hooks ended: the check of `is_revoked`. -/
  | enter
  /-- A before-hook blocks, or the session worker does not start. -/
  | refuse
  | tool (e : Nat)
  | blockEnd
  | afterHook
  | leave
  | turnEnd
  /-- The block or the start of the turn is cancelled at an await. -/
  | cancel
  /-- A slash command takes a hold of a kept scope. -/
  | command (g : Nat)
  /-- An async after-hook or a command ends. -/
  | taskDone (g : Nat)
  /-- Another caller loads: a command, a view, or the reload itself. -/
  | envLoad (k : Key)
  /-- The end of a session reload, and the second half of a release. -/
  | reloadSession (sid : Nat)
  /-- It waits for nothing. Each running load that it covers starts again. -/
  | reloadCatalog (root : Option (List Nat))
  /-- `stop_unapproved`, the next step of both reloads. `ok = false`: Vis cannot
      read the approvals. -/
  | stopUnapproved (ok : Bool)
  /-- Idle time. -/
  | reap (g : Nat)
  /-- `release_session`: archive, delete or move. -/
  | release (sid : Nat)
  | cancelTool (g e : Nat)
  | crash (g : Nat) (down : Bool)

def works (s : State) (g e : Nat) : Bool := !s.stopped g && !s.dead g e

/-- `Extensions::is_revoked`. A scope without workers is never revoked. -/
def revoked (s : State) (g : Nat) : Bool := (s.exts g).any (fun e => !works s g e)

/-- `Catalog::is_closed`. -/
def ended (s : State) (g : Nat) : Bool := s.retired g || revoked s g

def held (s : State) (g : Nat) : Bool := s.block.contains g || s.tasks.contains g

/-- `is_scope_closed` of the turn. -/
def scopeEnded (s : State) : Bool := match s.cat with
  | none => true
  | some g => ended s g

def scopeRevoked (s : State) : Bool := match s.cat with
  | none => false
  | some g => revoked s g

def extsOf (s : State) : List Nat := match s.cat with
  | none => []
  | some g => s.exts g

/-- Change the holds. `Drop for Hold`: a retired scope stops with its last hold. -/
def hold (s : State) (b t : List Nat) : State :=
  { s with
    block := b
    tasks := t
    stopped := fun g => s.stopped g ||
      (s.retired g && held s g && !(b.contains g || t.contains g)) }

/-- Drop the rows `p`. `Drop for ScopeRow`: retire, and stop if there is no hold. -/
def drop (c : Cfg) (s : State) (p : Nat → Bool) : State :=
  { s with
    rows := s.rows.filter (fun g => !p g)
    retired := fun g => s.retired g || (s.rows.contains g && p g)
    stopped := fun g => s.stopped g || (s.rows.contains g && p g && (c.old || !held s g)) }

def locked (s : State) (sid : Nat) : Bool := s.loads.any (fun l => l.key.sid == sid)

/-- `strong_count > 1`: the turn has the catalog. -/
def inUse (s : State) (g : Nat) : Bool :=
  s.cat == some g || match s.phase with
    | .facts _ x => x == g
    | _ => false

/-- The rows that a load of `k` discards. -/
def discards (s : State) (k : Key) (g : Nat) : Bool :=
  s.key g == k || ((s.key g).sid == k.sid && k.sid != 0 &&
    !((s.key g).root != k.root && (s.key g).rest == k.rest && inUse s g))

/-- `extension_scope` with its gate: use the kept scope, or start a load. -/
def begin (c : Cfg) (s : State) (k : Key) (turn : Option Purpose) : State :=
  match s.rows.find? (fun g => s.key g == k && !revoked s g && !s.down g) with
  | some g => match turn with
    | some p => { s with phase := .facts p g }
    | none => s
  | none =>
    let s := drop c s (discards s k)
    { s with
      loads := ⟨k, turn, s.approved⟩ :: s.loads
      phase := match turn with
        | some p => .loading p
        | none => s.phase }

/-- The block ends: its result goes back, and its holds end. -/
def finish (s : State) : State := { hold s [] s.tasks with phase := .idle }

/-- `renew_scope` returned true. No await comes before the hold. -/
def settle (c : Cfg) (s : State) : Purpose → State
  | .start => { s with phase := .idle }
  | .before n => { hold s s.cat.toList s.tasks with
      phase := .before true n, todo := (extsOf s).filter c.guards }
  | .after => { hold s (s.cat.toList ++ s.block) s.tasks with
      phase := .after, todo := (extsOf s).filter c.afters }

/-- The load failed, or `renew_scope` returned false. `admit` holds the old scope. -/
def lost (s : State) : Purpose → State
  | .start => { s with phase := .idle }
  | .before n => { hold s s.cat.toList s.tasks with phase := .before false n, todo := [] }
  | .after => finish s

/-- `renew_scope` when the scope ended. -/
def replace (s : State) (p : Purpose) : State :=
  if s.released then lost s p else { s with phase := .waiting p }

def renew (c : Cfg) (s : State) (p : Purpose) : State :=
  if c.old || !scopeEnded s then settle c s p else replace s p

def limit : Nat := 4

def call (s : State) (k : Kind) (e : Nat) : List Use := match s.cat with
  | some g => ⟨k, e, g, works s g e⟩ :: s.log
  | none => s.log

/-- A load ends. Generation `next` is new. -/
def finishLoad (s : State) (l : Load) (bad : List Nat) : State :=
  { s with
    rows := s.next :: s.rows
    next := s.next + 1
    key := fun g => if g = s.next then l.key else s.key g
    exts := fun g => if g = s.next then l.snap.filter (fun e => !bad.contains e) else s.exts g
    phase := match l.turn with
      | some p => .facts p s.next
      | none => s.phase }

def step (c : Cfg) (s : State) : Event → State
  | .install e => { s with approved := e :: s.approved }
  | .revoke e => { s with approved := s.approved.filter (· != e) }
  | .turnStart => if s.phase = .off then
      { s with phase := .waiting .start, cat := none, released := false } else s
  | .start => if s.phase = .idle then renew c { s with log := [] } (.before 0) else s
  | .load => match s.phase with
    | .waiting p => if locked s c.key.sid then s else begin c s c.key (some p)
    | _ => s
  | .read sid => { s with
      loads := s.loads.map (fun l => if l.key.sid = sid then { l with snap := s.approved } else l) }
  | .loadDone sid bad ok => match s.loads.find? (fun l => l.key.sid == sid) with
    | none => s
    | some l =>
      let s := { s with loads := s.loads.filter (fun l => l.key.sid != sid) }
      if ok then finishLoad s l bad
      else match l.turn with
        | some p => lost s p
        | none => s
  | .factsDone => match s.phase with
    | .facts p g => settle c { s with cat := some g } p
    | _ => s
  | .hook => match s.phase, s.todo with
    | .before true _, e :: rest => { s with todo := rest, log := call s .before e }
    | _, _ => s
  | .enter => match s.phase, s.todo with
    | .before false _, _ =>
      if (extsOf s).any c.guards then finish s
      -- `stop`: a task can still hold the old workers.
      else { s with phase := .running false, stopped := fun g => s.stopped g || s.cat == some g }
    | .before true n, [] =>
      if c.old || !scopeRevoked s then { s with phase := .running true }
      else if n + 1 < limit then replace (finish s) (.before (n + 1))
      else finish s
    | _, _ => s
  | .refuse => match s.phase with
    | .before _ _ => finish s
    | _ => s
  | .tool e => match s.phase with
    | .running _ => if (extsOf s).contains e then { s with log := call s .tool e } else s
    | _ => s
  | .blockEnd => match s.phase with
    | .running live =>
      if live && (extsOf s).any (fun e => c.guards e || c.afters e) then
        if !c.old && scopeRevoked s then replace s .after else settle c s .after
      else finish s
    | _ => s
  | .afterHook => match s.phase, s.todo with
    | .after, e :: rest =>
      { hold s s.block (if c.asyncs e then s.cat.toList ++ s.tasks else s.tasks) with
        todo := rest, log := call s .after e }
    | _, _ => s
  | .leave => match s.phase, s.todo with
    | .after, [] => finish s
    | _, _ => s
  | .turnEnd => if s.phase = .idle then { s with phase := .off, cat := none } else s
  | .cancel => if s.phase = .off then s else
      { finish s with loads := s.loads.filter (fun l => l.turn.isNone) }
  | .command g => if s.rows.contains g && !revoked s g then hold s s.block (g :: s.tasks) else s
  | .taskDone g => hold s s.block (s.tasks.erase g)
  | .envLoad k => if locked s k.sid then s else begin c s k none
  | .reloadSession sid => if locked s sid then s else drop c s (fun g => (s.key g).sid == sid)
  | .reloadCatalog root => { drop c s (fun g => covers root (s.key g).root) with
      loads := s.loads.map (fun l =>
        if covers root l.key.root then { l with snap := s.approved } else l) }
  | .stopUnapproved ok => { s with dead := fun g e => s.dead g e || (s.retired g && held s g &&
      (s.exts g).contains e && !c.loose e && !(ok && s.approved.contains e)) }
  | .reap g => if !inUse s g && !held s g then drop c s (· == g) else s
  | .release sid => { s with
      released := s.released || sid == c.key.sid
      stopped := fun g => s.stopped g || (g < s.next && (s.key g).sid == sid) }
  | .cancelTool g e => { s with
      dead := fun x y => s.dead x y || (x == g && y == e && g < s.next && (s.exts g).contains e) }
  | .crash g b => { s with down := fun x => if x = g then b else s.down x }

def run (c : Cfg) (s : State) (es : List Event) : State := es.foldl (step c) s

def initial (approved : List Nat) : State :=
  ⟨approved, [], 0, fun _ => ⟨0, none, 0⟩, fun _ => [], fun _ => false, fun _ => false,
    fun _ _ => false, fun _ => false, [], [], [], .off, none, false, [], []⟩

/-- The block runs in the generation that `renew_scope` gave it. -/
def live : Phase → Bool
  | .before true _ | .running true | .after => true
  | _ => false

/- What each step keeps. -/

/-- Split a step into its cases. -/
macro "cases_step" e:ident : tactic => `(tactic|
  (cases $e:ident <;>
    simp only [step, renew, replace, begin, settle, lost, finish, finishLoad, hold, drop] <;>
    (repeat' split)))

/-- Retired, stopped and revoked are permanent. A generation never changes its code. -/
structure Later (s t : State) : Prop where
  next : s.next ≤ t.next
  retired : ∀ g, s.retired g = true → t.retired g = true
  stopped : ∀ g, s.stopped g = true → t.stopped g = true
  dead : ∀ g e, s.dead g e = true → t.dead g e = true
  key : ∀ g, g < s.next → t.key g = s.key g
  exts : ∀ g, g < s.next → t.exts g = s.exts g

theorem stepLater (c : Cfg) (s : State) (e : Event) : Later s (step c s e) := by
  cases_step e <;> constructor <;> grind

/-- The facts about the table, the holds and the turn. -/
structure Inv (c : Cfg) (s : State) : Prop where
  row : ∀ g ∈ s.rows, g < s.next ∧ s.retired g = false
  kept : ∀ g, g < s.next → s.retired g = false → g ∈ s.rows
  new : ∀ g, s.next ≤ g → s.retired g = false ∧ s.stopped g = false ∧ ∀ e, s.dead g e = false
  rest : ∀ g, s.retired g = true → held s g = true ∨ s.stopped g = true
  mine : ∀ l ∈ s.loads, ∀ p, l.turn = some p → s.phase = .loading p ∧ l.key = c.key
  cat : ∀ g, s.cat = some g → g < s.next ∧ s.key g = c.key
  facts : ∀ p g, s.phase = .facts p g → g < s.next ∧ s.key g = c.key
  tasks : ∀ g ∈ s.tasks, g < s.next
  block : ∀ g ∈ s.block, g < s.next
  holds : live s.phase = true → ∃ g, s.cat = some g ∧ g ∈ s.block

set_option maxHeartbeats 4000000 in
theorem stepInv {c : Cfg} {s : State} (new : c.old = false) (i : Inv c s) (e : Event) :
    Inv c (step c s e) := by
  obtain ⟨row, kept, nw, rest, mine, cat, facts, tasks, block, holds⟩ := i
  cases_step e <;> constructor <;> grind [held, scopeEnded, live]

theorem runAppend (c : Cfg) (s : State) (a b : List Event) :
    run c s (a ++ b) = run c (run c s a) b := by simp [run]

/-- A property that each step keeps holds after any run. -/
theorem runKeeps {c : Cfg} {P : State → Prop} {ok : Event → Prop}
    (keep : ∀ s e, ok e → P s → P (step c s e)) (es : List Event) :
    ∀ s, (∀ e ∈ es, ok e) → P s → P (run c s es) := by
  induction es with
  | nil => exact fun _ _ h => h
  | cons e es ih =>
    exact fun s a h => ih _ (fun x m => a x (by simp [m])) (keep s e (a e (by simp)) h)

theorem reachable (c : Cfg) (new : c.old = false) (a : List Nat) (es : List Event) :
    Inv c (run c (initial a) es) :=
  runKeeps (P := Inv c) (ok := fun _ => True) (fun _ e _ i => stepInv new i e) es _
    (fun _ _ => trivial)
    (by constructor <;> simp [initial, live])

theorem laterWorks {s t : State} (l : Later s t) {g e : Nat} (h : works s g e = false) :
    works t g e = false := by
  have := l.stopped g; have := l.dead g e
  grind [works]

/- 1. One block, one generation. -/

/-- The generations that the block has or will have. -/
def blockHas (s : State) (g : Nat) : Prop :=
  s.cat = some g ∨ g ∈ s.block ∨ ∃ p, s.phase = .facts p g

/-- No session release, no cancelled tool, and no package of the block loses its
    approval. All else is allowed: reloads, loads, crashes, a cancel of the block. -/
def Calm (c : Cfg) (s : State) : Event → Prop
  | .release _ | .cancelTool _ _ => False
  | .stopUnapproved ok => ∀ g, blockHas s g → ∀ e ∈ s.exts g,
      c.loose e = true ∨ (ok = true ∧ e ∈ s.approved)
  | _ => True

def CalmRun (c : Cfg) (s : State) : List Event → Prop
  | [] => True
  | e :: es => Calm c s e ∧ CalmRun c (step c s e) es

theorem calmDead {c : Cfg} {s : State} (e : Event) (q : Calm c s e) (g x : Nat)
    (h : blockHas s g) (m : x ∈ s.exts g) (a : s.dead g x = false) :
    (step c s e).dead g x = false := by
  cases e with
  | stopUnapproved ok => have := q g h x m; simp only [step]; grind
  | release _ | cancelTool _ _ => exact q.elim
  | _ =>
    simp only [step, renew, replace, begin, settle, lost, finish, finishLoad, hold, drop]
    repeat' split
    all_goals exact a

/-- A step that ends no hold stops no held scope, except for a release. -/
theorem heldStays {c : Cfg} {s : State} (new : c.old = false) (e : Event) (g : Nat)
    (no : ∀ x, e ≠ .release x) (n2 : e ≠ .enter) (h : held s g = true)
    (k : held (step c s e) g = true) (run : s.stopped g = false) :
    (step c s e).stopped g = false := by
  revert k
  cases_step e <;> grind [held]

def asked (c : Cfg) (g : Nat) (xs : List Nat) : List Use :=
  (xs.filter c.afters).map (fun e => ⟨.after, e, g, true⟩)

def isAfter (u : Use) : Bool := u.kind == .after

/-- What the block called up to now. A failed try reached nothing. -/
def Block (c : Cfg) (s : State) : Prop := match s.phase with
  | .before true _ => ∃ g, s.cat = some g ∧ (∀ u ∈ s.log, isAfter u = false) ∧
    ((s.stopped g = true ∧ ∀ u ∈ s.log, u.ok = false) ∨
      ((∀ e ∈ s.exts g, works s g e = true) ∧ ∀ u ∈ s.log, u.ok = true → u.gen = g))
  | .running true => ∃ g, s.cat = some g ∧ (∀ u ∈ s.log, isAfter u = false) ∧
    (∀ e ∈ s.exts g, works s g e = true) ∧ ∀ u ∈ s.log, u.ok = true → u.gen = g
  | .after => ∃ g, s.cat = some g ∧ (∀ e ∈ s.exts g, works s g e = true) ∧
    (∀ e ∈ s.todo, e ∈ s.exts g) ∧ (∀ u ∈ s.log, u.ok = true → u.gen = g) ∧
    (s.log.filter isAfter).reverse ++ s.todo.map (fun e => ⟨.after, e, g, true⟩) =
      asked c g (s.exts g)
  | .running false => ∀ u ∈ s.log, u.ok = true → s.cat = some u.gen
  | .facts (.before _) g => (∀ e ∈ s.exts g, s.dead g e = false) ∧
    ∀ u ∈ s.log, isAfter u = false ∧ u.ok = false
  | .before false _ | .waiting (.before _) | .loading (.before _) =>
    ∀ u ∈ s.log, isAfter u = false ∧ u.ok = false
  | .waiting .after | .loading .after | .facts .after _ => False
  | _ => ∃ g, ∀ u ∈ s.log, u.ok = true → u.gen = g

theorem runsOn {c : Cfg} {s : State} (new : c.old = false) (i : Inv c s) (e : Event)
    (q : Calm c s e) (n2 : e ≠ .enter) (g : Nat) (hc : s.cat = some g) (h : g ∈ s.block)
    (k : g ∈ (step c s e).block) (x : Nat) (m : x ∈ s.exts g) (o : works s g x = true) :
    (step c s e).exts g = s.exts g ∧ works (step c s e) g x = true := by
  have a : s.stopped g = false ∧ s.dead g x = false := by grind [works]
  have b := heldStays new e g (fun y z => by rw [z] at q; exact q) n2 (by simp [held, h])
    (by simp [held, k]) a.1
  have d := calmDead e q g x (.inl hc) m a.2
  exact ⟨(stepLater c s e).exts g (i.block g h), by simp [works, b, d]⟩

/-- A step that does not touch the block. -/
theorem sameBlock {c : Cfg} {s : State} (new : c.old = false) (i : Inv c s) (e : Event)
    (q : Calm c s e) (b : Block c s) (n2 : e ≠ .enter) (ph : (step c s e).phase = s.phase)
    (ct : (step c s e).cat = s.cat) (lg : (step c s e).log = s.log)
    (td : (step c s e).todo = s.todo) (bl : (step c s e).block = s.block) :
    Block c (step c s e) := by
  have later := stepLater c s e
  have on : ∀ g, s.cat = some g → live s.phase = true → (step c s e).exts g = s.exts g ∧
      ∀ x ∈ s.exts g, works s g x = true → works (step c s e) g x = true := by
    intro g hc l
    obtain ⟨y, hy, m⟩ := i.holds l
    rw [hc] at hy; cases hy
    exact ⟨later.exts g (i.block g m), fun x hx o =>
      (runsOn new i e q n2 g hc m (bl ▸ m) x hx o).2⟩
  unfold Block at b ⊢
  rw [ph, ct, lg, td]
  split at b
  · rename_i h; obtain ⟨g, hc, a, o⟩ := b; have := on g hc (by simp [h, live])
    refine ⟨g, hc, a, ?_⟩
    rcases o with o | o
    · exact .inl ⟨later.stopped g o.1, o.2⟩
    · exact .inr ⟨fun x hx => this.2 x (this.1 ▸ hx) (o.1 x (this.1 ▸ hx)), o.2⟩
  · rename_i h; obtain ⟨g, hc, a, o, u⟩ := b; have := on g hc (by simp [h, live])
    exact ⟨g, hc, a, fun x hx => this.2 x (this.1 ▸ hx) (o x (this.1 ▸ hx)), u⟩
  · rename_i h; obtain ⟨g, hc, o, t, u, l⟩ := b; have := on g hc (by simp [h, live])
    exact ⟨g, hc, fun x hx => this.2 x (this.1 ▸ hx) (o x (this.1 ▸ hx)),
      this.1.symm ▸ t, u, this.1.symm ▸ l⟩
  · exact b
  · rename_i g h
    have same := later.exts g (i.facts _ g h).1
    refine ⟨fun x hx => ?_, b.2⟩
    rw [same] at hx
    exact calmDead e q g x (.inr (.inr ⟨_, h⟩)) hx (b.1 x hx)
  all_goals exact b

theorem blockOne {c : Cfg} {s : State} (b : Block c s) :
    ∃ g, ∀ u ∈ s.log, u.ok = true → u.gen = g := by
  unfold Block at b
  split at b
  · obtain ⟨g, _, _, o | o⟩ := b
    · exact ⟨g, fun u m k => by rw [o.2 u m] at k; cases k⟩
    · exact ⟨g, o.2⟩
  · obtain ⟨g, _, _, _, o⟩ := b; exact ⟨g, o⟩
  · obtain ⟨g, _, _, _, o, _⟩ := b; exact ⟨g, o⟩
  · cases h : s.cat with
    | none => exact ⟨0, fun u m k => by have := b u m k; rw [h] at this; cases this⟩
    | some g => exact ⟨g, fun u m k => by have := b u m k; rw [h] at this; cases this; rfl⟩
  · exact ⟨0, fun u m k => by rw [(b.2 u m).2] at k; cases k⟩
  · exact ⟨0, fun u m k => by rw [(b u m).2] at k; cases k⟩
  · exact ⟨0, fun u m k => by rw [(b u m).2] at k; cases k⟩
  · exact ⟨0, fun u m k => by rw [(b u m).2] at k; cases k⟩
  all_goals first | exact b.elim | exact b

theorem settleBefore {c : Cfg} {s : State} (n g : Nat) (hc : s.cat = some g)
    (none : ∀ u ∈ s.log, isAfter u = false ∧ u.ok = false)
    (dead : ∀ x ∈ s.exts g, s.dead g x = false) : Block c (settle c s (.before n)) := by
  refine ⟨g, hc, fun u m => (none u m).1, ?_⟩
  cases h : s.stopped g with
  | true => exact .inl ⟨by simp [settle, hold, h], fun u m => (none u m).2⟩
  | false => exact .inr ⟨fun x hx => by simp [settle, hold, works, h, hc, dead x hx],
      fun u m k => by rw [(none u m).2] at k; cases k⟩

theorem replaceBefore {c : Cfg} {s : State} (n : Nat)
    (none : ∀ u ∈ s.log, isAfter u = false ∧ u.ok = false) :
    Block c (replace s (.before n)) := by
  unfold replace; split <;> exact none

theorem finishBlock {c : Cfg} {s : State} (b : Block c s) : Block c (finish s) := by
  have := blockOne b
  exact this

theorem stepBlock {c : Cfg} {s : State} (new : c.old = false) (i : Inv c s) (e : Event)
    (q : Calm c s e) (b : Block c s) : Block c (step c s e) := by
  have same := sameBlock new i e q b
  have one := blockOne b
  cases e with
  | turnStart =>
    simp only [step] at same ⊢; split
    · exact one
    · exact b
  | start =>
    simp only [step, renew]; split
    · split
      · rename_i h
        have h : scopeEnded s = false := by simpa [new, scopeEnded, ended, revoked, works] using h
        cases hc : s.cat with
        | none => simp [scopeEnded, hc] at h
        | some g =>
          refine settleBefore (s := { s with log := [], cat := some g }) 0 g rfl
            (fun u m => by cases m) (fun x hx => ?_)
          simp [scopeEnded, hc, ended, revoked, works] at h
          exact (h.2 x hx).2
      · exact replaceBefore 0 (fun u m => by cases m)
    · exact b
  | load =>
    simp only [step]; split
    · rename_i p h
      split
      · exact b
      · simp only [Block, h] at b
        unfold begin
        split
        · rename_i g hg
          have hg := List.find?_some hg
          cases p with
          | start => exact one
          | after => exact b.elim
          | before n =>
            refine ⟨fun x hx => ?_, b⟩
            simp [revoked, works] at hg
            exact (hg.1.2 x hx).2
        · cases p with
          | start => exact one
          | after => exact b.elim
          | before n => exact b
    · exact b
  | loadDone sid bad ok =>
    simp only [step] at same ⊢
    split at same
    · exact b
    · rename_i l hl
      cases ht : l.turn with
      | none =>
        simp only [ht, finishLoad] at same ⊢
        cases ok <;> exact same (by simp) rfl rfl rfl rfl rfl
      | some p =>
        have h := (i.mine l (List.mem_of_find?_eq_some hl) p ht).1
        simp only [Block, h] at b
        cases p with
        | start => cases ok <;> simp only [finishLoad, ht] <;> exact one
        | after => exact b.elim
        | before n =>
          cases ok
          · simpa [lost, ht] using b
          · simp only [if_true, finishLoad, ht]
            exact ⟨fun x _ => (i.new s.next (Nat.le_refl _)).2.2 x, b⟩
  | factsDone =>
    simp only [step]; split
    · rename_i p g h
      simp only [Block, h] at b
      cases p with
      | start => exact one
      | after => exact b.elim
      | before n => exact settleBefore (s := { s with cat := some g }) n g rfl b.2 b.1
    · exact b
  | hook =>
    simp only [step]; split
    · rename_i n e rest h _
      simp only [Block, h] at b ⊢
      obtain ⟨g, hc, a, o⟩ := b
      refine ⟨g, hc, ?_, ?_⟩
      · simp only [call, hc]; simp [isAfter]; simpa [isAfter] using a
      · rcases o with o | o
        · exact .inl ⟨o.1, by simp [call, hc, works, o.1]; exact o.2⟩
        · exact .inr ⟨o.1, by simp [call, hc]; exact o.2⟩
    · exact b
  | enter =>
    simp only [step]; split
    · rename_i h
      simp only [Block, h] at b
      split
      · exact one
      · exact fun u m k => by rw [(b u m).2] at k; cases k
    · rename_i n h _
      simp only [Block, h] at b
      obtain ⟨g, hc, a, o⟩ := b
      split
      · rename_i r
        have r : revoked s g = false := by simpa [new, scopeRevoked, hc] using r
        have w : ∀ x ∈ s.exts g, works s g x = true := by simpa [revoked] using r
        refine ⟨g, hc, a, w, ?_⟩
        rcases o with o | o
        · exact fun u m k => by rw [o.2 u m] at k; cases k
        · exact o.2
      · rename_i r
        split
        · refine replaceBefore _ ?_
          rcases o with o | o
          · exact fun u m => ⟨a u m, o.2 u m⟩
          · exfalso; apply r
            simpa [new, scopeRevoked, hc, revoked] using o.1
        · exact one
    · exact b
  | refuse => simp only [step]; split <;> first | exact one | exact b
  | tool e =>
    simp only [step]; split
    · rename_i l h
      split
      · cases l with
        | false =>
          simp only [Block, h] at b ⊢
          cases hc : s.cat with
          | none => simpa [call, hc] using b
          | some g => simp only [call, hc]; simpa [hc] using b
        | true =>
          simp only [Block, h] at b ⊢
          obtain ⟨g, hc, a, w, o⟩ := b
          refine ⟨g, hc, ?_, w, ?_⟩
          · simp only [call, hc]; simp [isAfter]; simpa [isAfter] using a
          · simpa [call, hc] using o
      · exact b
    · exact b
  | blockEnd =>
    simp only [step]; split
    · rename_i l h
      split
      · rename_i r
        cases l with
        | false => simp at r
        | true =>
          simp only [Block, h] at b
          obtain ⟨g, hc, a, w, o⟩ := b
          have r : scopeRevoked s = false := by simpa [scopeRevoked, hc, revoked] using w
          simp only [new, r, Bool.not_false, Bool.and_false, Bool.false_eq_true, if_false]
          refine ⟨g, hc, ?_, ?_, o, ?_⟩
          · intro x hx; have := w x hx
            simp [works, settle, hold, hc] at this ⊢; exact this
          · intro x hx; simp [settle, extsOf, hc] at hx; exact hx.1
          · have : s.log.filter isAfter = [] := List.filter_eq_nil_iff.mpr (by simpa using a)
            simp [settle, hold, this, extsOf, hc, asked]
      · exact one
    · exact b
  | afterHook =>
    simp only [step]; split
    · rename_i e rest h td
      simp only [Block, h] at b
      obtain ⟨g, hc, w, t, o, l⟩ := b
      simp only [Block, hold, h]
      have we := w e (t e (by simp [td]))
      obtain ⟨y, hy, m⟩ := i.holds (by simp [h, live])
      rw [hc] at hy; cases hy
      refine ⟨g, hc, ?_, fun x hx => t x (by simp [td, hx]), ?_, ?_⟩
      · intro x hx; have := w x hx
        simp [works, m] at this ⊢; exact this
      · simpa [call, hc] using o
      · rw [td] at l
        simp only [call, hc, we]
        simpa [isAfter] using l
    · exact b
  | leave => simp only [step]; split <;> first | exact one | exact b
  | turnEnd => simp only [step]; split <;> first | exact one | exact b
  | cancel => simp only [step]; split <;> first | exact one | exact b
  | envLoad k =>
    revert same
    simp only [step, begin]; split
    · exact fun _ => b
    · split
      · exact fun _ => b
      · exact fun same => same (by simp) rfl rfl rfl rfl rfl
  | reloadSession _ | reap _ | command _ =>
    revert same
    simp only [step]; split <;> exact fun same => same (by simp) rfl rfl rfl rfl rfl
  | release _ | cancelTool _ _ => exact q.elim
  | _ => exact same (by simp) rfl rfl rfl rfl rfl

theorem runBlock {c : Cfg} (new : c.old = false) (es : List Event) : ∀ {s : State}, Inv c s →
    Block c s → CalmRun c s es → Block c (run c s es) := by
  induction es with
  | nil => exact fun _ b _ => b
  | cons e es ih => exact fun i b q => ih (stepInv new i e) (stepBlock new i e q.1 b) q.2

/-- The log of the last block does not count: a block starts with an empty log. -/
theorem fromStart {c : Cfg} (new : c.old = false) {s : State} (i : Inv c s)
    (idle : s.phase = .idle) (es : List Event) (q : CalmRun c s (.start :: es)) :
    Block c (run c s (.start :: es)) := by
  have e : run c s (.start :: es) = run c { s with log := [] } (.start :: es) := by
    simp [run, step, idle]
  have q' : CalmRun c { s with log := [] } (.start :: es) := by
    refine ⟨trivial, ?_⟩
    have : step c { s with log := [] } .start = step c s .start := by simp [step, idle]
    rw [this]; exact q.2
  rw [e]
  refine runBlock new _ ⟨i.row, i.kept, i.new, i.rest, i.mine, i.cat, i.facts, i.tasks, i.block,
    i.holds⟩ ?_ q'
  simp only [Block, idle]
  exact ⟨0, fun u m => by cases m⟩

/-- A block that starts after any history: all calls that reach a worker, of its
    before-hooks, tools and after-hooks, use one generation, whatever reloads come. -/
theorem oneGeneration (c : Cfg) (new : c.old = false) (a : List Nat) (pre es : List Event)
    (idle : (run c (initial a) pre).phase = .idle)
    (q : CalmRun c (run c (initial a) pre) (.start :: es)) :
    ∃ g, ∀ u ∈ (run c (initial a) (pre ++ .start :: es)).log, u.ok = true → u.gen = g := by
  rw [runAppend]
  exact blockOne (fromStart new (reachable c new a pre) idle es q)

/-- And when the after-hooks end (`leave` needs `todo = []`), each after-hook of that
    generation was asked exactly once, in order, and its worker was alive. -/
theorem afterHooksOnce (c : Cfg) (new : c.old = false) (a : List Nat) (pre es : List Event)
    (idle : (run c (initial a) pre).phase = .idle)
    (q : CalmRun c (run c (initial a) pre) (.start :: es)) :
    let s := run c (initial a) (pre ++ .start :: es)
    s.phase = .after → s.todo = [] → ∃ g, s.cat = some g ∧
      (s.log.filter isAfter).reverse = asked c g (s.exts g) := by
  intro s ph td
  have b := fromStart new (reachable c new a pre) idle es q
  rw [← runAppend] at b
  change Block c s at b
  simp only [Block, ph, td] at b
  obtain ⟨g, hc, _, _, _, l⟩ := b
  exact ⟨g, hc, by simpa using l⟩

/-- A block with a live scope goes to its after-hooks, unless the scope has none. -/
theorem endAsksHooks (c : Cfg) (new : c.old = false) (a : List Nat) (pre es : List Event)
    (idle : (run c (initial a) pre).phase = .idle)
    (q : CalmRun c (run c (initial a) pre) (.start :: es)) :
    let s := run c (initial a) (pre ++ .start :: es)
    s.phase = .running true → (step c s .blockEnd).phase = .after ∨
      ∀ g, s.cat = some g → asked c g (s.exts g) = [] := by
  intro s ph
  have b := fromStart new (reachable c new a pre) idle es q
  rw [← runAppend] at b
  change Block c s at b
  simp only [Block, ph] at b
  obtain ⟨g, hc, _, w, _⟩ := b
  have r : scopeRevoked s = false := by simpa [scopeRevoked, hc, revoked] using w
  simp only [step, ph, r]
  split
  · exact .inl (by simp [settle])
  · rename_i no
    refine .inr fun x hx => ?_
    rw [hc] at hx; cases hx
    simp [extsOf, hc] at no
    simp [asked]; exact fun e m => (no e m).2

/- 2. A later block has a new generation. -/

/-- The generation that a block with a live scope has, or takes next. -/
def uses (s : State) (g : Nat) : Prop :=
  (live s.phase = true ∧ s.cat = some g) ∨ ∃ p, s.phase = .facts p g

theorem stepFresh {c : Cfg} {s : State} (new : c.old = false) (i : Inv c s) (old : Nat → Bool)
    (was : ∀ g, old g = true → s.retired g = true) (e : Event)
    (h : ∀ g, uses s g → old g = false) : ∀ g, uses (step c s e) g → old g = false := by
  have row := i.row
  have fresh := i.new
  simp only [uses] at h ⊢
  cases_step e <;> grind [live, scopeEnded, ended]

/-- Take any state in which no block runs. A generation that is retired there is
    never the live scope of a later block. So the first block after a completed
    reload takes a new one, or it runs without extensions (`running false`). -/
theorem laterBlockIsNew (c : Cfg) (new : c.old = false) (a : List Nat) (pre es : List Event)
    (idle : (run c (initial a) pre).phase = .idle) (g : Nat)
    (gone : (run c (initial a) pre).retired g = true) :
    let s := run c (initial a) (pre ++ es)
    live s.phase = true → s.cat ≠ some g := by
  intro s l hc
  have h : ∀ es (t : State), Inv c t → (∀ x, (run c (initial a) pre).retired x = true →
      t.retired x = true) → (∀ x, uses t x → (run c (initial a) pre).retired x = false) →
      ∀ x, uses (run c t es) x → (run c (initial a) pre).retired x = false := by
    intro es
    induction es with
    | nil => exact fun _ _ _ h => h
    | cons e es ih =>
      intro t i was h
      refine ih _ (stepInv new i e) (fun x k => (stepLater c t e).retired x (was x k)) ?_
      exact stepFresh new i _ was e h
  have := h es _ (reachable c new a pre) (fun _ k => k) (by simp [uses, idle, live]) g
    (by rw [← runAppend]; exact .inl ⟨l, hc⟩)
  rw [gone] at this; cases this

theorem stepCalls {c : Cfg} {s : State} (old : Nat → Bool) (e : Event)
    (h : ∀ g, uses s g → old g = false)
    (off : s.phase = .running false → ∀ g, s.cat = some g → s.stopped g = true)
    (l : ∀ u ∈ s.log, u.ok = true → old u.gen = false) :
    let t := step c s e
    (t.phase = .running false → ∀ g, t.cat = some g → t.stopped g = true) ∧
      ∀ u ∈ t.log, u.ok = true → old u.gen = false := by
  simp only [uses] at h
  have on : s.phase = .running false ∨ ∀ b, s.phase = .running b → live s.phase = true := by
    cases s.phase with
    | running b => cases b <;> simp [live]
    | _ => simp
  constructor
  · cases_step e <;> grind
  · cases_step e <;> grind [live, call, works]

/-- The same for each call, with no exception: no before-hook, tool or after-hook of
    a later block reaches a worker of a retired generation. This holds also when its
    load fails, and with any releases, cancels and reloads. -/
theorem laterCallsAreNew (c : Cfg) (new : c.old = false) (a : List Nat) (pre es : List Event)
    (idle : (run c (initial a) pre).phase = .idle) (g : Nat)
    (gone : (run c (initial a) pre).retired g = true) :
    ∀ u ∈ (run c (initial a) (pre ++ .start :: es)).log, u.ok = true → u.gen ≠ g := by
  have h : ∀ es (t : State), Inv c t → (∀ x, (run c (initial a) pre).retired x = true →
      t.retired x = true) → (∀ x, uses t x → (run c (initial a) pre).retired x = false) →
      (t.phase = .running false → ∀ x, t.cat = some x → t.stopped x = true) →
      (∀ u ∈ t.log, u.ok = true → (run c (initial a) pre).retired u.gen = false) →
      ∀ u ∈ (run c t es).log, u.ok = true → (run c (initial a) pre).retired u.gen = false := by
    intro es
    induction es with
    | nil => exact fun _ _ _ _ _ l => l
    | cons e es ih =>
      intro t i was h off l
      have n := stepCalls (c := c) _ e h off l
      refine ih _ (stepInv new i e) (fun x k => (stepLater c t e).retired x (was x k)) ?_ n.1 n.2
      exact stepFresh new i _ was e h
  intro u m ok same
  have i := reachable c new a pre
  have e : run c (initial a) (pre ++ .start :: es) =
      run c { run c (initial a) pre with log := [] } (.start :: es) := by
    rw [runAppend]; simp [run] at idle ⊢; simp [step, idle]
  rw [e] at m
  have := h (.start :: es) { run c (initial a) pre with log := [] }
    ⟨i.row, i.kept, i.new, i.rest, i.mine, i.cat, i.facts, i.tasks, i.block, i.holds⟩
    (fun _ k => k) (by simp [uses, idle, live]) (by simp [idle]) (by simp) u m ok
  rw [same, gone] at this; cases this

/- 3. No leak and no early stop. -/

/-- A retired scope without a hold is stopped. -/
theorem retiredStops (c : Cfg) (new : c.old = false) (a : List Nat) (es : List Event) (g : Nat) :
    let s := run c (initial a) es
    s.retired g = true → held s g = false → s.stopped g = true := by
  intro s r h
  rcases (reachable c new a es).rest g r with k | k
  · rw [show held s g = true from k] at h; cases h
  · exact k

/-- Each generation is stopped, kept in a row, or still held by running work. -/
theorem noLeak (c : Cfg) (new : c.old = false) (a : List Nat) (es : List Event) (g : Nat) :
    let s := run c (initial a) es
    g < s.next → s.stopped g = true ∨ g ∈ s.rows ∨ held s g = true := by
  intro s lt
  have i := reachable c new a es
  cases r : s.retired g with
  | true => exact (i.rest g r).elim (fun k => .inr (.inr k)) .inl
  | false => exact .inr (.inl (i.kept g lt r))

/-- A reload, a load or the reaper. -/
def reloads : Event → Prop
  | .reloadSession _ | .reloadCatalog _ | .envLoad _ | .load | .reap _ => True
  | _ => False

/-- None of them stops a held scope or one of its workers. -/
theorem heldRunsOn (c : Cfg) (new : c.old = false) (s : State) (e : Event) (r : reloads e)
    (g x : Nat) (h : held s g = true) : works (step c s e) g x = works s g x := by
  cases e <;> try exact r.elim
  all_goals
    simp only [step, begin, drop]
    repeat' split
    all_goals simp [works, h, new]

/- 4. An extension without approval. `cov` are the scopes that the reload covers. -/

def Gone (cov : Key → Bool) (e : Nat) (s : State) : Prop :=
  e ∉ s.approved ∧ (∀ l ∈ s.loads, cov l.key = true → e ∉ l.snap) ∧
    ∀ g, g < s.next → cov (s.key g) = true → s.retired g = false → e ∉ s.exts g

def Dead (cov : Key → Bool) (e : Nat) (s : State) : Prop :=
  ∀ g, g < s.next → cov (s.key g) = true → e ∈ s.exts g → works s g e = false

theorem stepGone {c : Cfg} {cov : Key → Bool} {e : Nat} {s : State} (ev : Event)
    (no : ev ≠ .install e) (h : Gone cov e s) : Gone cov e (step c s ev) := by
  obtain ⟨a, l, x⟩ := h
  simp only [Gone]
  cases_step ev <;> grind

theorem stepDead {c : Cfg} {cov : Key → Bool} {e : Nat} {s : State} (ev : Event)
    (h : Gone cov e s) (d : Dead cov e s) : Dead cov e (step c s ev) := by
  intro g lt hc m
  have t := stepLater c s ev
  by_cases k : g < s.next
  · rw [t.key g k] at hc; rw [t.exts g k] at m
    exact laterWorks t (d g k hc m)
  · exfalso
    obtain ⟨_, l, _⟩ := h
    revert lt hc m
    cases_step ev <;> grind

theorem runGone {c : Cfg} {cov : Key → Bool} {e : Nat} (es : List Event) : ∀ {s : State},
    (∀ ev ∈ es, ev ≠ .install e) → Gone cov e s →
    Gone cov e (run c s es) ∧ (Dead cov e s → Dead cov e (run c s es)) := by
  induction es with
  | nil => exact fun _ h => ⟨h, fun d => d⟩
  | cons ev es ih =>
    intro s no h
    have n := ih (fun x m => no x (by simp [m])) (stepGone (c := c) ev (no ev (by simp)) h)
    exact ⟨n.1, fun d => n.2 (stepDead ev h d)⟩

/-- The scopes and loads that a reload covers. -/
def coveredBy : Event → Key → Bool
  | .reloadSession sid, k => k.sid == sid
  | .reloadCatalog root, k => covers root k.root
  | _, _ => false

/-- A session reload has the gate of its session. A catalog reload needs no lock. -/
def admitted (s : State) : Event → Prop
  | .reloadSession sid => locked s sid = false
  | .reloadCatalog _ => True
  | _ => False

/-- Extension `e` has no approval when a reload drops the rows. After that reload
    read the approvals (`stopUnapproved`), no worker of `e` in a covered scope
    works: not in the block or task that ran, and not in a later one. This holds
    until `e` is installed again, also when the approvals cannot be read. -/
theorem unapprovedNeverRuns (c : Cfg) (new : c.old = false) (a : List Nat) (e : Nat)
    (reload : Event) (pre mid es : List Event) (ok : Bool)
    (package : c.loose e = false)
    (gotLocks : admitted (run c (initial a) pre) reload)
    (revoked : e ∉ (run c (initial a) pre).approved)
    (no : ∀ ev ∈ mid ++ es, ev ≠ .install e) :
    let s := run c (initial a) (pre ++ reload :: mid ++ .stopUnapproved ok :: es)
    ∀ g, g < s.next → coveredBy reload (s.key g) = true →
      e ∈ s.exts g → works s g e = false := by
  intro s g lt cv m
  have i0 := reachable c new a pre
  have g0 : Gone (coveredBy reload) e (step c (run c (initial a) pre) reload) := by
    have kept := i0.kept
    cases reload <;> try exact gotLocks.elim
    · have free : locked _ _ = false := gotLocks
      simp only [step, free, Bool.false_eq_true, if_false]
      simp only [locked] at free
      refine ⟨revoked, ?_, ?_⟩ <;> simp only [drop, coveredBy] <;> grind
    · simp only [step]
      refine ⟨revoked, ?_, ?_⟩ <;> simp only [drop, coveredBy] <;> grind
  have g1 := (runGone (c := c) mid (fun x k => no x (by simp [k])) g0).1
  let t := run c (step c (run c (initial a) pre) reload) mid
  have it : Inv c t := by
    have := reachable c new a (pre ++ reload :: mid)
    rw [runAppend] at this; exact this
  have d1 : Dead (coveredBy reload) e (step c t (.stopUnapproved ok)) := by
    intro x lx hx mx
    simp only [step] at lx hx mx ⊢
    have r : t.retired x = true := by
      cases r : t.retired x with
      | true => rfl
      | false => exact absurd mx (g1.2.2 x lx hx r)
    have na : t.approved.contains e = false := by simpa using g1.1
    rcases it.rest x r with k | k
    · have mx' : (t.exts x).contains e = true := by simpa using mx
      simp only [works, r, k, package, na, mx', Bool.and_false, Bool.not_false, Bool.and_true,
        Bool.or_true, Bool.not_true]
    · simp only [works, k, Bool.not_true, Bool.false_and]
  have g2 := stepGone (c := c) (.stopUnapproved ok) (by simp) g1
  have d2 := (runGone (c := c) es (fun x k => no x (by simp [k])) g2).2 d1
  have same : s = run c (step c t (.stopUnapproved ok)) es := by
    simp [s, t, run]
  rw [same] at lt cv m ⊢
  exact d2 g lt cv m

/- 5. No block runs past a hook that a stop cut off. -/

/-- The record of one try of `admit`. -/
def Asked (c : Cfg) (s : State) : Prop :=
  (∀ u ∈ s.log, u.ok = false → works s u.gen u.ext = false) ∧
  ∀ n, s.phase = .before true n → ∀ g, s.cat = some g →
    (∀ x ∈ s.todo, x ∈ s.exts g) ∧ ∀ x ∈ s.exts g, c.guards x = true →
      x ∈ s.todo ∨ ∃ ok, (⟨.before, x, g, ok⟩ : Use) ∈ s.log

theorem stepAsked {c : Cfg} {s : State} (i : Inv c s) (e : Event)
    (h : Asked c s) : Asked c (step c s e) := by
  have later := stepLater c s e
  have lt := i.cat
  obtain ⟨no, all⟩ := h
  refine ⟨?_, ?_⟩
  · have old : ∀ u ∈ s.log, u.ok = false → works (step c s e) u.gen u.ext = false :=
      fun u m k => laterWorks later (no u m k)
    revert old
    cases_step e <;> grind [call, works]
  · revert later
    cases_step e <;> intro later <;> grind [call, extsOf]

/-- If a block is admitted after any history, with reloads, releases and cancels at
    any await, then one of these holds:
    1. Its scope is live: no worker of it is stopped at the check, and each of its
       before-hooks was asked and reached its worker.
    2. No live scope was found, and the last known set has no before-hook.
    A hook that crashed or timed out counts as asked: that is the contract. -/
theorem noBlockPastClosedHook (c : Cfg) (new : c.old = false) (a : List Nat) (es : List Event)
    (l : Bool) (go : (run c (initial a) (es ++ [.enter])).phase = .running l)
    (not : ∀ l, (run c (initial a) es).phase ≠ .running l) :
    let s := run c (initial a) es
    (l = true ∧ ∃ g, s.cat = some g ∧ (∀ x ∈ s.exts g, works s g x = true) ∧
      ∀ x ∈ s.exts g, c.guards x = true → (⟨.before, x, g, true⟩ : Use) ∈ s.log) ∨
    (l = false ∧ ∀ x ∈ extsOf s, c.guards x = false) := by
  intro s
  have i : Inv c s := reachable c new a es
  have h : Asked c s := by
    have all : ∀ es (t : State), Inv c t → Asked c t → Asked c (run c t es) := by
      intro es
      induction es with
      | nil => exact fun _ _ h => h
      | cons e es ih =>
        intro t i h
        exact ih _ (stepInv new i e) (stepAsked i e h)
    exact all es _ (reachable c new a []) ⟨by simp [initial], by simp [initial]⟩
  rw [runAppend] at go
  change (step c s .enter).phase = .running l at go
  simp only [step] at go
  split at go
  · split at go
    · cases go
    · rename_i no
      cases go
      exact .inr ⟨rfl, by simpa using no⟩
  · rename_i n ph td
    split at go
    · rename_i r
      cases go
      have on : live s.phase = true := by simp [ph, live]
      obtain ⟨g, hc, _⟩ := i.holds on
      have w : ∀ x ∈ s.exts g, works s g x = true := by
        simpa [new, scopeRevoked, hc, revoked] using r
      refine .inl ⟨rfl, g, hc, w, fun x m k => ?_⟩
      rcases (h.2 n ph g hc).2 x m k with q | ⟨b, q⟩
      · rw [td] at q; cases q
      · cases b with
        | true => exact q
        | false => have := h.1 _ q rfl; rw [w x m] at this; cases this
    · split at go
      · unfold replace at go; split at go <;> cases go
      · cases go
  · exact absurd go (not l)

/- Traces. Extension 7 is a guard, 8 has an after-hook, 9 has an async after-hook.
   10 is a loose file. The root of the turn is folder 2 of project 1. -/

def me (old : Bool) : Cfg :=
  ⟨⟨1, some [1, 2], 0⟩, (· == 7), fun e => e == 8 || e == 9, (· == 9), (· == 10), old⟩
def trace (a : List Nat) (es : List Event) : State := run (me false) (initial a) es

def boot : List Event := [.turnStart, .load, .loadDone 1 [] true, .factsDone]
/-- A block takes a new scope. -/
def fresh : List Event := [.start, .load, .loadDone 1 [] true, .factsDone]

/-- The original behaviour. A reload stops the workers, the turn keeps its dead
    scope, and the guard 7 is asked in vain before each later block. -/
theorem oldOrphan :
    let s := run (me true) (initial [7]) (boot ++ [.reloadCatalog none, .start, .hook, .enter])
    let t := run (me true) s [.blockEnd, .leave, .start, .hook, .enter]
    s.phase = .running true ∧ s.log = [⟨.before, 7, 0, false⟩] ∧
      t.phase = .running true ∧ t.log = [⟨.before, 7, 0, false⟩] ∧ t.cat = some 0 := by decide

/-- Now the next block takes generation 1, also after a reload of project 1. -/
theorem newRecovers :
    let s := trace [7] (boot ++ [.reloadCatalog (some [1])] ++ fresh ++ [.hook, .enter])
    s.phase = .running true ∧ s.log = [⟨.before, 7, 1, true⟩] ∧ s.stopped 0 = true := by decide

/-- A reload inside a block: the block ends on generation 0, which then stops. -/
theorem reloadWaits :
    let s := trace [7, 8] (boot ++ [.start, .hook, .enter, .reloadCatalog none, .tool 7,
      .blockEnd, .afterHook])
    s.log = [⟨.after, 8, 0, true⟩, ⟨.tool, 7, 0, true⟩, ⟨.before, 7, 0, true⟩] ∧
      s.retired 0 = true ∧ s.stopped 0 = false ∧ (step (me false) s .leave).stopped 0 = true := by
  decide

/-- The async hook 9 keeps generation 0 until it ends. The next block has generation 1. -/
theorem asyncHookHolds :
    let s := trace [9] (boot ++ [.start, .enter, .blockEnd, .reloadCatalog none, .afterHook,
      .leave] ++ fresh)
    s.cat = some 1 ∧ s.stopped 0 = false ∧ (step (me false) s (.taskDone 0)).stopped 0 = true := by
  decide

/-- A reload before the hold. The hook 7 reaches nothing, and the next try asks it again. -/
theorem windowRetries :
    let s := trace [7] (boot ++ [.reloadCatalog none, .start, .load, .loadDone 1 [] true,
      .reloadCatalog none, .factsDone, .hook, .enter, .load, .loadDone 1 [] true, .factsDone,
      .hook, .enter])
    s.phase = .running true ∧ s.log = [⟨.before, 7, 2, true⟩, ⟨.before, 7, 1, false⟩] := by decide

/-- The same in each of the four tries refuses the block. -/
theorem busyRefuses :
    let again : List Event := [.load, .loadDone 1 [] true, .reloadCatalog none, .factsDone,
      .hook, .enter]
    let s := trace [7] (boot ++ [.reloadCatalog none, .start] ++ again ++ again ++ again)
    s.phase = .waiting (.before 3) ∧ (run (me false) s again).phase = .idle := by decide

/-- A reload during a load: the load starts again, so it does not have the revoked 8. -/
theorem loadStartsAgain :
    let s := trace [7, 8] [.turnStart, .load, .revoke 8, .reloadCatalog none, .loadDone 1 [] true,
      .factsDone]
    s.exts 0 = [7] ∧ s.retired 0 = false := by decide

/-- The load fails. The last known set has the guard 7, so the block does not run. -/
theorem failedLoadRefuses :
    (trace [7] (boot ++ [.reloadCatalog none, .start, .load, .loadDone 1 [] false,
      .enter])).phase = .idle := by decide

/-- The async hook 9 of block 1 still holds generation 0, and the reload completes.
    The load of block 2 fails, and no guard is known. Block 2 runs, but `stop` ended
    generation 0 first, and the hook 9 with it. The deleted file 10 reaches nothing. -/
theorem failedLoadStopsOld :
    let s := trace [9, 10] (boot ++ [.start, .enter, .blockEnd, .afterHook, .leave,
      .revoke 10, .reloadCatalog none, .stopUnapproved true, .start, .load, .loadDone 1 [] false])
    let t := run (me false) s [.enter, .tool 10]
    works s 0 10 = true ∧ works s 0 9 = true ∧ t.phase = .running false ∧
      held t 0 = true ∧ t.stopped 0 = true ∧ t.log = [⟨.tool, 10, 0, false⟩] := by decide

/-- Extension 8 loses its approval in a block. The reload stops it there. The
    after-hook 8 is gone with it, and the after-hook 9 runs in the new scope. -/
theorem unapprovedStops :
    let s := trace [8, 9] (boot ++ [.start, .enter, .tool 8, .revoke 8, .reloadCatalog none,
      .stopUnapproved true, .tool 8, .blockEnd, .load, .loadDone 1 [] true, .factsDone,
      .afterHook])
    s.log = [⟨.after, 9, 1, true⟩, ⟨.tool, 8, 0, false⟩, ⟨.tool, 8, 0, true⟩] ∧ s.todo = [] := by
  decide

/-- The window: the row is gone, and the approvals are not read yet. The revoked 8
    still works in the running block. -/
theorem gapBeforeApprovalRead :
    let s := trace [8] (boot ++ [.start, .enter, .revoke 8, .reloadCatalog none, .tool 8])
    s.log = [⟨.tool, 8, 0, true⟩] ∧ 8 ∉ s.approved ∧
      works (step (me false) s (.stopUnapproved true)) 0 8 = false := by decide

/-- A block that waits for its new scope has no hold yet. A command holds that scope,
    and a reload completes. The block then runs on the retired scope. -/
theorem gapRetiredBeforeHold :
    let s := trace [8] (boot ++ [.reloadCatalog none, .start, .load, .loadDone 1 [] true,
      .command 1, .reloadCatalog none, .stopUnapproved true, .factsDone, .enter, .tool 8])
    s.phase = .running true ∧ s.retired 1 = true ∧ s.log = [⟨.tool, 8, 1, true⟩] := by decide

/-- A release comes while the block loads. The second half of the release cannot
    stop the new scope, because the block holds it. -/
theorem gapReleaseDuringLoad :
    let s := trace [7] (boot ++ [.reloadCatalog none, .start, .load, .release 1,
      .loadDone 1 [] true, .factsDone, .reloadSession 1, .hook, .enter, .tool 7])
    s.phase = .running true ∧ s.released = true ∧ s.stopped 1 = false ∧
      s.log = [⟨.tool, 7, 1, true⟩, ⟨.before, 7, 1, true⟩] := by decide

/-- A tool is cancelled, and a reload comes before the new scope is held. The
    after-hook 8 reaches nothing. There is no other try. -/
theorem gapAfterHookLost :
    let s := trace [8] (boot ++ [.start, .enter, .cancelTool 0 8, .blockEnd, .load,
      .loadDone 1 [] true, .reloadCatalog none, .factsDone, .afterHook, .leave])
    s.phase = .idle ∧ s.log = [⟨.after, 8, 1, false⟩] := by decide

/-- The load fails, and no guard is known. The block runs, and its after-hook 8 is
    not asked. -/
theorem gapAfterHookSkipped :
    let s := trace [8] (boot ++ [.reloadCatalog none, .start, .load, .loadDone 1 [] false,
      .enter, .blockEnd])
    s.phase = .idle ∧ s.log = [] ∧ 8 ∈ s.approved := by decide

/-- The guard 7 is approved, and the load fails. The old set has no guard, so the
    block runs without it. -/
theorem gapNewGuardFailedLoad :
    let s := trace [8] (boot ++ [.install 7, .reloadCatalog none, .start, .load,
      .loadDone 1 [] false, .enter])
    s.phase = .running false ∧ 7 ∈ s.approved := by decide

/-- Only the guard fails to load. The block runs in a live scope without it. -/
theorem gapGuardFailsAlone :
    let s := trace [7, 8] (boot ++ [.reloadCatalog none, .start, .load, .loadDone 1 [7] true,
      .factsDone, .enter])
    s.phase = .running true ∧ s.exts 1 = [8] ∧ 7 ∈ s.approved := by decide

/-- The first load of the turn fails, and so does the next. No guard is known. -/
theorem gapStartFailsAgain :
    let s := trace [7] [.turnStart, .load, .loadDone 1 [] false, .start, .load,
      .loadDone 1 [] false, .enter]
    s.phase = .running false ∧ 7 ∈ s.approved := by decide

/-- A reload of project 3 does not cover the turn: the revoked 7 stays in use. -/
theorem gapOtherRoot :
    let s := trace [7] (boot ++ [.revoke 7, .reloadCatalog (some [3]), .start, .hook])
    s.log = [⟨.before, 7, 0, true⟩] ∧ 7 ∉ s.approved := by decide

end ExtensionReload

#print axioms ExtensionReload.oneGeneration
#print axioms ExtensionReload.afterHooksOnce
#print axioms ExtensionReload.endAsksHooks
#print axioms ExtensionReload.laterBlockIsNew
#print axioms ExtensionReload.laterCallsAreNew
#print axioms ExtensionReload.retiredStops
#print axioms ExtensionReload.noLeak
#print axioms ExtensionReload.heldRunsOn
#print axioms ExtensionReload.unapprovedNeverRuns
#print axioms ExtensionReload.noBlockPastClosedHook
#print axioms ExtensionReload.oldOrphan
#print axioms ExtensionReload.newRecovers
#print axioms ExtensionReload.reloadWaits
#print axioms ExtensionReload.asyncHookHolds
#print axioms ExtensionReload.windowRetries
#print axioms ExtensionReload.busyRefuses
#print axioms ExtensionReload.loadStartsAgain
#print axioms ExtensionReload.failedLoadRefuses
#print axioms ExtensionReload.failedLoadStopsOld
#print axioms ExtensionReload.unapprovedStops
#print axioms ExtensionReload.gapBeforeApprovalRead
#print axioms ExtensionReload.gapRetiredBeforeHold
#print axioms ExtensionReload.gapReleaseDuringLoad
#print axioms ExtensionReload.gapAfterHookLost
#print axioms ExtensionReload.gapAfterHookSkipped
#print axioms ExtensionReload.gapNewGuardFailedLoad
#print axioms ExtensionReload.gapGuardFailsAlone
#print axioms ExtensionReload.gapStartFailsAgain
#print axioms ExtensionReload.gapOtherRoot
