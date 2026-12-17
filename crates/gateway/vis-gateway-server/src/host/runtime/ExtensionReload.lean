/- Lean 4.24.0, no dependencies. Run `lean ExtensionReload.lean`.
   Model of how one turn uses extension scopes: extension_scope.rs (Scopes,
   ScopeRow, reload, release, reap, extension_scope), runtime.rs (TurnScope,
   renew_scope, admit, evaluate) and relay.rs (is_revoked). One event is the code
   between two awaits. Any other event can come between. An event that its lock
   or phase forbids does nothing: that task still waits.

   Assumed, not proved:
   - Rust does these transitions: the executor is local, `rows` has one writer at
     a time, and the tokio locks exclude.
   - A closed scope runs no extension code (`used`). In installed.rs a worker
     restart that is in flight can still start and bind before it sees `closed`.
   - A load reads all approvals at one instant.
   Not modelled: time, OS scheduling, fairness, lock queues, the session worker
   and its tool bindings, hook replies, provider leases. An extension has at most
   one before-hook and one after-hook here, and Rust runs them in order.
   The runtime of the turn supports extensions. `released` also stands for a host
   that is gone. Rust checks it before it waits for the load locks; here that is
   one step.
   This is a safety proof plus a bounded schedule, not a liveness proof.
   The theorems named `gap...` are traces that break a stronger claim. -/
import Std

namespace ExtensionReload

/-- The part of `Key` after the session. `rest` is the runtime and the sources. -/
structure Sub where
  root : Option Nat
  rest : Nat
  deriving DecidableEq

/-- `ScopeRow`. `live` is `workers.is_active()`. Session 0 is the host scope "". -/
structure Row where
  id : Nat
  sid : Nat
  sub : Sub
  exts : List Nat
  live : Bool
  deriving DecidableEq

/-- Why the turn loads: `tool`, or `renew_scope` in try `n` before or after a block. -/
inductive Purpose where
  | start | before (n : Nat) | after (n : Nat)
  deriving DecidableEq

/-- A load between `discard` and `keep`. It holds the gate of its session and a
    read of `reload_barrier`. `turn` is set when the turn awaits it. `dead` says
    that a reload stopped the workers that it started. -/
structure Load where
  sid : Nat
  sub : Sub
  turn : Option Purpose
  snap : List Nat
  dead : Bool
  deriving DecidableEq

inductive Phase where
  | off
  | load (p : Purpose)
  /-- The load returned. The renew awaits `context_facts` and `bindings`. -/
  | facts (p : Purpose) (g : Nat) (exts : List Nat)
  | idle
  /-- `renew_scope` returned `live` in try `n`. Before-hooks run from here. -/
  | ready (live : Bool) (n : Nat)
  /-- The block was admitted. `hook` says that `admit` kept a payload. -/
  | running (hook : Bool)
  /-- The renew of try `n` after the block returned true. After-hooks run from here. -/
  | readyAfter (n : Nat)
  deriving DecidableEq

structure State where
  approved : List Nat
  rows : List Row
  /-- `Catalog::is_closed`: the row was dropped, or a worker was revoked. -/
  closed : Nat → Bool
  next : Nat
  loads : List Load
  phase : Phase
  /-- `TurnScope.catalog` and `TurnScope.extensions`. In a turn, no catalog means
      that the first load failed (`TurnScope.missing`). -/
  cat : Option Nat
  exts : List Nat
  /-- `Lease::released` of the turn. -/
  released : Bool
  /-- Scopes that another caller holds now (`Rc::strong_count`). -/
  pins : List Nat
  /-- The hooks that this try did not dispatch yet. -/
  todo : List Nat
  /-- A record for the proof: each one that it dispatched, and if its scope was open. -/
  asked : List (Nat × Bool)
  /-- `done` of `after_op`: the after-hooks of this block that do not run again. -/
  done : List Nat

/-- The turn. Its session, root, runtime and sources stay fixed until it ends.
    `guards` have a before-hook for blocks, `afters` an after-hook.
    `asyncs` are the after-hooks that run in the background. -/
structure Cfg where
  sid : Nat
  sub : Sub
  renews : Bool
  real : sid ≠ 0
  guards : Nat → Bool
  afters : Nat → Bool
  asyncs : Nat → Bool

inductive Event where
  | turnStart | start
  /-- The next hook ran and did not block. A hook that crashes, times out or is
      stopped counts too: `before_op` then goes on. That is the contract. -/
  | hook
  /-- All before-hooks are done: the check of `is_scope_closed` after them. -/
  | enter
  /-- A hook blocks, or the session worker does not start. -/
  | refuse
  | blockEnd
  /-- The next after-hook is dispatched, if the scope is open. `ok` says that it will reply: no crash,
      no timeout and no reload before its end. -/
  | after (ok : Bool)
  /-- `after_op` returned: no hook is left, or the scope is closed. Then comes
      the check of `is_scope_closed`. -/
  | leave
  | turnEnd
  | cancel
  | factsDone
  /-- The load of this session reads the approvals. -/
  | review (sid : Nat)
  /-- `bad` are the extensions that failed alone. `ok = false` fails the
      load, also when an extension directory cannot be read. -/
  | loadDone (sid : Nat) (bad : List Nat) (ok : Bool)
  /-- Another caller of `extension_scope`: a reload, a command list, a view. -/
  | envLoad (sid : Nat) (sub : Sub)
  /-- `release_worker_views` and `reload_worker_views`: the first half of a
      reload revokes the workers and takes no lock. -/
  | stopSession (sid : Nat)
  | stopCatalog (root : Option Nat)
  /-- The second half drops the rows under the lock. -/
  | reloadSession (sid : Nat)
  | reloadCatalog (root : Option Nat)
  | reap (victims : List Nat)
  | crash (g : Nat)
  | restart (g : Nat)
  /-- A cancelled extension tool revokes its worker (`RunningTool::drop`). -/
  | stopTool (g : Nat)
  /-- The session closed or moved. -/
  | release
  /-- A manual block of the same session takes a newer lease. -/
  | checkout
  | pin (held : List Nat)
  | revoke (e : Nat)
  | install (e : Nat)

/-- Two scopes that no load leaves together: the same key, or one real session
    with other sources or another runtime. -/
def clash (sid : Nat) (sub : Sub) (r : Row) : Bool :=
  r.sid == sid && (r.sub == sub || (sid != 0 && r.sub.rest != sub.rest))

/-- A reference count above one. -/
def holds (s : State) (g : Nat) : Bool :=
  s.cat == some g || (match s.phase with | .facts _ h _ => h == g | _ => false)

/-- The rows that a load of this key discards. A held scope of another root stays. -/
def discards (s : State) (sid : Nat) (sub : Sub) (r : Row) : Bool :=
  clash sid sub r ||
    (r.sid == sid && sid != 0 && !(holds s r.id || s.pins.contains r.id))

/-- Drop rows. `Drop for ScopeRow` sets `closed` and aborts the workers. -/
def drop (s : State) (p : Row → Bool) : State :=
  { s with
    rows := s.rows.filter (fun r => !p r)
    closed := fun g => s.closed g || s.rows.any (fun r => r.id == g && p r) }

/-- Revoke the workers of rows that stay in the table. A scope without workers
    has nothing to revoke. -/
def stop (s : State) (p : Row → Bool) (q : Load → Bool) : State :=
  let p := fun r : Row => !r.exts.isEmpty && p r
  { s with
    rows := s.rows.map (fun r => if p r then { r with live := false } else r)
    closed := fun g => s.closed g || s.rows.any (fun r => r.id == g && p r)
    loads := s.loads.map (fun l => if q l then { l with dead := true } else l) }

def locked (s : State) (sid : Nat) : Bool := s.loads.any (fun l => l.sid == sid)

/-- `extension_scope` after it has its locks, up to its first await. -/
def beginLoad (s : State) (sid : Nat) (sub : Sub) (turn : Option Purpose) : State :=
  match s.rows.find? (fun r => r.sid == sid && r.sub == sub && r.live) with
  | some r => match turn with
    | some p => { s with phase := .facts p r.id r.exts }
    | none => s
  | none =>
    let d := drop s (discards s sid sub)
    { d with
      loads := ⟨sid, sub, turn, s.approved, false⟩ :: s.loads
      phase := match turn with | some p => .load p | none => s.phase }

/-- The phase after a renew that returned true. -/
def settled : Purpose → Phase
  | .start => .idle
  | .before n => .ready true n
  | .after n => .readyAfter n

/-- The phase after a renew that returned false. After a block it runs no hook. -/
def lost : Purpose → Phase
  | .before n => .ready false n
  | _ => .idle

/-- `is_scope_closed`. A missing catalog counts as closed, so the turn loads again. -/
def heldClosed (s : State) : Bool :=
  match s.cat with
  | some g => s.closed g
  | none => true

/-- The renew returned. The next hooks are those of the scope that is now held. -/
def arm (c : Cfg) (s : State) (p : Purpose) : State :=
  { s with
    phase := settled p
    todo := match p with
      | .after _ => s.exts.filter c.afters
      | _ => s.exts.filter c.guards
    asked := []
    done := match p with
      | .after _ => s.done
      | _ => [] }

def renew (c : Cfg) (s : State) (p : Purpose) : State :=
  if c.renews && heldClosed s then
    if s.released then { s with phase := lost p }
    else if locked s c.sid then s
    else beginLoad s c.sid c.sub (some p)
  else arm c s p

def admittedSet (l : Load) (bad : List Nat) : List Nat := l.snap.filter (fun e => !bad.contains e)

/-- The scope is closed from the start when a reload stopped its workers. -/
def stillborn (l : Load) (bad : List Nat) : Bool := l.dead && !(admittedSet l bad).isEmpty

def pushRow (s : State) (l : Load) (bad : List Nat) : State :=
  { s with
    rows := ⟨s.next, l.sid, l.sub, admittedSet l bad, !stillborn l bad⟩ :: s.rows
    closed := fun g => s.closed g || (g == s.next && stillborn l bad)
    next := s.next + 1 }

def finishLoad (s : State) (l : Load) (bad : List Nat) (ok : Bool) : State :=
  let s := { s with loads := s.loads.filter (fun x => x.sid != l.sid) }
  if ok then
    let s := pushRow s l bad
    match l.turn with
    | some p => { s with phase := .facts p (s.next - 1) (admittedSet l bad) }
    | none => s
  else match l.turn with
    | some p => { s with phase := lost p }
    | none => s

def setLive (s : State) (g : Nat) (live : Bool) : State :=
  { s with rows := s.rows.map (fun r => if r.id = g then { r with live := live } else r) }

/-- A cancel before `tool` returned leaves no turn. -/
def starting : Phase → Bool
  | .off | .load .start | .facts .start _ _ => true
  | _ => false

/-- `RENEW_LIMIT`. -/
def limit : Nat := 4

/-- The end of one try of `admit`, after its before-hooks. -/
def admit (c : Cfg) (s : State) (live : Bool) (n : Nat) : State :=
  let hook := s.exts.any (fun e => c.guards e || c.afters e)
  if !c.renews then { s with phase := .running hook }
  else if !live then
    if s.exts.any c.guards then { s with phase := .idle } else { s with phase := .running false }
  else if !heldClosed s then { s with phase := .running hook }
  else if n + 1 < limit then renew c s (.before (n + 1))
  else { s with phase := .idle }

def isDone (s : State) (e : Nat) : Bool := s.done.contains e

/-- The end of one try after the block. -/
def leaveTry (c : Cfg) (s : State) (n : Nat) : State :=
  if !c.renews || !heldClosed s then { s with phase := .idle }
  else if n + 1 < limit then renew c s (.after (n + 1))
  else { s with phase := .idle }

def step (c : Cfg) (s : State) : Event → State
  | .turnStart => if s.phase = .off ∧ locked s c.sid = false then
      beginLoad { s with cat := none, exts := [], released := false } c.sid c.sub (some .start) else s
  | .start => if s.phase = .idle then renew c s (.before 0) else s
  | .hook => match s.phase, s.todo with
    | .ready true _, e :: rest =>
      { s with todo := rest, asked := (e, !heldClosed s) :: s.asked }
    | _, _ => s
  | .enter => match s.phase with
    | .ready live n => if live && !s.todo.isEmpty then s else admit c s live n
    | _ => s
  | .refuse => match s.phase with
    | .ready _ _ => { s with phase := .idle }
    | _ => s
  | .blockEnd => match s.phase with
    | .running true => renew c { s with done := [] } (.after 0)
    | .running false => { s with phase := .idle }
    | _ => s
  | .after ok => match s.phase, s.todo with
    | .readyAfter _, e :: rest =>
      if isDone s e then { s with todo := rest }
      else if heldClosed s then s
      else { s with
        todo := rest
        asked := (e, true) :: s.asked
        done := if c.asyncs e || ok then e :: s.done else s.done }
    | _, _ => s
  | .leave => match s.phase with
    | .readyAfter n => if s.todo.isEmpty || heldClosed s then leaveTry c s n else s
    | _ => s
  | .turnEnd => if s.phase = .idle then { s with phase := .off, cat := none, exts := [] } else s
  | .cancel =>
    let s := { s with loads := s.loads.filter (fun l => l.turn.isNone) }
    if starting s.phase then { s with phase := .off, cat := none, exts := [] }
    else { s with phase := .idle }
  | .factsDone => match s.phase with
    | .facts p g x => arm c { s with cat := some g, exts := x } p
    | _ => s
  | .review sid => { s with
      loads := s.loads.map (fun l => if l.sid = sid then { l with snap := s.approved } else l) }
  | .loadDone sid bad ok => match s.loads.find? (fun l => l.sid == sid) with
    | some l => finishLoad s l bad ok
    | none => s
  | .envLoad sid sub => if locked s sid then s else beginLoad s sid sub none
  | .stopSession sid => stop s (fun r => r.sid != 0 && r.sid == sid) (fun l => l.sid != 0 && l.sid == sid)
  | .stopCatalog root => stop s (fun r => r.sid != 0 && (root.isNone || r.sub.root == root))
      (fun l => l.sid != 0 && (root.isNone || l.sub.root == root))
  | .reloadSession sid => if locked s sid then s else drop s (fun r => r.sid == sid)
  | .reloadCatalog root => if s.loads.isEmpty then
      drop s (fun r => root.isNone || r.sub.root == root) else s
  | .reap victims => if s.loads.isEmpty then
      drop s (fun r => victims.contains r.id && !(holds s r.id || s.pins.contains r.id) &&
        !(r.sid == 0 && r.sub.root.isNone)) else s
  | .crash g => setLive s g false
  | .restart g => if s.closed g then s else setLive s g true
  | .stopTool g => stop s (fun r => r.id == g) (fun _ => false)
  | .release => { s with released := true }
  | .checkout => s
  | .pin held => { s with pins := held }
  | .revoke e => { s with approved := s.approved.filter (· != e) }
  | .install e => { s with approved := e :: s.approved }

def run (c : Cfg) (s : State) (es : List Event) : State := es.foldl (step c) s

def initial (approved : List Nat) : State :=
  ⟨approved, [], fun _ => false, 0, [], .off, none, [], false, [], [], [], []⟩

/-- The extensions that a hook or a tool of the held scope can reach. -/
def used (s : State) : List Nat := if heldClosed s then [] else s.exts

/-- A hook is dispatched only in these phases. -/
def dispatching (s : State) : Prop := (∃ n, s.phase = .ready true n) ∨ ∃ n, s.phase = .readyAfter n

/-- `g` with the set `x` is a kept scope of the key of the turn. -/
def Current (c : Cfg) (s : State) (g : Nat) (x : List Nat) : Prop :=
  ∃ r ∈ s.rows, r.id = g ∧ r.sid = c.sid ∧ r.sub = c.sub ∧ r.exts = x

/- Invariants. -/

structure Table (s : State) : Prop where
  low : ∀ r ∈ s.rows, r.id < s.next
  live : ∀ r ∈ s.rows, r.live = true → s.closed r.id = false
  past : ∀ g, s.closed g = true → g < s.next
  kept : ∀ g, g < s.next → s.closed g = true ∨ ∃ r ∈ s.rows, r.id = g
  ids : s.rows.Pairwise (fun a b => a.id ≠ b.id)
  one : s.rows.Pairwise (fun a b => clash a.sid a.sub b = false)
  gate : s.loads.Pairwise (fun a b => a.sid ≠ b.sid)
  clear : ∀ l ∈ s.loads, ∀ r ∈ s.rows, clash l.sid l.sub r = false

structure Turn (c : Cfg) (s : State) : Prop where
  mine : ∀ l ∈ s.loads, ∀ p, l.turn = some p → l.sid = c.sid ∧ l.sub = c.sub ∧ s.phase = .load p
  held : ∀ g, s.cat = some g → s.closed g = true ∨ Current c s g s.exts
  took : ∀ p g x, s.phase = .facts p g x → s.closed g = true ∨ Current c s g x
  bare : s.cat = none → s.exts = []
  rest : s.phase = .off → s.cat = none

def Inv (c : Cfg) (s : State) : Prop := Table s ∧ Turn c s

theorem unique {α : Type} {R : α → α → Prop} {l : List α} (h : l.Pairwise R)
    {a b : α} (ha : a ∈ l) (hb : b ∈ l) : a = b ∨ R a b ∨ R b a := by
  induction l with
  | nil => cases ha
  | cons x xs ih =>
    rw [List.pairwise_cons] at h
    rcases List.mem_cons.mp ha with rfl | ha' <;> rcases List.mem_cons.mp hb with rfl | hb'
    · exact .inl rfl
    · exact .inr (.inl (h.1 _ hb'))
    · exact .inr (.inr (h.1 _ ha'))
    · exact ih h.2 ha' hb'

theorem sameRow {s : State} (t : Table s) {a b : Row} (ha : a ∈ s.rows) (hb : b ∈ s.rows)
    (h : a.id = b.id) : a = b := by
  rcases unique t.ids ha hb with e | e | e
  · exact e
  · exact absurd h e
  · exact absurd h.symm e

theorem dropClosed (s : State) (p : Row → Bool) (g : Nat) :
    (drop s p).closed g = true ↔ s.closed g = true ∨ ∃ r ∈ s.rows, r.id = g ∧ p r = true := by
  simp [drop]

theorem dropMem (s : State) (p : Row → Bool) (r : Row) :
    r ∈ (drop s p).rows ↔ r ∈ s.rows ∧ p r = false := by
  simp [drop]

theorem dropTable {s : State} (t : Table s) (p : Row → Bool) : Table (drop s p) where
  low r h := t.low r ((dropMem s p r).mp h).1
  live r h a := by
    rw [dropMem] at h
    rw [← Bool.not_eq_true, dropClosed]
    rintro (c | ⟨q, hq, e, hp⟩)
    · simp [t.live r h.1 a] at c
    · rw [sameRow t hq h.1 e, h.2] at hp; cases hp
  past g h := by
    rcases (dropClosed s p g).mp h with c | ⟨r, hr, rfl, _⟩
    · exact t.past g c
    · exact t.low r hr
  kept g h := by
    rcases t.kept g h with c | ⟨r, hr, e⟩
    · exact .inl ((dropClosed s p g).mpr (.inl c))
    · cases hp : p r with
      | true => exact .inl ((dropClosed s p g).mpr (.inr ⟨r, hr, e, hp⟩))
      | false => exact .inr ⟨r, (dropMem s p r).mpr ⟨hr, hp⟩, e⟩
  ids := t.ids.filter _
  one := t.one.filter _
  gate := t.gate
  clear l hl r hr := t.clear l hl r ((dropMem s p r).mp hr).1

/-- A dropped scope is closed; a kept one is unchanged. -/
theorem dropCurrent {c : Cfg} {s : State} (p : Row → Bool) {g : Nat} {x : List Nat}
    (h : s.closed g = true ∨ Current c s g x) :
    (drop s p).closed g = true ∨ Current c (drop s p) g x := by
  rcases h with h | ⟨r, hr, e, rest⟩
  · exact .inl ((dropClosed s p g).mpr (.inl h))
  · cases hp : p r with
    | true => exact .inl ((dropClosed s p g).mpr (.inr ⟨r, hr, e, hp⟩))
    | false => exact .inr ⟨r, (dropMem s p r).mpr ⟨hr, hp⟩, e, rest⟩

theorem dropTurn {c : Cfg} {s : State} (t : Turn c s) (p : Row → Bool) : Turn c (drop s p) :=
  ⟨t.mine, fun g h => dropCurrent p (t.held g h), fun q g x h => dropCurrent p (t.took q g x h),
    t.bare, t.rest⟩

/-- Change `live` of some rows, and keep the rest of each row. -/
def mark (s : State) (f : Row → Bool) : List Row := s.rows.map (fun r => { r with live := f r })

theorem markCurrent {c : Cfg} {s t : State} {f : Row → Bool} (h : t.rows = mark s f) {g : Nat}
    {x : List Nat} (k : Current c s g x) : Current c t g x := by
  obtain ⟨r, hr, k⟩ := k
  exact ⟨{ r with live := f r }, by rw [h]; exact List.mem_map.mpr ⟨r, hr, rfl⟩, k⟩

theorem markInv {c : Cfg} {s : State} (i : Inv c s) (f : Row → Bool) (shut : Nat → Bool)
    (grow : ∀ g, s.closed g = true → shut g = true)
    (some : ∀ g, shut g = true → g < s.next)
    (off : ∀ r ∈ s.rows, f r = true → shut r.id = false)
    (loads : List Load) (back : ∀ q ∈ loads, ∃ l ∈ s.loads,
      q.sid = l.sid ∧ q.sub = l.sub ∧ q.turn = l.turn)
    (gate : loads.Pairwise (fun a b => a.sid ≠ b.sid)) :
    Inv c { s with rows := mark s f, closed := shut, loads := loads } := by
  obtain ⟨t, u⟩ := i
  have cur : ∀ {g : Nat} {x : List Nat}, (s.closed g = true ∨ Current c s g x) →
      shut g = true ∨
        Current c { s with rows := mark s f, closed := shut, loads := loads } g x :=
    fun h => h.imp (grow _) (markCurrent rfl)
  have from' : ∀ q ∈ mark s f, ∃ r ∈ s.rows, q = { r with live := f r } := by
    intro q hq; obtain ⟨r, hr, rfl⟩ := List.mem_map.mp hq; exact ⟨r, hr, rfl⟩
  refine ⟨⟨?_, ?_, some, ?_, ?_, ?_, gate, ?_⟩, ?_, fun g h => cur (u.held g h),
    fun p g x h => cur (u.took p g x h), u.bare, u.rest⟩
  · intro q hq; obtain ⟨r, hr, rfl⟩ := from' q hq; exact t.low r hr
  · intro q hq a; obtain ⟨r, hr, rfl⟩ := from' q hq; exact off r hr a
  · intro g h
    rcases t.kept g h with k | ⟨r, hr, e⟩
    · exact .inl (grow g k)
    · exact .inr ⟨_, List.mem_map.mpr ⟨r, hr, rfl⟩, e⟩
  · exact List.pairwise_map.mpr t.ids
  · exact List.pairwise_map.mpr t.one
  · intro q hq r' hr'
    obtain ⟨l, hl, e1, e2, _⟩ := back q hq
    obtain ⟨r, hr, rfl⟩ := from' r' hr'
    rw [e1, e2]; exact t.clear l hl r hr
  · intro q hq p hp
    obtain ⟨l, hl, e1, e2, e3⟩ := back q hq
    rw [e1, e2]; exact u.mine l hl p (e3 ▸ hp)

theorem setLiveMark (s : State) (g : Nat) (b : Bool) :
    setLive s g b = { s with rows := mark s (fun r => if r.id = g then b else r.live) } := by
  unfold setLive mark
  congr 1
  refine List.map_congr_left (fun r _ => ?_)
  dsimp only
  split <;> rfl

theorem stopMark (s : State) (p : Row → Bool) (q : Load → Bool) :
    (stop s p q).rows = mark s (fun r => if !r.exts.isEmpty && p r then false else r.live) := by
  unfold stop mark
  refine List.map_congr_left (fun r _ => ?_)
  dsimp only
  split <;> rfl

theorem stopClosed (s : State) (p : Row → Bool) (q : Load → Bool) (g : Nat) :
    (stop s p q).closed g = true ↔
      s.closed g = true ∨ ∃ r ∈ s.rows, r.id = g ∧ (!r.exts.isEmpty && p r) = true := by
  simp only [stop, Bool.or_eq_true, List.any_eq_true, Bool.and_eq_true, beq_iff_eq]

theorem stopInv {c : Cfg} {s : State} (i : Inv c s) (p : Row → Bool) (q : Load → Bool) :
    Inv c (stop s p q) := by
  have t := i.1
  have k := markInv i (fun r => if !r.exts.isEmpty && p r then false else r.live)
    (stop s p q).closed (fun g h => (stopClosed s p q g).mpr (.inl h)) ?_ ?_
    (stop s p q).loads ?_ ?_
  · rw [← stopMark s p q] at k; exact k
  · intro g h
    rcases (stopClosed s p q g).mp h with h | ⟨r, hr, rfl, _⟩
    · exact t.past g h
    · exact t.low r hr
  · intro r hr a
    dsimp only at a
    split at a
    · cases a
    · rename_i n
      rw [← Bool.not_eq_true, stopClosed]
      rintro (h | ⟨x, hx, e, hp⟩)
      · simp [t.live r hr a] at h
      · rw [sameRow t hx hr e] at hp; exact n hp
  · intro x hx
    obtain ⟨l, hl, rfl⟩ := List.mem_map.mp hx
    refine ⟨l, hl, ?_⟩
    split <;> simp
  · refine List.pairwise_map.mpr (t.gate.imp ?_)
    intro a b h
    split <;> split <;> exact h

theorem unlocked {s : State} {sid : Nat} (h : locked s sid = false) :
    ∀ l ∈ s.loads, l.sid ≠ sid := by
  simpa [locked] using h

theorem beginInv {c : Cfg} {s : State} (i : Inv c s) (sid : Nat) (sub : Sub)
    (turn : Option Purpose) (free : locked s sid = false)
    (own : ∀ p, turn = some p → sid = c.sid ∧ sub = c.sub ∧ (∀ q, s.phase ≠ .load q)) :
    Inv c (beginLoad s sid sub turn) := by
  obtain ⟨t, u⟩ := i
  unfold beginLoad
  split
  · rename_i r hr
    have mem := List.mem_of_find?_eq_some hr
    have key := List.find?_some hr
    simp only [Bool.and_eq_true, beq_iff_eq] at key
    cases turn with
    | none => exact ⟨t, u⟩
    | some p =>
      obtain ⟨a, b, idle⟩ := own p rfl
      refine ⟨⟨t.low, t.live, t.past, t.kept, t.ids, t.one, t.gate, t.clear⟩, ?_, u.held, ?_,
        u.bare, by simp⟩
      · intro l hl q hq
        exact absurd (u.mine l hl q hq).2.2 (idle q)
      · intro q g x h
        cases h
        exact .inr ⟨r, mem, rfl, key.1.1.trans a, key.1.2.trans b, rfl⟩
  · have dt := dropTable t (discards s sid sub)
    have du := dropTurn u (discards s sid sub)
    refine ⟨⟨dt.low, dt.live, dt.past, dt.kept, dt.ids, dt.one, ?_, ?_⟩, ?_, du.held, ?_,
      du.bare, ?_⟩
    · exact List.pairwise_cons.mpr ⟨fun l hl e => unlocked free l hl e.symm, t.gate⟩
    · intro l hl r hr
      rcases List.mem_cons.mp hl with rfl | hl
      · have := ((dropMem s _ r).mp hr).2
        simp only [discards, Bool.or_eq_false_iff] at this
        exact this.1
      · exact dt.clear l hl r hr
    · intro l hl q hq
      rcases List.mem_cons.mp hl with rfl | hm
      · cases hq
        obtain ⟨a, b, _⟩ := own q rfl
        exact ⟨a, b, rfl⟩
      · cases turn with
        | none => exact du.mine l hm q hq
        | some p => exact absurd (u.mine l hm q hq).2.2 ((own p rfl).2.2 q)
    · intro q g x h
      cases turn with
      | none => exact du.took q g x h
      | some p => cases h
    · intro h
      cases turn with
      | none => exact du.rest h
      | some p => cases h

/-- Change only the phase, to one that awaits nothing. -/
theorem phaseInv {c : Cfg} {s : State} (i : Inv c s) (f : Phase)
    (old : ∀ q, s.phase ≠ .load q) (new : ∀ p g x, f ≠ .facts p g x) (on : f ≠ .off)
    (todo : List Nat) (asked : List (Nat × Bool)) (done : List Nat) :
    Inv c { s with phase := f, todo := todo, asked := asked, done := done } :=
  ⟨⟨i.1.low, i.1.live, i.1.past, i.1.kept, i.1.ids, i.1.one, i.1.gate, i.1.clear⟩,
    fun l hl q hq => absurd (i.2.mine l hl q hq).2.2 (old q),
    i.2.held, fun p g x h => absurd h (new p g x), i.2.bare, fun h => absurd h on⟩

theorem settledQuiet (p q : Purpose) (g : Nat) (x : List Nat) : settled p ≠ .facts q g x := by
  cases p <;> simp [settled]
theorem settledOn (p : Purpose) : settled p ≠ .off := by cases p <;> simp [settled]
theorem lostQuiet (p q : Purpose) (g : Nat) (x : List Nat) : lost p ≠ .facts q g x := by
  cases p <;> simp [lost]
theorem lostOn (p : Purpose) : lost p ≠ .off := by cases p <;> simp [lost]

theorem doneInv {c : Cfg} {s : State} (i : Inv c s) (d : List Nat) :
    Inv c { s with done := d } :=
  ⟨⟨i.1.low, i.1.live, i.1.past, i.1.kept, i.1.ids, i.1.one, i.1.gate, i.1.clear⟩,
    i.2.mine, i.2.held, i.2.took, i.2.bare, i.2.rest⟩

theorem renewInv {c : Cfg} {s : State} (i : Inv c s) (p : Purpose)
    (old : ∀ q, s.phase ≠ .load q) : Inv c (renew c s p) := by
  unfold renew
  split
  · split
    · exact phaseInv i _ old (lostQuiet p) (lostOn p) _ _ _
    · split
      · exact i
      · rename_i free
        exact beginInv i _ _ _ (by simpa using free) (fun q _ => ⟨rfl, rfl, old⟩)
  · exact phaseInv i _ old (settledQuiet p) (settledOn p) _ _ _

theorem admitInv {c : Cfg} {s : State} (i : Inv c s) (live : Bool) (n : Nat)
    (old : ∀ q, s.phase ≠ .load q) : Inv c (admit c s live n) := by
  unfold admit
  dsimp only
  repeat' split
  all_goals first
    | exact renewInv i _ old
    | exact phaseInv i _ old (by simp) (by simp) _ _ _

theorem leaveInv {c : Cfg} {s : State} (i : Inv c s) (n : Nat)
    (old : ∀ q, s.phase ≠ .load q) : Inv c (leaveTry c s n) := by
  unfold leaveTry
  repeat' split
  all_goals first
    | exact renewInv i _ old
    | exact phaseInv i _ old (by simp) (by simp) _ _ _

theorem freshId {s : State} (t : Table s) : s.closed s.next = false := by
  cases h : s.closed s.next with
  | false => rfl
  | true => exact absurd (t.past _ h) (Nat.lt_irrefl _)

theorem finishInv {c : Cfg} {s : State} (i : Inv c s) (l : Load) (hl : l ∈ s.loads)
    (bad : List Nat) (ok : Bool) : Inv c (finishLoad s l bad ok) := by
  obtain ⟨t, u⟩ := i
  have rest : ∀ x ∈ s.loads.filter (fun x => x.sid != l.sid), x ∈ s.loads ∧ x.sid ≠ l.sid := by
    intro x hx; simpa using hx
  -- A second load of the turn would have the same session gate.
  have alone : ∀ p, l.turn = some p →
      ∀ x ∈ s.loads.filter (fun x => x.sid != l.sid), ∀ q, x.turn ≠ some q := by
    intro p hp x hx q hq
    exact (rest x hx).2 ((u.mine x (rest x hx).1 q hq).1.trans (u.mine l hl p hp).1.symm)
  have table : Table { s with loads := s.loads.filter (fun x => x.sid != l.sid) } :=
    ⟨t.low, t.live, t.past, t.kept, t.ids, t.one, t.gate.filter _,
      fun x hx r hr => t.clear x (rest x hx).1 r hr⟩
  unfold finishLoad
  cases ok with
  | false =>
    simp only [Bool.false_eq_true, if_false]
    split
    · rename_i p hp
      exact ⟨⟨table.low, table.live, table.past, table.kept, table.ids, table.one, table.gate,
        table.clear⟩, fun x hx q hq => absurd hq (alone _ hp x hx q), u.held,
        fun q g x h => absurd h (lostQuiet _ q g x), u.bare, fun h => absurd h (lostOn _)⟩
    · exact ⟨table, fun x hx q hq => u.mine x (rest x hx).1 q hq, u.held, u.took, u.bare, u.rest⟩
  | true =>
    simp only [if_true]
    have shut : ∀ g, (pushRow { s with loads := s.loads.filter (fun x => x.sid != l.sid) } l
        bad).closed g = true ↔ s.closed g = true ∨ (g = s.next ∧ stillborn l bad = true) := by
      intro g; simp [pushRow]
    have pushed : Table (pushRow { s with loads := s.loads.filter (fun x => x.sid != l.sid) } l bad) := by
      refine ⟨?_, ?_, ?_, ?_, ?_, ?_, table.gate, ?_⟩
      · intro r hr
        rcases List.mem_cons.mp hr with rfl | hr
        · exact Nat.lt_succ_self _
        · exact Nat.lt_succ_of_lt (t.low r hr)
      · intro r hr a
        rw [← Bool.not_eq_true, shut]
        rcases List.mem_cons.mp hr with rfl | hr
        · rintro (h | ⟨_, h⟩)
          · simp [freshId t] at h
          · simp [h] at a
        · rintro (h | ⟨h, _⟩)
          · simp [t.live r hr a] at h
          · exact Nat.lt_irrefl _ (h ▸ t.low r hr)
      · intro g h
        rcases (shut g).mp h with h | ⟨rfl, _⟩
        · exact Nat.lt_succ_of_lt (t.past g h)
        · exact Nat.lt_succ_self _
      · intro g hg
        rcases Nat.lt_succ_iff_lt_or_eq.mp hg with h | h
        · rcases t.kept g h with h | ⟨r, hr, e⟩
          · exact .inl ((shut g).mpr (.inl h))
          · exact .inr ⟨r, List.mem_cons_of_mem _ hr, e⟩
        · exact .inr ⟨_, List.mem_cons_self, h.symm⟩
      · exact List.pairwise_cons.mpr
          ⟨fun r hr e => Nat.lt_irrefl _ (e ▸ t.low r hr), t.ids⟩
      · exact List.pairwise_cons.mpr ⟨fun r hr => t.clear l hl r hr, t.one⟩
      · intro x hx r hr
        rcases List.mem_cons.mp hr with rfl | hr
        · have := (rest x hx).2
          simp [clash, Ne.symm this]
        · exact t.clear x (rest x hx).1 r hr
    have grow : ∀ {g : Nat} {x : List Nat}, (s.closed g = true ∨ Current c s g x) →
        (pushRow { s with loads := s.loads.filter (fun x => x.sid != l.sid) } l bad).closed g = true ∨
          Current c (pushRow { s with loads := s.loads.filter (fun x => x.sid != l.sid) } l bad) g x := by
      rintro g x (h | ⟨r, hr, k⟩)
      · exact .inl ((shut g).mpr (.inl h))
      · exact .inr ⟨r, List.mem_cons_of_mem _ hr, k⟩
    split
    · rename_i p hp
      refine ⟨⟨pushed.low, pushed.live, pushed.past, pushed.kept, pushed.ids, pushed.one,
        pushed.gate, pushed.clear⟩, fun x hx q hq => absurd hq (alone _ hp x hx q),
        fun g h => grow (u.held g h), ?_, u.bare, by simp⟩
      intro q g x h
      cases h
      obtain ⟨a, b, _⟩ := u.mine l hl p hp
      exact .inr ⟨_, List.mem_cons_self, rfl, a, b, rfl⟩
    · exact ⟨pushed, fun x hx q hq => u.mine x (rest x hx).1 q hq,
        fun g h => grow (u.held g h), fun p g x h => grow (u.took p g x h), u.bare, u.rest⟩

theorem stepInv {c : Cfg} {s : State} (i : Inv c s) (e : Event) : Inv c (step c s e) := by
  have u := i.2
  have t := i.1
  have same : ∀ q ∈ s.loads, ∃ l ∈ s.loads, q.sid = l.sid ∧ q.sub = l.sub ∧ q.turn = l.turn :=
    fun q hq => ⟨q, hq, rfl, rfl, rfl⟩
  cases e with
  | turnStart =>
    simp only [step]
    split
    · rename_i h
      refine beginInv (s := { s with cat := none, exts := [], released := false })
        ⟨⟨t.low, t.live, t.past, t.kept, t.ids, t.one, t.gate, t.clear⟩,
          u.mine, by simp, u.took, by simp, by simp⟩ _ _ _ h.2 ?_
      intro p hp
      exact ⟨rfl, rfl, by simp [h.1]⟩
    · exact i
  | start =>
    simp only [step]; split
    · rename_i h; exact renewInv i _ (by simp [h])
    · exact i
  | hook =>
    simp only [step]; split
    · exact ⟨⟨t.low, t.live, t.past, t.kept, t.ids, t.one, t.gate, t.clear⟩,
        u.mine, u.held, u.took, u.bare, u.rest⟩
    · exact i
  | enter =>
    simp only [step]; split
    · rename_i h; split
      · exact i
      · exact admitInv i _ _ (by simp [h])
    · exact i
  | refuse =>
    simp only [step]; split
    · rename_i h; exact phaseInv i _ (by simp [h]) (by simp) (by simp) _ _ _
    · exact i
  | blockEnd =>
    simp only [step]; split
    · rename_i h; exact renewInv (doneInv i []) _ (by simp [h])
    · rename_i h; exact phaseInv i _ (by simp [h]) (by simp) (by simp) _ _ _
    · exact i
  | after ok =>
    simp only [step]; repeat' split
    all_goals first
      | exact i
      | exact ⟨⟨t.low, t.live, t.past, t.kept, t.ids, t.one, t.gate, t.clear⟩,
          u.mine, u.held, u.took, u.bare, u.rest⟩
  | leave =>
    simp only [step]; split
    · rename_i h; split
      · exact leaveInv i _ (by simp [h])
      · exact i
    · exact i
  | turnEnd =>
    simp only [step]; split
    · rename_i h
      refine ⟨⟨t.low, t.live, t.past, t.kept, t.ids, t.one, t.gate, t.clear⟩, ?_, by simp,
        by simp, by simp, by simp⟩
      intro l hl p hp
      have := (u.mine l hl p hp).2.2
      rw [h] at this; cases this
    · exact i
  | cancel =>
    have none : ∀ l ∈ s.loads.filter (fun l => l.turn.isNone), ∀ p, l.turn ≠ some p := by
      intro l hl p hp
      have := (List.mem_filter.mp hl).2
      simp [hp] at this
    have clear : ∀ l ∈ s.loads.filter (fun l => l.turn.isNone), ∀ r ∈ s.rows,
        clash l.sid l.sub r = false := fun l hl => t.clear l (List.mem_filter.mp hl).1
    simp only [step]
    split
    · exact ⟨⟨t.low, t.live, t.past, t.kept, t.ids, t.one, t.gate.filter _, clear⟩,
        fun l hl p hp => absurd hp (none l hl p), by simp, by simp, by simp, by simp⟩
    · exact ⟨⟨t.low, t.live, t.past, t.kept, t.ids, t.one, t.gate.filter _, clear⟩,
        fun l hl p hp => absurd hp (none l hl p), u.held, by simp, u.bare, by simp⟩
  | factsDone =>
    simp only [step]; split
    · rename_i p g x h
      refine ⟨⟨t.low, t.live, t.past, t.kept, t.ids, t.one, t.gate, t.clear⟩, ?_, ?_,
        fun q a b e => absurd e (settledQuiet p q a b), (fun e => by cases e),
        fun h => absurd h (settledOn p)⟩
      · intro l hl q hq
        have := (u.mine l hl q hq).2.2
        rw [h] at this; cases this
      · intro g' e
        cases e
        exact u.took p g x h
    · exact i
  | review sid =>
    have back : ∀ q ∈ (step c s (.review sid)).loads, ∃ l ∈ s.loads,
        q.sid = l.sid ∧ q.sub = l.sub ∧ q.turn = l.turn := by
      intro q hq
      obtain ⟨l, hl, rfl⟩ := List.mem_map.mp hq
      refine ⟨l, hl, ?_⟩
      split <;> simp
    refine ⟨⟨t.low, t.live, t.past, t.kept, t.ids, t.one, ?_, ?_⟩, ?_, u.held, u.took, u.bare,
      u.rest⟩
    · refine List.pairwise_map.mpr (t.gate.imp ?_)
      intro a b h
      split <;> split <;> exact h
    · intro q hq r hr
      obtain ⟨l, hl, e1, e2, _⟩ := back q hq
      rw [e1, e2]; exact t.clear l hl r hr
    · intro q hq p hp
      obtain ⟨l, hl, e1, e2, e3⟩ := back q hq
      rw [e1, e2]; exact u.mine l hl p (e3 ▸ hp)
  | loadDone sid bad ok =>
    simp only [step]; split
    · rename_i l h; exact finishInv i l (List.mem_of_find?_eq_some h) bad ok
    · exact i
  | envLoad sid sub =>
    simp only [step]; split
    · exact i
    · rename_i h; exact beginInv i _ _ _ (by simpa using h) (by simp)
  | stopSession sid => exact stopInv i _ _
  | stopCatalog root => exact stopInv i _ _
  | stopTool g => exact stopInv i _ _
  | reloadSession sid =>
    simp only [step]; split
    · exact i
    · exact ⟨dropTable t _, dropTurn u _⟩
  | reloadCatalog root =>
    simp only [step]; split
    · exact ⟨dropTable t _, dropTurn u _⟩
    · exact i
  | reap v =>
    simp only [step]; split
    · exact ⟨dropTable t _, dropTurn u _⟩
    · exact i
  | crash g =>
    simp only [step, setLiveMark]
    refine markInv i _ s.closed (fun _ h => h) t.past ?_ s.loads same t.gate
    intro r hr a
    split at a
    · cases a
    · exact t.live r hr a
  | restart g =>
    simp only [step]; split
    · exact i
    · rename_i n
      rw [setLiveMark]
      refine markInv i _ s.closed (fun _ h => h) t.past ?_ s.loads same t.gate
      intro r hr a
      split at a
      · rename_i e; rw [e]; simpa using n
      · exact t.live r hr a
  | checkout => exact i
  | release => exact ⟨⟨t.low, t.live, t.past, t.kept, t.ids, t.one, t.gate, t.clear⟩,
      u.mine, u.held, u.took, u.bare, u.rest⟩
  | pin h => exact ⟨⟨t.low, t.live, t.past, t.kept, t.ids, t.one, t.gate, t.clear⟩,
      u.mine, u.held, u.took, u.bare, u.rest⟩
  | revoke e => exact ⟨⟨t.low, t.live, t.past, t.kept, t.ids, t.one, t.gate, t.clear⟩,
      u.mine, u.held, u.took, u.bare, u.rest⟩
  | install e => exact ⟨⟨t.low, t.live, t.past, t.kept, t.ids, t.one, t.gate, t.clear⟩,
      u.mine, u.held, u.took, u.bare, u.rest⟩

theorem runInv {c : Cfg} (es : List Event) : ∀ {s : State}, Inv c s → Inv c (run c s es) := by
  induction es with
  | nil => exact fun h => h
  | cons e es ih => exact fun h => ih (stepInv h e)

theorem initialInv (c : Cfg) (a : List Nat) : Inv c (initial a) := by
  refine ⟨⟨?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_⟩, ?_, ?_, ?_, ?_, ?_⟩ <;> simp [initial]

theorem reachable (c : Cfg) (a : List Nat) (es : List Event) : Inv c (run c (initial a) es) :=
  runInv es (initialInv c a)

theorem runAppend (c : Cfg) (s : State) (a b : List Event) :
    run c s (a ++ b) = run c (run c s a) b := by simp [run]

/- 1. Closed is permanent. -/

theorem beginClosed (s : State) (sid : Nat) (sub : Sub) (turn : Option Purpose) (g : Nat)
    (h : s.closed g = true) : (beginLoad s sid sub turn).closed g = true := by
  unfold beginLoad
  split
  · split <;> exact h
  · exact (dropClosed s _ g).mpr (.inl h)

theorem renewClosed (c : Cfg) (s : State) (p : Purpose) (g : Nat) (h : s.closed g = true) :
    (renew c s p).closed g = true := by
  unfold renew
  repeat' split
  all_goals first
    | exact h
    | exact beginClosed s _ _ _ g h

theorem stepClosed (c : Cfg) (s : State) (e : Event) (g : Nat) (h : s.closed g = true) :
    (step c s e).closed g = true := by
  have d : ∀ p, (drop s p).closed g = true := fun p => (dropClosed s p g).mpr (.inl h)
  have k : ∀ p q, (stop s p q).closed g = true := fun p q => (stopClosed s p q g).mpr (.inl h)
  cases e <;> simp only [step] <;> repeat' split
  all_goals first
    | exact h
    | exact d _
    | exact k _ _
    | exact renewClosed c _ _ g h
    | exact beginClosed _ _ _ _ g h
    | (simp only [leaveTry]; repeat' split
       all_goals first
         | exact h
         | exact renewClosed c s _ g h)
    | (simp only [admit]; repeat' split
       all_goals first
         | exact h
         | exact renewClosed c s _ g h)
    | (simp only [finishLoad, pushRow]; repeat' split
       all_goals simp [h])

/-- A closed generation stays closed, for any events. -/
theorem closedForever (c : Cfg) (es : List Event) : ∀ (s : State) (g : Nat),
    s.closed g = true → (run c s es).closed g = true := by
  induction es with
  | nil => exact fun _ _ h => h
  | cons e es ih => exact fun s g h => ih _ g (stepClosed c s e g h)

/-- No load returns a closed generation to a turn or another caller: the table
    gives out only live scopes, and a live scope is not closed. -/
theorem reusedIsOpen (c : Cfg) (a : List Nat) (es : List Event) (r : Row)
    (h : r ∈ (run c (initial a) es).rows) (live : r.live = true) :
    (run c (initial a) es).closed r.id = false := (reachable c a es).1.live r h live

/- 6. One generation per key, and no leaked generation. -/

/-- Two kept scopes of the same key are the same scope. A real session never
    keeps two scopes with different sources or runtimes. -/
theorem oneOpen (c : Cfg) (a : List Nat) (es : List Event) (x y : Row)
    (hx : x ∈ (run c (initial a) es).rows) (hy : y ∈ (run c (initial a) es).rows)
    (sid : x.sid = y.sid) (key : x.sub = y.sub ∨ (x.sid ≠ 0 ∧ x.sub.rest ≠ y.sub.rest)) :
    x = y := by
  rcases unique (reachable c a es).1.one hx hy with h | h | h
  · exact h
  · rcases key with k | ⟨k, n⟩
    · simp [clash, sid, k] at h
    · simp [clash, ← sid, k, Ne.symm n] at h
  · rcases key with k | ⟨k, n⟩
    · simp [clash, sid, k] at h
    · simp [clash, ← sid, k, n] at h

/-- Each issued generation is in the table or closed. A replaced one is closed. -/
theorem noLeak (c : Cfg) (a : List Nat) (es : List Event) (g : Nat)
    (h : g < (run c (initial a) es).next)
    (gone : ∀ r ∈ (run c (initial a) es).rows, r.id ≠ g) :
    (run c (initial a) es).closed g = true := by
  rcases (reachable c a es).1.kept g h with k | ⟨r, hr, e⟩
  · exact k
  · exact absurd e (gone r hr)

/- 2. The window. -/

/-- A reload of this session, of its root, or of all roots. -/
def covers (c : Cfg) : Event → Prop
  | .reloadSession sid | .stopSession sid => sid = c.sid
  | .reloadCatalog root | .stopCatalog root => root = none ∨ root = c.sub.root
  | _ => False

/-- Events that do not disturb the turn: no reload that covers it, no cancelled
    extension tool, no release of the session, no failed load, the same turn, and no other
    load for its own key or with other sources. -/
def quiet (c : Cfg) : Event → Prop
  | .reloadSession sid | .stopSession sid => sid ≠ c.sid
  | .reloadCatalog root | .stopCatalog root => root ≠ none ∧ root ≠ c.sub.root
  | .envLoad sid sub => sid ≠ c.sid ∨ (sub.rest = c.sub.rest ∧ sub.root ≠ c.sub.root)
  | .loadDone sid _ ok => sid = c.sid → ok = true
  | .turnStart | .turnEnd | .stopTool _ | .release => False
  | _ => True

theorem finishCurrent {c : Cfg} {s : State} {g : Nat} {x : List Nat} (h : Current c s g x)
    (l : Load) (bad : List Nat) (ok : Bool) : Current c (finishLoad s l bad ok) g x := by
  obtain ⟨r, hr, k⟩ := h
  unfold finishLoad
  cases ok <;> simp only [Bool.false_eq_true, if_false, if_true] <;> split
  all_goals first
    | exact ⟨r, hr, k⟩
    | exact ⟨r, List.mem_cons_of_mem _ hr, k⟩

theorem finishOpen {s : State} {g : Nat} (h : s.closed g = false) (lt : g < s.next) (l : Load)
    (bad : List Nat) (ok : Bool) : (finishLoad s l bad ok).closed g = false := by
  have : g ≠ s.next := Nat.ne_of_lt lt
  unfold finishLoad
  cases ok <;> simp only [Bool.false_eq_true, if_false, if_true] <;> split <;>
    simp [pushRow, h, this]

/-- What closes the scope that the turn holds, or that its renew just took:
    exactly a reload that covers it, a cancelled tool of it, or another load of
    its session that has other sources or finds a stopped worker. The reaper
    never does, and neither does the turn itself. -/
theorem onlyClosers (c : Cfg) (a : List Nat) (es : List Event) (e : Event) (g : Nat) (x : List Nat)
    (cur : Current c (run c (initial a) es) g x)
    (held : holds (run c (initial a) es) g = true)
    (opened : (run c (initial a) es).closed g = false)
    (shut : (run c (initial a) (es ++ [e])).closed g = true) :
    covers c e ∨ e = .stopTool g ∨ ∃ sub, e = .envLoad c.sid sub ∧ (sub.rest ≠ c.sub.rest ∨
      (sub = c.sub ∧ ∃ r ∈ (run c (initial a) es).rows, r.id = g ∧ r.live = false)) := by
  have i := reachable c a es
  rw [runAppend] at shut
  change (step c (run c (initial a) es) e).closed g = true at shut
  generalize run c (initial a) es = s at *
  obtain ⟨r, hr, rfl, e2, e3, e4⟩ := cur
  have same : ∀ q ∈ s.rows, q.id = r.id → q = r := fun q hq h => sameRow i.1 hq hr h
  have no : s.closed r.id = true → False := by simp [opened]
  have renewNo : ∀ p d, (∀ p g x, s.phase ≠ .facts p g x) →
      (renew c { s with done := d } p).closed r.id = true → False := by
    intro p d nf h
    have hc : s.cat = some r.id := by
      unfold holds at held
      split at held
      · rename_i q h' y hp; exact absurd hp (nf q h' y)
      · simpa using held
    simp [renew, arm, heldClosed, hc, opened] at h
  have stopped : ∀ p q, (stop s p q).closed r.id = true → p r = true := by
    intro p q h
    rcases (stopClosed s p q _).mp h with h | ⟨y, hy, he, hp⟩
    · exact (no h).elim
    · rw [same y hy he] at hp; simp only [Bool.and_eq_true] at hp; exact hp.2
  cases e with
  | turnStart =>
    simp only [step] at shut
    split at shut
    · rename_i h
      simp [holds, h.1, i.2.rest h.1] at held
    · exact (no shut).elim
  | start =>
    simp only [step] at shut
    split at shut
    · rename_i h; exact (renewNo _ _ (by simp [h]) shut).elim
    · exact (no shut).elim
  | enter =>
    simp only [step] at shut
    split at shut
    · rename_i h
      split at shut
      · exact (no shut).elim
      simp only [admit] at shut
      repeat' split at shut
      all_goals first
        | exact (no shut).elim
        | exact (renewNo _ _ (by simp [h]) shut).elim
    · exact (no shut).elim
  | leave =>
    simp only [step] at shut
    split at shut
    · rename_i h
      split at shut
      · simp only [leaveTry] at shut
        repeat' split at shut
        all_goals first
          | exact (no shut).elim
          | exact (renewNo _ _ (by simp [h]) shut).elim
      · exact (no shut).elim
    · exact (no shut).elim
  | blockEnd =>
    simp only [step] at shut
    split at shut
    · rename_i h; exact (renewNo _ _ (by simp [h]) shut).elim
    · exact (no shut).elim
    · exact (no shut).elim
  | envLoad sid sub =>
    simp only [step] at shut
    split at shut
    · exact (no shut).elim
    · unfold beginLoad at shut
      split at shut
      · exact (no shut).elim
      · rename_i miss
        rcases (dropClosed s _ _).mp shut with h | ⟨q, hq, he, hp⟩
        · exact (no h).elim
        · rw [same q hq he] at hp
          simp only [discards, clash, held, Bool.true_or, Bool.not_true, Bool.and_false,
            Bool.or_false, Bool.and_eq_true, Bool.or_eq_true, beq_iff_eq, bne_iff_ne] at hp
          refine .inr (.inr ⟨sub, by rw [← hp.1, e2], ?_⟩)
          rcases hp.2 with k | k
          · refine .inr ⟨by rw [← k, e3], r, hr, rfl, ?_⟩
            have := List.find?_eq_none.mp miss r hr
            simpa [hp.1, k] using this
          · exact .inl (by rw [← e3]; exact fun h => k.2 h.symm)
  | stopSession sid =>
    have := stopped _ _ shut
    simp only [Bool.and_eq_true, beq_iff_eq] at this
    exact .inl (this.2.symm.trans e2)
  | stopCatalog root =>
    have := stopped _ _ shut
    simp only [Bool.and_eq_true, Bool.or_eq_true, Option.isNone_iff_eq_none, beq_iff_eq] at this
    exact .inl (this.2.imp id (fun h => by rw [← h, e3]))
  | stopTool g =>
    have := stopped _ _ shut
    exact .inr (.inl (by rw [beq_iff_eq.mp this]))
  | reloadSession sid =>
    simp only [step] at shut
    split at shut
    · exact (no shut).elim
    · rcases (dropClosed s _ _).mp shut with h | ⟨q, hq, he, hp⟩
      · exact (no h).elim
      · rw [same q hq he] at hp
        exact .inl ((beq_iff_eq.mp hp).symm.trans e2)
  | reloadCatalog root =>
    simp only [step] at shut
    split at shut
    · rcases (dropClosed s _ _).mp shut with h | ⟨q, hq, he, hp⟩
      · exact (no h).elim
      · rw [same q hq he] at hp
        simp only [Bool.or_eq_true, Option.isNone_iff_eq_none, beq_iff_eq] at hp
        exact .inl (hp.imp id (fun h => by rw [← h, e3]))
    · exact (no shut).elim
  | reap v =>
    simp only [step] at shut
    split at shut
    · rcases (dropClosed s _ _).mp shut with h | ⟨q, hq, he, hp⟩
      · exact (no h).elim
      · rw [same q hq he] at hp
        simp [held] at hp
    · exact (no shut).elim
  | loadDone sid bad ok =>
    simp only [step] at shut
    split at shut
    · rw [finishOpen opened (i.1.low r hr)] at shut; cases shut
    · exact (no shut).elim
  | _ =>
    simp only [step, setLive] at shut
    repeat' split at shut
    all_goals exact (no shut).elim

/-- The check at the end of `admit`. A block starts only when the held scope was
    still open after its before-hooks, or when no live scope was found and the
    last known set has no guard. There is no window before this point. -/
theorem admittedOpen (c : Cfg) (yes : c.renews = true) (s : State) (live : Bool) (n : Nat)
    (on : s.phase = .ready live n) (h : Bool) (go : (step c s .enter).phase = .running h) :
    heldClosed s = false ∨ (live = false ∧ h = false ∧ ∀ e ∈ s.exts, c.guards e = false) := by
  simp only [step, on] at go
  split at go
  · rw [on] at go; cases go
  simp only [admit, yes] at go
  cases live with
  | false =>
    right
    by_cases k : s.exts.any c.guards = true
    · simp [k] at go
    · simp only [Bool.not_false, if_true, k] at go
      cases go
      simpa using k
  | true =>
    left
    cases k : heldClosed s with
    | false => rfl
    | true =>
      exfalso
      simp only [k, Bool.not_true, Bool.false_eq_true, if_false] at go
      split at go
      · simp only [renew, yes, k, Bool.and_self, if_true] at go
        repeat' split at go
        · cases go
        · rw [on] at go; cases go
        · unfold beginLoad at go
          split at go <;> cases go
      · cases go

/-- So each before-hook of an admitted try ran in an open scope, because a scope
    that is open at the end was open at each earlier point. -/
theorem openBefore (c : Cfg) (s : State) (es : List Event) (same : (run c s es).cat = s.cat)
    (last : heldClosed (run c s es) = false) : heldClosed s = false := by
  unfold heldClosed at *
  rw [same] at last
  split at last
  · rename_i g h
    cases k : s.closed g with
    | false => rfl
    | true => rw [closedForever c es s g k] at last; cases last
  · cases last

/-- The record of one try. Each hook of the held scope is still to run, was
    dispatched in this try, or is in `done`. A dispatch to a closed scope means
    that the scope is closed. -/
structure Asked (c : Cfg) (s : State) : Prop where
  shut : dispatching s → ∀ e, (e, false) ∈ s.asked → heldClosed s = true
  before : ∀ n, s.phase = .ready true n → ∀ e ∈ s.exts, c.guards e = true →
    e ∈ s.todo ∨ ∃ b, (e, b) ∈ s.asked
  after : ∀ n, s.phase = .readyAfter n → ∀ e ∈ s.exts, c.afters e = true →
    e ∈ s.todo ∨ e ∈ s.done ∨ ∃ b, (e, b) ∈ s.asked

theorem armAsked (c : Cfg) (s : State) (p : Purpose) : Asked c (arm c s p) := by
  refine ⟨fun _ e h => (by cases h), ?_, ?_⟩
  · intro n hn e he g
    cases p with
    | before m => exact .inl (List.mem_filter.mpr ⟨he, g⟩)
    | _ => cases hn
  · intro n hn e he g
    cases p with
    | after m => exact .inl (List.mem_filter.mpr ⟨he, g⟩)
    | _ => cases hn

theorem keepAsked {c : Cfg} {s t : State} (h : Asked c s) (ph : t.phase = s.phase)
    (ct : t.cat = s.cat) (ex : t.exts = s.exts) (td : t.todo = s.todo) (ak : t.asked = s.asked)
    (dn : t.done = s.done) (up : ∀ g, s.closed g = true → t.closed g = true) : Asked c t := by
  refine ⟨?_, by rw [ph, ex, td, ak]; exact h.before,
    by rw [ph, ex, td, ak, dn]; exact h.after⟩
  intro hn e he
  unfold dispatching at hn
  rw [ph] at hn
  rw [ak] at he
  have := h.shut hn e he
  unfold heldClosed at *
  rw [ct]
  split at this
  · exact up _ this
  · rfl

theorem notReady {c : Cfg} {s : State} (h : ¬ dispatching s) : Asked c s :=
  ⟨fun k => absurd k h, fun n k => absurd (.inl ⟨n, k⟩) h, fun n k => absurd (.inr ⟨n, k⟩) h⟩

theorem beginAsked {c : Cfg} {s : State} (h : Asked c s) (sid : Nat) (sub : Sub)
    (t : Option Purpose) : Asked c (beginLoad s sid sub t) := by
  unfold beginLoad
  split
  · cases t with
    | none => exact h
    | some p => exact notReady (by simp [dispatching])
  · cases t with
    | none =>
      exact keepAsked h rfl rfl rfl rfl rfl rfl (fun g k => (dropClosed s _ g).mpr (.inl k))
    | some p => exact notReady (by simp [dispatching])

theorem lostReady {s : State} {p : Purpose} (h : s.phase = lost p) : ¬ dispatching s := by
  unfold dispatching
  rw [h]
  cases p <;> simp [lost]

theorem renewAsked {c : Cfg} {s : State} (h : Asked c s) (p : Purpose) : Asked c (renew c s p) := by
  unfold renew
  repeat' split
  all_goals first
    | exact h
    | exact notReady (lostReady rfl)
    | exact beginAsked h _ _ _
    | exact armAsked c s _

theorem stepAsked {c : Cfg} {s : State} (h : Asked c s) (e : Event) : Asked c (step c s e) := by
  have up : ∀ g, s.closed g = true → (step c s e).closed g = true := fun g => stepClosed c s e g
  cases e with
  | turnStart =>
    simp only [step]; split
    · rename_i k
      exact beginAsked (s := { s with cat := none, exts := [], released := false })
        (notReady (by simp [dispatching, k.1])) _ _ _
    · exact h
  | start =>
    simp only [step]; split
    · exact renewAsked h _
    · exact h
  | hook =>
    simp only [step]; split
    · rename_i m x rest ph td
      refine ⟨?_, ?_, fun n hn => by simp [ph] at hn⟩
      · intro _ e he
        rcases List.mem_cons.mp he with k | k
        · have : heldClosed s = true := by simpa using (congrArg Prod.snd k).symm
          exact this
        · exact h.shut (.inl ⟨m, ph⟩) e k
      · intro n _ e he g
        rcases h.before m ph e he g with k | ⟨b, k⟩
        · rw [td] at k
          rcases List.mem_cons.mp k with rfl | k
          · exact .inr ⟨_, List.mem_cons_self⟩
          · exact .inl k
        · exact .inr ⟨b, List.mem_cons_of_mem _ k⟩
    · exact h
  | after ok =>
    simp only [step]; split
    · rename_i m x rest ph td
      split
      · rename_i dn
        refine ⟨h.shut, fun n hn => by simp [ph] at hn, ?_⟩
        intro n _ e he g
        rcases h.after m ph e he g with k | k
        · rw [td] at k
          rcases List.mem_cons.mp k with rfl | k
          · exact .inr (.inl (by simpa [isDone] using dn))
          · exact .inl k
        · exact .inr k
      · split
        · exact h
        · refine ⟨?_, fun n hn => by simp [ph] at hn, ?_⟩
          · intro _ e he
            rcases List.mem_cons.mp he with k | k
            · cases k
            · exact h.shut (.inr ⟨m, ph⟩) e k
          · intro n _ e he g
            rcases h.after m ph e he g with k | k | ⟨b, k⟩
            · rw [td] at k
              rcases List.mem_cons.mp k with rfl | k
              · exact .inr (.inr ⟨_, List.mem_cons_self⟩)
              · exact .inl k
            · refine .inr (.inl ?_)
              dsimp only
              split
              · exact List.mem_cons_of_mem _ k
              · exact k
            · exact .inr (.inr ⟨b, List.mem_cons_of_mem _ k⟩)
    · exact h
  | enter =>
    simp only [step]; split
    · split
      · exact h
      · simp only [admit]
        repeat' split
        all_goals first
          | exact renewAsked h _
          | exact notReady (by simp [dispatching])
    · exact h
  | leave =>
    simp only [step]; split
    · split
      · simp only [leaveTry]
        repeat' split
        all_goals first
          | exact renewAsked h _
          | exact notReady (by simp [dispatching])
      · exact h
    · exact h
  | refuse =>
    simp only [step]; split
    · exact notReady (by simp [dispatching])
    · exact h
  | blockEnd =>
    simp only [step]; split
    · rename_i k
      exact renewAsked (notReady (by simp [dispatching, k])) _
    · exact notReady (by simp [dispatching])
    · exact h
  | turnEnd =>
    simp only [step]; split
    · exact notReady (by simp [dispatching])
    · exact h
  | cancel => simp only [step]; split <;> exact notReady (by simp [dispatching])
  | factsDone =>
    simp only [step]; split
    · rename_i p g x _
      exact armAsked c { s with cat := some g, exts := x } p
    · exact h
  | envLoad sid sub =>
    simp only [step]; split
    · exact h
    · exact beginAsked h _ _ _
  | loadDone sid bad ok =>
    simp only [step] at up ⊢
    split
    · rename_i l hl
      simp only [hl] at up
      cases ht : l.turn with
      | none =>
        refine keepAsked h ?_ ?_ ?_ ?_ ?_ ?_ up <;> cases ok <;> simp [finishLoad, pushRow, ht]
      | some p =>
        cases ok
        · exact notReady (lostReady (p := p) (by simp [finishLoad, ht]))
        · exact notReady (by simp [finishLoad, pushRow, ht, dispatching])
    · exact h
  | reloadSession sid =>
    simp only [step] at up ⊢
    split
    · exact h
    · rename_i k; simp only [k] at up; exact keepAsked h rfl rfl rfl rfl rfl rfl up
  | reloadCatalog r =>
    simp only [step] at up ⊢
    split
    · rename_i k; simp only [k] at up; exact keepAsked h rfl rfl rfl rfl rfl rfl up
    · exact h
  | reap v =>
    simp only [step] at up ⊢
    split
    · rename_i k; simp only [k] at up; exact keepAsked h rfl rfl rfl rfl rfl rfl up
    · exact h
  | restart g =>
    simp only [step]; split
    · exact h
    · exact keepAsked h rfl rfl rfl rfl rfl rfl (fun _ k => k)
  | _ => exact keepAsked h rfl rfl rfl rfl rfl rfl up

theorem askedAlways (c : Cfg) (a : List Nat) (es : List Event) : Asked c (run c (initial a) es) := by
  have all : ∀ es s, Asked c s → Asked c (run c s es) := by
    intro es
    induction es with
    | nil => exact fun _ h => h
    | cons e es ih => exact fun s h => ih _ (stepAsked h e)
  exact all es _ (notReady (by simp [initial, dispatching]))

/-- The main result. After any history, with reloads and cancels at any await: if
    a block is admitted, then either the held scope is open at the check and
    each of its before-hooks was dispatched in this try while it was open, or no
    live scope was found and the last known set has no before-hook.
    A hook that crashed or timed out in the open scope counts as dispatched. -/
theorem noBlockPastClosedHook (c : Cfg) (yes : c.renews = true) (a : List Nat) (es : List Event)
    (live : Bool) (n : Nat) (on : (run c (initial a) es).phase = .ready live n) (h : Bool)
    (go : (run c (initial a) (es ++ [.enter])).phase = .running h) :
    let s := run c (initial a) es
    (heldClosed s = false ∧ ∀ e ∈ s.exts, c.guards e = true → (e, true) ∈ s.asked) ∨
      (live = false ∧ h = false ∧ ∀ e ∈ s.exts, c.guards e = false) := by
  have ask := askedAlways c a es
  have i := reachable c a es
  rw [runAppend] at go
  change (step c (run c (initial a) es) .enter).phase = .running h at go
  generalize run c (initial a) es = s at *
  cases live with
  | false =>
    rcases admittedOpen c yes s false n on h go with o | o
    · by_cases k : s.exts.any c.guards = true
      · simp [step, on, admit, yes, k] at go
      · refine .inr ⟨rfl, ?_, by simpa using k⟩
        simp only [step, on, admit, yes, k] at go
        simpa using go.symm
    · exact .inr o
  | true =>
    left
    rcases admittedOpen c yes s true n on h go with o | ⟨o, _⟩
    · refine ⟨o, fun e he g => ?_⟩
      have none : s.todo = [] := by
        cases td : s.todo with
        | nil => rfl
        | cons x xs => simp [step, on, td] at go
      rcases ask.before n on e he g with k | ⟨b, k⟩
      · rw [none] at k; cases k
      · cases b with
        | true => exact k
        | false => rw [ask.shut (.inl ⟨n, on⟩) e k] at o; cases o
    · cases o

/-- The number of the try after the block. -/
def tryNo : Phase → Nat
  | .readyAfter n | .load (.after n) | .facts (.after n) _ _ => n
  | _ => 0

theorem renewTry {c : Cfg} {s : State} {p : Purpose} (h : tryNo s.phase < limit)
    (hp : tryNo (settled p) < limit) : tryNo (renew c s p).phase < limit := by
  have hl : tryNo (.load p) < limit := by cases p <;> exact hp
  have hf : ∀ g x, tryNo (.facts p g x) < limit := by intro g x; cases p <;> exact hp
  have ho : tryNo (lost p) < limit := by cases p <;> exact (by decide : 0 < limit)
  unfold renew beginLoad
  repeat' split
  all_goals first
    | exact h
    | exact hl
    | exact ho
    | exact hp
    | (rename_i e; cases e; first | exact hl | exact hf _ _)
    | contradiction

theorem stepTry {c : Cfg} {s : State} (i : Inv c s) (e : Event) (h : tryNo s.phase < limit) :
    tryNo (step c s e).phase < limit := by
  have zero : 0 < limit := by decide
  cases e with
  | loadDone sid bad ok =>
    simp only [step]; split
    · rename_i l hl
      cases ht : l.turn with
      | none => cases ok <;> simpa [finishLoad, pushRow, ht] using h
      | some p =>
        rw [(i.2.mine l (List.mem_of_find?_eq_some hl) p ht).2.2] at h
        cases ok <;> cases p <;> simp_all [finishLoad, pushRow, tryNo, lost]
    · exact h
  | factsDone =>
    simp only [step]; split
    · rename_i p g x k
      rw [k] at h
      cases p <;> first | exact h | exact zero
    · exact h
  | enter =>
    simp only [step]; split
    · split
      · exact h
      · simp only [admit]
        repeat' split
        all_goals first
          | exact renewTry h zero
          | exact zero
    · exact h
  | leave =>
    simp only [step]; split
    · split
      · simp only [leaveTry]
        repeat' split
        all_goals first
          | exact renewTry h (by assumption)
          | exact zero
      · exact h
    · exact h
  | start =>
    simp only [step]; split
    · exact renewTry h zero
    · exact h
  | blockEnd =>
    simp only [step]; split
    · exact renewTry (s := { s with done := [] }) h zero
    · exact zero
    · exact h
  | _ =>
    simp only [step, setLive, drop, stop, beginLoad]
    repeat' split
    all_goals first
      | exact h
      | exact zero

theorem tryBound (c : Cfg) (a : List Nat) (es : List Event) :
    tryNo (run c (initial a) es).phase < limit := by
  have all : ∀ es s, Inv c s → tryNo s.phase < limit → tryNo (run c s es).phase < limit := by
    intro es
    induction es with
    | nil => exact fun _ _ h => h
    | cons e es ih => exact fun s i h => ih _ (stepInv i e) (stepTry i e h)
  exact all es _ (initialInv c a) (by simp [initial, tryNo, limit])

/-- From the end of a block that kept a payload to the end of its after-hooks. -/
def finishing : Phase → Prop
  | .running true | .readyAfter _ | .load (.after _) | .facts (.after _) _ _ => True
  | _ => False

theorem renewIdle {c : Cfg} {s : State} {n : Nat} (busy : s.phase ≠ .idle)
    (go : (renew c s (.after n)).phase = .idle) : s.released = true := by
  unfold renew at go
  split at go
  · split at go
    · assumption
    · split at go
      · exact absurd go busy
      · unfold beginLoad at go
        split at go <;> cases go
  · cases go

/-- All ways in which the after-hooks of a block end, for any history:
    1. The turn is cancelled.
    2. The last renew failed: its load failed, or the session is released.
    3. The scope was closed after try 4 too. `closedTry` shows that each try
       before it also ended on a closed scope.
    4. The scope is open after the hooks, and each of its after-hooks is done or
       was dispatched in this try. `afterNeedsOpen`: each dispatch had an open scope.
    As for a before-hook, a crash or a timeout in the open scope is not retried. -/
theorem afterHooksEnd (c : Cfg) (yes : c.renews = true) (a : List Nat) (es : List Event)
    (e : Event) (on : finishing (run c (initial a) es).phase)
    (go : (run c (initial a) (es ++ [e])).phase = .idle) :
    let s := run c (initial a) es
    e = .cancel ∨
    ((∃ bad, e = .loadDone c.sid bad false) ∨ s.released = true) ∨
    (e = .leave ∧ s.phase = .readyAfter 3 ∧ heldClosed s = true) ∨
    (e = .leave ∧ heldClosed s = false ∧ ∀ x ∈ s.exts, c.afters x = true →
      (x, true) ∈ s.asked ∨ x ∈ s.done) := by
  have ask := askedAlways c a es
  have i := reachable c a es
  have top := tryBound c a es
  rw [runAppend] at go
  change (step c (run c (initial a) es) e).phase = .idle at go
  generalize run c (initial a) es = s at *
  have busy : s.phase ≠ .idle := by intro h; simp [h, finishing] at on
  cases e with
  | cancel => exact .inl rfl
  | leave =>
    simp only [step] at go
    split at go
    · rename_i n ph
      split at go
      · rename_i td
        simp only [leaveTry, yes, Bool.not_true, Bool.false_or] at go
        split at go
        · rename_i o
          have o : heldClosed s = false := by simpa using o
          refine .inr (.inr (.inr ⟨rfl, o, fun x hx g => ?_⟩))
          rcases ask.after n ph x hx g with k | k | ⟨b, k⟩
          · rw [o, Bool.or_false] at td
            rw [List.isEmpty_iff.mp td] at k; cases k
          · exact .inr k
          · cases b with
            | true => exact .inl k
            | false => rw [ask.shut (.inr ⟨n, ph⟩) x k] at o; cases o
        · rename_i o
          have o : heldClosed s = true := by simpa using o
          split at go
          · exact .inr (.inl (.inr (renewIdle busy go)))
          · rename_i big
            rw [ph] at top
            have : n = 3 := by simp only [tryNo, limit] at top big; omega
            exact .inr (.inr (.inl ⟨rfl, by rw [ph, this], o⟩))
      · exact absurd go busy
    · exact absurd go busy
  | loadDone sid bad ok =>
    simp only [step] at go
    split at go
    · rename_i l hl
      have hs : l.sid = sid := by simpa using List.find?_some hl
      cases ht : l.turn with
      | none => cases ok <;> simp [finishLoad, pushRow, ht] at go <;> exact absurd go busy
      | some p =>
        have m := i.2.mine l (List.mem_of_find?_eq_some hl) p ht
        cases ok with
        | true => simp [finishLoad, pushRow, ht] at go
        | false => exact .inr (.inl (.inl ⟨bad, by rw [← hs, m.1]⟩))
    · exact absurd go busy
  | blockEnd =>
    simp only [step] at go
    split at go
    · exact .inr (.inl (.inr (renewIdle (s := { s with done := [] }) busy go)))
    · rename_i h; simp [h, finishing] at on
    · exact absurd go busy
  | factsDone =>
    simp only [step] at go
    split at go
    · rename_i p g x h
      cases p with
      | after n => cases go
      | _ => simp [h, finishing] at on
    · exact absurd go busy
  | turnStart =>
    simp only [step] at go
    split at go
    · rename_i h; simp [h.1, finishing] at on
    · exact absurd go busy
  | start => simp only [step, if_neg busy] at go; exact absurd go busy
  | turnEnd => simp only [step, if_neg busy] at go; exact absurd go busy
  | enter =>
    simp only [step] at go
    split at go
    · rename_i h; simp [h, finishing] at on
    · exact absurd go busy
  | refuse =>
    simp only [step] at go
    split at go
    · rename_i h; simp [h, finishing] at on
    · exact absurd go busy
  | envLoad sid sub =>
    simp only [step] at go
    split at go
    · exact absurd go busy
    · unfold beginLoad at go
      split at go <;> exact absurd go busy
  | _ =>
    simp only [step, setLive, stop, drop] at go
    repeat' split at go
    all_goals exact absurd go busy

/-- A try after the first one starts only when the try before it ended on a
    closed scope, and there are at most four. -/
theorem closedTry (c : Cfg) (yes : c.renews = true) (s : State) (n : Nat)
    (on : s.phase = .readyAfter n) (td : (s.todo.isEmpty || heldClosed s) = true)
    (go : (step c s .leave).phase ≠ .idle) : heldClosed s = true ∧ n + 1 < 4 := by
  simp only [step, on, td, if_true, leaveTry, yes, Bool.not_true,
    Bool.false_or] at go
  split at go
  · exact absurd rfl go
  · rename_i o
    split at go
    · rename_i k; exact ⟨by simpa using o, k⟩
    · exact absurd rfl go

/-- An after-hook is dispatched, or enters `done`, only while the scope is open.
    A hook that is done is not dispatched again in this block. -/
theorem afterNeedsOpen (c : Cfg) (s : State) (ok : Bool) :
    let t := step c s (.after ok)
    (t.asked = s.asked ∧ t.done = s.done) ∨
      ∃ x, heldClosed s = false ∧ x ∉ s.done ∧ t.asked = (x, true) :: s.asked ∧
        (t.done = s.done ∨ t.done = x :: s.done) := by
  simp only [step]
  split
  · split
    · exact .inl ⟨rfl, rfl⟩
    · split
      · exact .inl ⟨rfl, rfl⟩
      · rename_i x _ _ _ k o
        refine .inr ⟨x, by simpa using o, by simpa [isDone] using k, rfl, ?_⟩
        dsimp only
        split
        · exact .inr rfl
        · exact .inl rfl
  · exact .inl ⟨rfl, rfl⟩

/-- What each phase owes to the next hook dispatch. -/
def Fresh (c : Cfg) (s : State) : Prop :=
  s.released = false ∧ match s.phase with
  | .ready true _ | .readyAfter _ => ∃ g, s.cat = some g ∧ s.closed g = false ∧ Current c s g s.exts
  | .ready false _ => False
  | .facts _ g x => s.closed g = false ∧ Current c s g x
  | .load _ => ∀ l ∈ s.loads, l.turn ≠ none → l.dead = false
  | .off | .idle | .running _ => True

theorem freshKeep {c : Cfg} {s t : State} (h : Fresh c s) (le : t.released = s.released)
    (ph : t.phase = s.phase) (ct : t.cat = s.cat) (ex : t.exts = s.exts)
    (cur : ∀ g x, holds s g = true → s.closed g = false → Current c s g x →
      t.closed g = false ∧ Current c t g x)
    (lo : (∀ l ∈ s.loads, l.turn ≠ none → l.dead = false) →
      ∀ l ∈ t.loads, l.turn ≠ none → l.dead = false) : Fresh c t := by
  unfold Fresh at *
  rw [le, ph, ct, ex]
  refine ⟨h.1, ?_⟩
  replace h := h.2
  split at h
  · obtain ⟨g, e, o, k⟩ := h
    exact ⟨g, e, cur g _ (by simp [holds, e]) o k⟩
  · obtain ⟨g, e, o, k⟩ := h
    exact ⟨g, e, cur g _ (by simp [holds, e]) o k⟩
  · exact h
  · rename_i hp
    exact cur _ _ (by simp [holds, hp]) h.1 h.2
  · exact lo h
  all_goals exact h

theorem renewFresh {c : Cfg} {s : State} (i : Inv c s) (yes : c.renews = true) (p : Purpose)
    (f : Fresh c s) (np : p ≠ .start) (old : ∀ q, s.phase ≠ .load q) :
    Fresh c (renew c s p) := by
  unfold renew
  split
  · simp only [f.1, Bool.false_eq_true, if_false]
    split
    · exact f
    · unfold beginLoad
      split
      · rename_i r hr
        have mem := List.mem_of_find?_eq_some hr
        have key := List.find?_some hr
        simp only [Bool.and_eq_true, beq_iff_eq] at key
        exact ⟨f.1, i.1.live r mem key.2, r, mem, rfl, key.1.1, key.1.2, rfl⟩
      · refine ⟨f.1, ?_⟩
        intro l hl ht
        rcases List.mem_cons.mp hl with rfl | hm
        · rfl
        · cases k : l.turn with
          | none => exact absurd k ht
          | some q => exact absurd (i.2.mine l hm q k).2.2 (old q)
  · rename_i n
    simp only [yes, Bool.true_and] at n
    cases hc : s.cat with
    | none => simp [heldClosed, hc] at n
    | some g =>
      simp only [heldClosed, hc] at n
      have k := (i.2.held g hc).resolve_left n
      have o : s.closed g = false := by simpa using n
      cases p with
      | start => exact absurd rfl np
      | before n => exact ⟨f.1, g, by simp [arm, hc], o, k⟩
      | after n => exact ⟨f.1, g, by simp [arm, hc], o, k⟩

theorem dropFresh {c : Cfg} {s : State} (t : Table s) (f : Fresh c s) (p : Row → Bool)
    (safe : ∀ r ∈ s.rows, holds s r.id = true → r.sid = c.sid → r.sub = c.sub → p r = false) :
    Fresh c (drop s p) := by
  refine freshKeep f rfl rfl rfl rfl (fun g x h o k => ?_) (fun h => h)
  obtain ⟨r, hr, rfl, e2, e3, e4⟩ := k
  have n := safe r hr h e2 e3
  refine ⟨?_, r, (dropMem s p r).mpr ⟨hr, n⟩, rfl, e2, e3, e4⟩
  rw [← Bool.not_eq_true, dropClosed]
  rintro (k | ⟨q, hq, e, hp⟩)
  · simp [o] at k
  · rw [sameRow t hq hr e, n] at hp; cases hp

theorem stopFresh {c : Cfg} {s : State} (i : Inv c s) (f : Fresh c s) (p : Row → Bool)
    (q : Load → Bool) (safe : ∀ r ∈ s.rows, r.sid = c.sid → r.sub = c.sub → p r = false)
    (own : ∀ l ∈ s.loads, l.sid = c.sid → l.sub = c.sub → q l = false) : Fresh c (stop s p q) := by
  refine freshKeep f rfl rfl rfl rfl (fun g x h o k => ⟨?_, markCurrent (stopMark s p q) k⟩) ?_
  · obtain ⟨r, hr, rfl, e2, e3, e4⟩ := k
    rw [← Bool.not_eq_true, stopClosed]
    rintro (k | ⟨y, hy, e, hp⟩)
    · simp [o] at k
    · rw [sameRow i.1 hy hr e, safe r hr e2 e3] at hp; simp at hp
  · intro h x hx ht
    obtain ⟨l, hl, rfl⟩ := List.mem_map.mp hx
    cases k : l.turn with
    | none => split at ht <;> exact absurd k ht
    | some z =>
      have m := i.2.mine l hl z k
      rw [if_neg (by simp [own l hl m.1 m.2.1])]
      exact h l hl (by simp [k])

theorem stepFresh {c : Cfg} {s : State} (i : Inv c s) (yes : c.renews = true) (f : Fresh c s)
    (e : Event) (q : quiet c e) : Fresh c (step c s e) := by
  have same : ∀ g x, holds s g = true → s.closed g = false → Current c s g x →
      s.closed g = false ∧ Current c s g x := fun _ _ _ o k => ⟨o, k⟩
  cases e with
  | turnStart => exact q.elim
  | turnEnd => exact q.elim
  | stopTool g => exact q.elim
  | release => exact q.elim
  | checkout => exact f
  | start =>
    simp only [step]; split
    · rename_i h
      exact renewFresh i yes _ f (by simp) (by simp [h])
    · exact f
  | hook =>
    simp only [step]; split
    · exact freshKeep f rfl rfl rfl rfl same (fun h => h)
    · exact f
  | enter =>
    simp only [step]; split
    · rename_i live n h
      split
      · exact f
      cases live with
      | false => simp [Fresh, h] at f
      | true =>
        obtain ⟨g, hc, o, _⟩ : ∃ g, s.cat = some g ∧ s.closed g = false ∧ Current c s g s.exts := by
          simpa [Fresh, h, f.1] using f
        simp [admit, yes, heldClosed, hc, o, Fresh, f.1]
    · exact f
  | refuse =>
    simp only [step]; split
    · exact ⟨f.1, trivial⟩
    · exact f
  | after ok =>
    simp only [step]; repeat' split
    all_goals first
      | exact f
      | exact freshKeep f rfl rfl rfl rfl same (fun h => h)
  | leave =>
    simp only [step]; split
    · rename_i n h
      split
      · obtain ⟨g, hc, o, _⟩ : ∃ g, s.cat = some g ∧ s.closed g = false ∧ Current c s g s.exts := by
          simpa [Fresh, h, f.1] using f
        simp [leaveTry, heldClosed, hc, o, Fresh, f.1]
      · exact f
    · exact f
  | blockEnd =>
    simp only [step]; split
    · rename_i h
      exact renewFresh (doneInv i []) yes _ f (by simp) (by simp [h])
    · exact ⟨f.1, trivial⟩
    · exact f
  | cancel => simp only [step]; split <;> exact ⟨f.1, trivial⟩
  | factsDone =>
    simp only [step]; split
    · rename_i p g x h
      obtain ⟨o, k⟩ : s.closed g = false ∧ Current c s g x := by
        simpa [Fresh, h, f.1] using f
      cases p with
      | start => exact ⟨f.1, by simp [arm, settled]⟩
      | before n => exact ⟨f.1, g, rfl, o, k⟩
      | after n => exact ⟨f.1, g, rfl, o, k⟩
    · exact f
  | review sid =>
    refine freshKeep f rfl rfl rfl rfl same ?_
    intro h x hx ht
    obtain ⟨l, hl, rfl⟩ := List.mem_map.mp hx
    split
    · rename_i k; rw [if_pos k] at ht; exact h l hl ht
    · rename_i k; rw [if_neg k] at ht; exact h l hl ht
  | loadDone sid bad ok =>
    simp only [step]; split
    · rename_i l hl
      have mem := List.mem_of_find?_eq_some hl
      have hs : l.sid = sid := by simpa using List.find?_some hl
      cases ht : l.turn with
      | none =>
        refine freshKeep f ?_ ?_ ?_ ?_ (fun g x _ o k => ⟨?_, finishCurrent k l bad ok⟩) ?_
        · cases ok <;> simp [finishLoad, pushRow, ht]
        · cases ok <;> simp [finishLoad, pushRow, ht]
        · cases ok <;> simp [finishLoad, pushRow, ht]
        · cases ok <;> simp [finishLoad, pushRow, ht]
        · obtain ⟨r, hr, rfl, _⟩ := k
          exact finishOpen o (i.1.low r hr) l bad ok
        · intro h x hx
          refine h x ?_
          cases ok <;> simp only [finishLoad, pushRow, ht, Bool.false_eq_true, if_false, if_true] at hx <;>
            exact (List.mem_filter.mp hx).1
      | some p =>
        have m := i.2.mine l mem p ht
        have : ok = true := q (hs ▸ m.1)
        subst this
        obtain ⟨le, f⟩ := f
        rw [m.2.2] at f
        have alive := f l mem (by simp [ht])
        simp only [finishLoad, if_true, ht]
        refine ⟨le, ?_, _, List.mem_cons_self, rfl, m.1, m.2.1, rfl⟩
        simp [pushRow, stillborn, alive, freshId i.1]
    · exact f
  | envLoad sid sub =>
    simp only [step]; split
    · exact f
    · unfold beginLoad; split
      · exact f
      · have d := dropFresh i.1 f (discards s sid sub) (by
          intro r _ h e1 e2
          rcases q with k | ⟨k, k'⟩
          · have : ¬ c.sid = sid := fun h => k h.symm
            simp [discards, clash, e1, this]
          · have : ¬ c.sub = sub := fun h => k' (by rw [h])
            simp [discards, clash, h, e2, this, k])
        refine freshKeep d rfl rfl rfl rfl (fun _ _ _ o k => ⟨o, k⟩) ?_
        intro h l hl ht
        rcases List.mem_cons.mp hl with rfl | hm
        · rfl
        · exact h l hm ht
  | stopSession sid =>
    have n : ¬ c.sid = sid := fun h => q h.symm
    exact stopFresh i f _ _ (fun r _ e _ => by simp [e, n]) (fun l _ e _ => by simp [e, n])
  | stopCatalog root =>
    cases root with
    | none => exact absurd rfl q.1
    | some p =>
      have n : ¬ c.sub.root = some p := fun h => q.2 h.symm
      exact stopFresh i f _ _ (fun r _ _ e => by simp [e, n]) (fun l _ _ e => by simp [e, n])
  | reloadSession sid =>
    simp only [step]; split
    · exact f
    · have n : ¬ c.sid = sid := fun h => q h.symm
      exact dropFresh i.1 f _ (fun r _ _ e _ => by simp [e, n])
  | reloadCatalog root =>
    simp only [step]; split
    · cases root with
      | none => exact absurd rfl q.1
      | some p =>
        have n : ¬ c.sub.root = some p := fun h => q.2 h.symm
        exact dropFresh i.1 f _ (fun r _ _ _ e => by simp [e, n])
    · exact f
  | reap v =>
    simp only [step]; split
    · exact dropFresh i.1 f _ (fun r _ h _ _ => by simp [h])
    · exact f
  | crash g =>
    simp only [step, setLiveMark]
    exact freshKeep f rfl rfl rfl rfl (fun _ _ _ o k => ⟨o, markCurrent rfl k⟩) (fun h => h)
  | restart g =>
    simp only [step]; split
    · exact f
    · rw [setLiveMark]
      exact freshKeep f rfl rfl rfl rfl (fun _ _ _ o k => ⟨o, markCurrent rfl k⟩) (fun h => h)
  | pin h => exact freshKeep f rfl rfl rfl rfl same (fun h => h)
  | revoke e => exact freshKeep f rfl rfl rfl rfl same (fun h => h)
  | install e => exact freshKeep f rfl rfl rfl rfl same (fun h => h)

theorem runFresh {c : Cfg} (yes : c.renews = true) (es : List Event) : ∀ {s : State},
    Inv c s → Fresh c s → (∀ e ∈ es, quiet c e) → Fresh c (run c s es) := by
  induction es with
  | nil => exact fun _ f _ => f
  | cons e es ih =>
    exact fun i f q => ih (stepInv i e) (stepFresh i yes f e (q e (by simp)))
      (fun x hx => q x (List.mem_cons_of_mem _ hx))

/-- The turn is between two renews and its session is not released. The scope
    that it holds can be closed, or missing because the first load failed. -/
def Between (s : State) : Prop :=
  (s.phase = .idle ∨ ∃ h, s.phase = .running h) ∧ s.released = false

theorem betweenFresh {c : Cfg} {s : State} (h : Between s) : Fresh c s := by
  obtain ⟨p | ⟨b, p⟩, l⟩ := h <;> exact ⟨l, by rw [p]; trivial⟩

/-- 2 and 3. `pre` is any history: reloads, stops, cancels and failures at any
    await. From a point between two renews, while only quiet events come, each
    hook dispatch uses the one kept scope of its key, open and with its full set. -/
theorem dispatchCurrent (c : Cfg) (yes : c.renews = true) (a : List Nat) (pre es : List Event)
    (mid : Between (run c (initial a) pre)) (q : ∀ e ∈ es, quiet c e)
    (d : dispatching (run c (initial a) (pre ++ es))) :
    let s := run c (initial a) (pre ++ es)
    ∃ r ∈ s.rows, s.cat = some r.id ∧ s.closed r.id = false ∧ r.sid = c.sid ∧ r.sub = c.sub ∧
      used s = r.exts ∧ ∀ o ∈ s.rows, o.sid = c.sid → o.sub = c.sub → o = r := by
  have f := runFresh yes es (reachable c a pre) (betweenFresh mid) q
  rw [← runAppend] at f
  have one := oneOpen c a (pre ++ es)
  generalize run c (initial a) (pre ++ es) = s at *
  obtain ⟨g, hc, o, r, hr, rfl, e2, e3, e4⟩ :
      ∃ g, s.cat = some g ∧ s.closed g = false ∧ Current c s g s.exts := by
    rcases d with ⟨n, d⟩ | ⟨n, d⟩ <;> simpa [Fresh, d, f.1] using f
  refine ⟨r, hr, hc, o, e2, e3, by simp [used, heldClosed, hc, o, e4], ?_⟩
  intro x hx h1 h2
  exact one x r hx hr (h1.trans e2.symm) (.inl (h2.trans e3.symm))

/-- The same read backwards: a dispatch from a closed or missing scope needs an event that
    is not quiet after the last point between two renews. -/
theorem windowNeedsInterference (c : Cfg) (yes : c.renews = true) (a : List Nat)
    (pre es : List Event) (mid : Between (run c (initial a) pre))
    (d : dispatching (run c (initial a) (pre ++ es)))
    (bad : heldClosed (run c (initial a) (pre ++ es)) = true) : ∃ e ∈ es, ¬ quiet c e := by
  apply Classical.byContradiction
  intro n
  obtain ⟨r, _, hc, o, _⟩ := dispatchCurrent c yes a pre es mid
    (fun e he => Classical.byContradiction fun h => n ⟨e, he, h⟩) d
  simp [heldClosed, hc, o] at bad

theorem hooksThenRun (c : Cfg) (yes : c.renews = true) (n : Nat) : ∀ (k : Nat) (s : State),
    s.todo.length = k → s.phase = .ready true n → heldClosed s = false →
    ∃ h, (run c s (List.replicate k .hook ++ [.enter])).phase = .running h
  | 0, s, len, ph, o => by
    have : s.todo = [] := List.eq_nil_of_length_eq_zero len
    exact ⟨_, by simp only [List.replicate, List.nil_append, run, List.foldl_cons, List.foldl_nil,
      step, ph, this, admit, yes, o]; rfl⟩
  | k + 1, s, len, ph, o => by
    cases td : s.todo with
    | nil => simp [td] at len
    | cons e rest =>
      have st : step c s .hook = { s with todo := rest, asked := (e, !heldClosed s) :: s.asked } := by
        simp only [step, ph, td]
      have := hooksThenRun c yes n k (step c s .hook) (by rw [st]; simpa [td] using len)
        (by rw [st]; exact ph) (by rw [st]; exact o)
      simpa [List.replicate, run] using this

/-- 3, the bound. After any history, with the session gate free and a load that
    succeeds, three steps of the turn renew its scope, and then one step for each
    before-hook and one check admit the block. A step that is not needed does
    nothing. No retry is used. -/
theorem nextBlockRuns (c : Cfg) (yes : c.renews = true) (a : List Nat) (pre : List Event)
    (bad : List Nat) (mid : Between (run c (initial a) pre))
    (idle : (run c (initial a) pre).phase = .idle)
    (free : locked (run c (initial a) pre) c.sid = false) :
    let s := run c (initial a) (pre ++ [.start, .loadDone c.sid bad true, .factsDone])
    s.phase = .ready true 0 ∧ heldClosed s = false ∧
      ∃ h, (run c s (List.replicate s.todo.length .hook ++ [.enter])).phase = .running h := by
  have ph : (run c (initial a) (pre ++ [.start, .loadDone c.sid bad true, .factsDone])).phase =
      .ready true 0 := by
    rw [runAppend]
    have kept := mid.2
    generalize run c (initial a) pre = s at *
    have none : s.loads.find? (fun l => l.sid == c.sid) = none :=
      List.find?_eq_none.mpr (by simpa using unlocked free)
    simp only [run, List.foldl_cons, List.foldl_nil]
    have first : step c s .start = renew c s (.before 0) := by simp [step, idle]
    rw [first]
    unfold renew
    split
    · rw [if_neg (by simp [kept]), if_neg (by simp [free])]
      unfold beginLoad
      split <;> simp [step, none, finishLoad, pushRow, settled, arm]
    · simp [step, none, settled, arm]
  obtain ⟨r, _, hc, o, _⟩ := dispatchCurrent c yes a pre _ mid (by simp [quiet]) (.inl ⟨0, ph⟩)
  have k : heldClosed (run c (initial a) (pre ++ [.start, .loadDone c.sid bad true, .factsDone])) =
      false := by simp [heldClosed, hc, o]
  exact ⟨ph, k, hooksThenRun c yes 0 _ _ rfl ph k⟩

/- 4. A revoked extension. -/

/-- No place that this turn can load from names `e`. -/
def Clean (c : Cfg) (e : Nat) (s : State) : Prop :=
  e ∉ s.approved ∧
  (∀ r ∈ s.rows, r.sid = c.sid → r.sub = c.sub → e ∉ r.exts) ∧
  (∀ l ∈ s.loads, l.sid = c.sid → l.sub = c.sub → e ∉ l.snap)

theorem dropClean {c : Cfg} {e : Nat} {s : State} (h : Clean c e s) (p : Row → Bool) :
    Clean c e (drop s p) :=
  ⟨h.1, fun r hr => h.2.1 r ((dropMem s p r).mp hr).1, h.2.2⟩

theorem beginClean {c : Cfg} {e : Nat} {s : State} (h : Clean c e s) (sid : Nat) (sub : Sub)
    (turn : Option Purpose) : Clean c e (beginLoad s sid sub turn) := by
  unfold beginLoad
  split
  · split <;> exact h
  · refine ⟨h.1, (dropClean h _).2.1, ?_⟩
    intro l hl a b
    rcases List.mem_cons.mp hl with rfl | hm
    · exact h.1
    · exact h.2.2 l hm a b

theorem renewClean {c : Cfg} {e : Nat} {s : State} (h : Clean c e s) (p : Purpose) :
    Clean c e (renew c s p) := by
  unfold renew
  repeat' split
  all_goals first
    | exact h
    | exact beginClean h _ _ _

theorem finishClean {c : Cfg} {e : Nat} {s : State} (h : Clean c e s) (l : Load)
    (hl : l ∈ s.loads) (bad : List Nat) (ok : Bool) : Clean c e (finishLoad s l bad ok) := by
  have loads : ∀ x ∈ s.loads.filter (fun x => x.sid != l.sid), x.sid = c.sid → x.sub = c.sub →
      e ∉ x.snap := fun x hx => h.2.2 x (List.mem_filter.mp hx).1
  have rows : ∀ r ∈ (pushRow s l bad).rows, r.sid = c.sid → r.sub = c.sub → e ∉ r.exts := by
    intro r hr a b
    rcases List.mem_cons.mp hr with rfl | hr
    · exact fun m => h.2.2 l hl a b (List.mem_filter.mp m).1
    · exact h.2.1 r hr a b
  unfold finishLoad
  cases ok <;> simp only [Bool.false_eq_true, if_false, if_true] <;> split
  all_goals first
    | exact ⟨h.1, h.2.1, loads⟩
    | exact ⟨h.1, rows, loads⟩

theorem markClean {c : Cfg} {e : Nat} {s : State} (h : Clean c e s) (f : Row → Bool) :
    ∀ r ∈ mark s f, r.sid = c.sid → r.sub = c.sub → e ∉ r.exts := by
  intro q hq
  obtain ⟨r, hr, rfl⟩ := List.mem_map.mp hq
  exact h.2.1 r hr

theorem stopClean {c : Cfg} {e : Nat} {s : State} (h : Clean c e s) (p : Row → Bool)
    (q : Load → Bool) : Clean c e (stop s p q) := by
  refine ⟨h.1, by rw [stopMark]; exact markClean h _, ?_⟩
  intro x hx
  obtain ⟨l, hl, rfl⟩ := List.mem_map.mp hx
  split <;> exact h.2.2 l hl

theorem stepClean {c : Cfg} {e : Nat} {s : State} (h : Clean c e s) (ev : Event)
    (no : ev ≠ .install e) : Clean c e (step c s ev) := by
  cases ev with
  | install x =>
    refine ⟨?_, h.2⟩
    intro m
    rcases List.mem_cons.mp m with rfl | m
    · exact no rfl
    · exact h.1 m
  | revoke x => exact ⟨fun m => h.1 (List.mem_filter.mp m).1, h.2⟩
  | review sid =>
    refine ⟨h.1, h.2.1, ?_⟩
    intro q hq
    obtain ⟨l, hl, rfl⟩ := List.mem_map.mp hq
    split
    · exact fun _ _ => h.1
    · exact h.2.2 l hl
  | crash g => simp only [step, setLiveMark]; exact ⟨h.1, markClean h _, h.2.2⟩
  | restart g =>
    simp only [step]; split
    · exact h
    · rw [setLiveMark]; exact ⟨h.1, markClean h _, h.2.2⟩
  | loadDone sid bad ok =>
    simp only [step]; split
    · rename_i l hl; exact finishClean h l (List.mem_of_find?_eq_some hl) bad ok
    · exact h
  | cancel =>
    simp only [step]
    split <;> exact ⟨h.1, h.2.1, fun l hl => h.2.2 l (List.mem_filter.mp hl).1⟩
  | turnStart =>
    simp only [step]; split
    · exact beginClean (s := { s with cat := none, exts := [], released := false }) h _ _ _
    · exact h
  | blockEnd =>
    simp only [step]; split
    · exact renewClean (s := { s with done := [] }) h _
    · exact h
    · exact h
  | _ =>
    simp only [step, admit, leaveTry]
    repeat' split
    all_goals first
      | exact h
      | exact dropClean h _
      | exact stopClean h _ _
      | exact renewClean h _
      | exact beginClean h _ _ _

theorem runClean {c : Cfg} {e : Nat} (es : List Event) : ∀ {s : State}, Clean c e s →
    (∀ ev ∈ es, ev ≠ .install e) → Clean c e (run c s es) := by
  induction es with
  | nil => exact fun h _ => h
  | cons x xs ih =>
    exact fun h no => ih (stepClean h x (no x (by simp)))
      (fun y hy => no y (List.mem_cons_of_mem _ hy))

theorem cleanUsed {c : Cfg} {e : Nat} {s : State} (i : Inv c s) (h : Clean c e s) : e ∉ used s := by
  unfold used
  split
  · simp
  · rename_i n
    cases hc : s.cat with
    | none => simp [i.2.bare hc]
    | some g =>
      simp only [heldClosed, hc] at n
      obtain ⟨r, hr, _, e2, e3, e4⟩ := (i.2.held g hc).resolve_left n
      exact e4 ▸ h.2.1 r hr e2 e3

/-- The reload got its locks and drops the rows. Until then it waits. -/
def granted (s : State) : Event → Prop
  | .reloadSession sid => locked s sid = false
  | .reloadCatalog _ => s.loads = []
  | _ => False

theorem beginApproved (s : State) (sid : Nat) (sub : Sub) (t : Option Purpose) :
    (beginLoad s sid sub t).approved = s.approved := by
  unfold beginLoad; split
  · split <;> rfl
  · rfl

theorem renewApproved (c : Cfg) (s : State) (p : Purpose) :
    (renew c s p).approved = s.approved := by
  unfold renew
  repeat' split
  all_goals first
    | rfl
    | exact beginApproved _ _ _ _

theorem stayRevoked {c : Cfg} {e : Nat} (es : List Event) : ∀ {s : State}, e ∉ s.approved →
    (∀ ev ∈ es, ev ≠ .install e) → e ∉ (run c s es).approved := by
  have finishes : ∀ s l bad ok, (finishLoad s l bad ok).approved = s.approved := by
    intro s l bad ok; unfold finishLoad
    cases ok <;> simp only [Bool.false_eq_true, if_false, if_true] <;> split <;> rfl
  induction es with
  | nil => exact fun h _ => h
  | cons x xs ih =>
    intro s h no
    refine ih ?_ (fun y hy => no y (List.mem_cons_of_mem _ hy))
    have nx := no x (by simp)
    cases x with
    | install y =>
      intro m
      rcases List.mem_cons.mp m with rfl | m
      · exact nx rfl
      · exact h m
    | revoke y => exact fun m => h (List.mem_filter.mp m).1
    | _ =>
      simp only [step, setLive, admit, leaveTry]
      repeat' split
      all_goals first
        | exact h
        | (rw [renewApproved]; exact h)
        | (rw [beginApproved]; exact h)
        | (rw [finishes]; exact h)

/-- Revoke `e`, then a reload that covers the turn and got its locks. From then
    on no hook and no tool that the turn uses reaches `e`, until `e` is installed
    again: no window, no exception for loads, cancels or other callers. -/
theorem revokedNeverUsed (c : Cfg) (a : List Nat) (e : Nat) (reload : Event)
    (pre mid es : List Event) (cov : covers c reload)
    (got : granted (run c (initial a) (pre ++ [.revoke e] ++ mid)) reload)
    (noMid : ∀ ev ∈ mid, ev ≠ .install e) (noEs : ∀ ev ∈ es, ev ≠ .install e) :
    e ∉ used (run c (initial a) (pre ++ [.revoke e] ++ mid ++ [reload] ++ es)) := by
  have i := reachable c a (pre ++ [.revoke e] ++ mid ++ [reload] ++ es)
  refine cleanUsed i ?_
  rw [runAppend, runAppend]
  refine runClean es ?_ noEs
  have gone : e ∉ (run c (initial a) (pre ++ [.revoke e] ++ mid)).approved := by
    rw [runAppend, runAppend]
    exact stayRevoked mid (by simp [run, step]) noMid
  generalize run c (initial a) (pre ++ [.revoke e] ++ mid) = s at *
  change Clean c e (step c s reload)
  cases reload with
  | reloadSession sid =>
    cases (cov : sid = c.sid)
    have free : locked s c.sid = false := got
    simp only [step, free, Bool.false_eq_true, if_false]
    refine ⟨gone, ?_, fun l hl h => absurd h (unlocked free l hl)⟩
    intro r hr h
    have := ((dropMem s _ r).mp hr).2
    simp [h] at this
  | reloadCatalog root =>
    have none : s.loads = [] := got
    simp only [step, none, List.isEmpty_nil, if_true]
    refine ⟨gone, ?_, fun l hl => by simp [drop, none] at hl⟩
    intro r hr _ h
    have := ((dropMem s _ r).mp hr).2
    rcases cov with k | k <;> simp [h, k] at this
  | _ => exact got.elim

/- 5. A turn that never renews never recovers. -/

/-- Phases of a turn that runs and that does not await a load. -/
def active : Phase → Prop
  | .idle | .ready _ _ | .running _ | .readyAfter _ => True
  | _ => False

/-- Without a renew the turn keeps what it has. -/
theorem stuck (c : Cfg) (es : List Event) : ∀ s : State, Inv c s → active s.phase →
    c.renews = false → (∀ e ∈ es, e ≠ .turnEnd) →
    active (run c s es).phase ∧ (run c s es).cat = s.cat := by
  induction es with
  | nil => exact fun s _ h _ _ => ⟨h, rfl⟩
  | cons e es ih =>
    intro s i h stay no
    have skip : ∀ s p, renew c s p = arm c s p := by
      intro s p
      simp [renew, stay]
    have one : active (step c s e).phase ∧ (step c s e).cat = s.cat := by
      cases e with
      | turnEnd => exact absurd rfl (no _ (by simp))
      | turnStart =>
        simp only [step]; split
        · rename_i k; simp [k.1, active] at h
        · exact ⟨h, rfl⟩
      | start => simp only [step, skip]; split <;> simp_all [active, settled, arm]
      | blockEnd => simp only [step, skip]; split <;> simp_all [active, settled, arm]
      | enter =>
        simp only [step, admit, skip]
        repeat' split
        all_goals first
          | exact ⟨h, rfl⟩
          | exact ⟨trivial, rfl⟩
      | leave =>
        simp only [step, leaveTry, stay]; split
        · split
          · exact ⟨trivial, rfl⟩
          · exact ⟨h, rfl⟩
        · exact ⟨h, rfl⟩
      | factsDone =>
        simp only [step]; split
        · rename_i k; simp [k, active] at h
        · exact ⟨h, rfl⟩
      | cancel =>
        simp only [step]; split
        · rename_i k
          cases hp : s.phase <;> simp_all [active, starting]
        · exact ⟨trivial, rfl⟩
      | loadDone sid bad ok =>
        simp only [step]; split
        · rename_i l hl
          cases ht : l.turn with
          | none => cases ok <;> simp [finishLoad, pushRow, ht, h]
          | some p =>
            have := (i.2.mine l (List.mem_of_find?_eq_some hl) p ht).2.2
            simp [this, active] at h
        · exact ⟨h, rfl⟩
      | envLoad sid sub =>
        simp only [step]; split
        · exact ⟨h, rfl⟩
        · unfold beginLoad; split <;> exact ⟨h, rfl⟩
      | _ =>
        simp only [step, setLive, drop, stop]
        repeat' split
        all_goals first
          | exact ⟨h, rfl⟩
          | exact ⟨h, trivial⟩
          | exact ⟨trivial, rfl⟩
          | exact ⟨trivial, trivial⟩
    have next := ih (step c s e) (stepInv i e) one.1 stay
      (fun x hx => no x (List.mem_cons_of_mem _ hx))
    exact ⟨next.1, next.2.trans one.2⟩

/-- A turn without `renew_scope`: a closed scope stays until the turn ends, so
    each later dispatch reaches no extension. -/
theorem oldNeverRecovers (c : Cfg) (old : c.renews = false) (a : List Nat) (pre es : List Event)
    (g : Nat) (on : active (run c (initial a) pre).phase)
    (held : (run c (initial a) pre).cat = some g) (shut : (run c (initial a) pre).closed g = true)
    (same : ∀ e ∈ es, e ≠ .turnEnd) : used (run c (initial a) (pre ++ es)) = [] := by
  have k := (stuck c es _ (reachable c a pre) on old same).2
  rw [runAppend]
  simp [used, heldClosed, k, held, closedForever c es _ g shut]

/-- A released session starts no load from a renew. -/
theorem releasedNeverLoads (c : Cfg) (s : State) (p : Purpose) (gone : s.released = true) :
    (renew c s p).loads = s.loads := by
  simp only [renew, gone, if_true]
  split <;> rfl

/- Traces. The turn is session 1. Extension 7 is a guard, 8 has only an
   after-hook, and 9 has only an after-hook that runs in the background. -/

def me (renews : Bool) : Cfg := ⟨1, ⟨some 1, 0⟩, renews, by decide, (· == 7),
  fun e => e == 8 || e == 9, (· == 9)⟩
def trace (renews : Bool) (a : List Nat) (es : List Event) : State := run (me renews) (initial a) es

/-- The turn starts and loads generation 0. -/
def boot : List Event := [.turnStart, .loadDone 1 [] true, .factsDone]
/-- `reload_session`: stop the workers, drop the rows, load again. -/
def reloaded : List Event :=
  [.stopSession 1, .reloadSession 1, .envLoad 1 ⟨some 1, 0⟩, .loadDone 1 [] true]

/-- 5. After one reload that loaded well, a turn without the renew dispatches from the closed
    scope 0 while scope 1 is open, and its block runs past the guard. -/
theorem oldOrphan :
    let s := trace false [7] (boot ++ reloaded ++ [.start])
    s.phase = .ready true 0 ∧ s.cat = some 0 ∧ s.closed 0 = true ∧ used s = [] ∧
      s.rows = [⟨1, 1, ⟨some 1, 0⟩, [7], true⟩] ∧
      (run (me false) s [.hook, .enter]).phase = .running true := by decide

/-- The same trace with the renew. An extension installed before it is there. -/
theorem newRecovers :
    let s := trace true [7] (boot ++ [.install 8] ++ reloaded ++ [.start, .factsDone])
    s.phase = .ready true 0 ∧ s.cat = some 1 ∧ s.closed 1 = false ∧ used s = [8, 7] := by decide

/-- The contract of a hook that fails: the worker stops, the scope stays open,
    and the block runs. The main theorem does not exclude this. -/
theorem crashedHookAdmits :
    let s := trace true [7] (boot ++ [.start, .crash 0, .hook])
    s.asked = [(7, true)] ∧ heldClosed s = false ∧
      (step (me true) s .enter).phase = .running true := by decide

/-- A before-hook can still be dispatched to a closed scope: a reload after the
    renew, while `evaluation_worker` or an earlier hook awaits. -/
theorem gapBeforeDispatch :
    let s := trace true [7] (boot ++ [.start, .stopSession 1])
    dispatching s ∧ s.cat = some 0 ∧ s.closed 0 = true ∧ used s = [] :=
  ⟨.inl ⟨0, by decide⟩, by decide⟩

/-- But that try does not admit the block. The next try uses the new scope. -/
theorem retryAfterWindow :
    let s := trace true [7] (boot ++ [.start, .stopSession 1, .hook, .enter,
      .loadDone 1 [] true, .factsDone])
    s.phase = .ready true 1 ∧ s.cat = some 1 ∧ used s = [7] := by decide

/-- A block runs, and its after-hooks start in generation 0. -/
def ranBlock : List Event := boot ++ [.start, .hook, .enter, .blockEnd]
/-- A reload of the session, then the check after the hooks and the next load. -/
def again : List Event :=
  [.stopSession 1, .reloadSession 1, .leave, .loadDone 1 [] true, .factsDone]

/-- A reload interrupts the after-hook 8 in the open scope 0. It runs again in
    scope 1, so its side effect can happen twice. -/
theorem interruptedRunsAgain :
    let s := trace true [7, 8] (ranBlock ++ [.after false])
    let t := run (me true) s (again ++ [.after true])
    s.asked = [(8, true)] ∧ s.cat = some 0 ∧ t.asked = [(8, true)] ∧ t.cat = some 1 ∧
      (step (me true) t .leave).phase = .idle := by decide

/-- It finished before the reload. The next try does not dispatch it again. -/
theorem finishedRunsOnce :
    let s := trace true [7, 8] (ranBlock ++ [.after true] ++ again ++ [.after true])
    s.phase = .readyAfter 1 ∧ s.asked = [] ∧ s.done = [8] := by decide

/-- The limit: a reload closes the scope in each of the four tries. The after-hook
    never finished and is lost. -/
theorem gapAfterHookBusy :
    let s := trace true [7, 8] (ranBlock ++ [.after false] ++ again ++ [.after false] ++ again ++
      [.after false] ++ again ++ [.after false, .stopSession 1])
    s.phase = .readyAfter 3 ∧ s.done = [] ∧ heldClosed s = true ∧
      (step (me true) s .leave).phase = .idle := by decide

/-- A reload during the hook 8. The background hook 9 does not start in the
    closed scope, and both run in the next one. -/
theorem closedStartsNothing :
    let s := trace true [7, 8, 9] (ranBlock ++ [.after false, .stopSession 1, .after true])
    let t := run (me true) s [.reloadSession 1, .leave, .loadDone 1 [] true, .factsDone,
      .after true, .after true]
    s.asked = [(8, true)] ∧ s.done = [] ∧ t.asked = [(9, true), (8, true)] ∧
      t.done = [9, 8] ∧ (step (me true) t .leave).phase = .idle := by decide

/-- A background hook is done when it starts. A reload after that can stop it
    (`used` is empty), and the next try does not run it again. -/
theorem gapAsyncAfterHookStopped :
    let s := trace true [7, 9] (ranBlock ++ [.after true, .stopSession 1])
    let t := run (me true) s [.reloadSession 1, .leave, .loadDone 1 [] true, .factsDone, .after true]
    s.asked = [(9, true)] ∧ used s = [] ∧ t.asked = [] ∧ t.done = [9] ∧
      (step (me true) t .leave).phase = .idle := by decide

/-- A reload after the final check, while `restore_secrets` or `review_step` awaits,
    is the same state: the hooks did run, and the tools of the block are closed.
    A reload inside a block: its tool calls reach nothing until the block ends.
    Then the after-hook runs in the new scope. -/
theorem gapInsideBlock :
    let s := trace true [7] (boot ++ [.start, .hook, .enter] ++ reloaded)
    let t := step (me true) (step (me true) s .blockEnd) .factsDone
    s.phase = .running true ∧ used s = [] ∧ t.phase = .readyAfter 0 ∧ used t = [7] := by decide

/-- A failed load after a reload refuses the block when the old set has a guard. -/
theorem failedLoadRefuses :
    (trace true [7] (boot ++ [.stopSession 1, .reloadSession 1, .start, .loadDone 1 [] false,
      .enter])).phase = .idle := by decide

/-- It does not when only the new set has one: the guard 7 was approved before
    the block, the load fails, and the block runs without it. -/
theorem gapNewGuardFailedLoad :
    let s := trace true [8] (boot ++ [.install 7, .stopSession 1, .reloadSession 1, .start,
      .loadDone 1 [] false, .enter])
    s.phase = .running false ∧ used s = [] ∧ 7 ∈ s.approved := by decide

/-- Nor when only the guard fails to load. The load as a whole succeeds, so the
    block runs in an open scope without its approved guard. -/
theorem gapGuardFailsAlone :
    let s := trace true [7, 8] (boot ++ [.stopSession 1, .reloadSession 1, .start,
      .loadDone 1 [7] true, .factsDone, .enter])
    s.phase = .running true ∧ heldClosed s = false ∧ used s = [8] ∧ 7 ∈ s.approved := by decide

/-- The first load of the turn fails. The next block loads again, and the guard
    runs before it. `dispatchCurrent` and `nextBlockRuns` cover this case too. -/
theorem startFailureRecovers :
    let s := trace true [7] [.turnStart, .loadDone 1 [] false, .start, .loadDone 1 [] true,
      .factsDone]
    s.phase = .ready true 0 ∧ s.cat = some 0 ∧ s.closed 0 = false ∧ used s = [7] ∧
      s.todo = [7] := by decide

/-- The limit: when the second load fails too, the turn knows no guard. The block
    runs without the approved one. The block after it tries again. -/
theorem gapStartFailsAgain :
    let s := trace true [7] [.turnStart, .loadDone 1 [] false, .start, .loadDone 1 [] false,
      .enter]
    s.phase = .running false ∧ used s = [] ∧ 7 ∈ s.approved ∧
      (run (me true) s [.blockEnd, .start]).phase = .load (.before 0) := by decide

/-- A block installs the first hook and reloads. No payload was kept, so the end
    of the block neither renews nor dispatches the new after-hook. -/
theorem gapLateAfterHook :
    let s := trace true [] (boot ++ [.start, .enter, .install 8] ++ reloaded ++ [.blockEnd])
    s.phase = .idle ∧ s.cat = some 0 ∧ s.closed 0 = true ∧
      s.rows = [⟨1, 1, ⟨some 1, 0⟩, [8], true⟩] := by decide

/-- A manual block takes a newer lease. After a reload the turn still renews. -/
theorem manualBlockKeepsRenewal :
    let s := trace true [7] (boot ++ [.checkout] ++ reloaded ++ [.start, .factsDone])
    s.phase = .ready true 0 ∧ s.cat = some 1 ∧ s.closed 1 = false ∧ used s = [7] := by decide

/-- After a release the turn loads nothing, and a block with a guard is refused. -/
theorem releasedRefuses :
    let s := trace true [7] (boot ++ [.release, .stopSession 1, .reloadSession 1, .start])
    s.phase = .ready false 0 ∧ s.loads = [] ∧ (step (me true) s .enter).phase = .idle := by decide

/-- No reload at all. A worker stops, and a command list replaces the scope. -/
theorem gapStoppedWorker :
    let s := trace true [7] (boot ++ [.start, .crash 0, .envLoad 1 ⟨some 1, 0⟩])
    dispatching s ∧ s.cat = some 0 ∧ s.closed 0 = true := ⟨.inl ⟨0, by decide⟩, by decide⟩

/-- Another caller with another root of the session does not close the held scope. -/
theorem otherRootCaller :
    let s := trace true [7] (boot ++ [.envLoad 1 ⟨some 2, 0⟩, .loadDone 1 [] true])
    s.closed 0 = false ∧ s.rows.map (·.id) = [1, 0] := by decide

/-- A reload of another root does not cover the turn: the revoked 7 stays in use. -/
theorem gapOtherRoot :
    let s := trace true [7] (boot ++ [.revoke 7, .stopCatalog (some 2), .reloadCatalog (some 2),
      .start])
    s.phase = .ready true 0 ∧ used s = [7] ∧ 7 ∉ s.approved := by decide

/-- Four reloads, one in each try, refuse the block. -/
theorem busyRefuses :
    let again : List Event := [.hook, .stopSession 1, .enter, .loadDone 1 [] true, .factsDone]
    let s := trace true [7] (boot ++ [.start] ++ again ++ again ++ again)
    s.phase = .ready true 3 ∧
      (run (me true) s [.hook, .stopSession 1, .enter]).phase = .idle := by decide

end ExtensionReload

#print axioms ExtensionReload.noBlockPastClosedHook
#print axioms ExtensionReload.afterHooksEnd
#print axioms ExtensionReload.closedTry
#print axioms ExtensionReload.afterNeedsOpen
#print axioms ExtensionReload.closedForever
#print axioms ExtensionReload.reusedIsOpen
#print axioms ExtensionReload.oneOpen
#print axioms ExtensionReload.noLeak
#print axioms ExtensionReload.onlyClosers
#print axioms ExtensionReload.admittedOpen
#print axioms ExtensionReload.openBefore
#print axioms ExtensionReload.dispatchCurrent
#print axioms ExtensionReload.windowNeedsInterference
#print axioms ExtensionReload.nextBlockRuns
#print axioms ExtensionReload.revokedNeverUsed
#print axioms ExtensionReload.oldNeverRecovers
#print axioms ExtensionReload.oldOrphan
#print axioms ExtensionReload.newRecovers
#print axioms ExtensionReload.retryAfterWindow
#print axioms ExtensionReload.failedLoadRefuses
#print axioms ExtensionReload.busyRefuses
#print axioms ExtensionReload.crashedHookAdmits
#print axioms ExtensionReload.startFailureRecovers
#print axioms ExtensionReload.manualBlockKeepsRenewal
#print axioms ExtensionReload.releasedNeverLoads
#print axioms ExtensionReload.releasedRefuses
#print axioms ExtensionReload.otherRootCaller
#print axioms ExtensionReload.interruptedRunsAgain
#print axioms ExtensionReload.finishedRunsOnce
#print axioms ExtensionReload.closedStartsNothing
#print axioms ExtensionReload.gapBeforeDispatch
#print axioms ExtensionReload.gapAfterHookBusy
#print axioms ExtensionReload.gapAsyncAfterHookStopped
#print axioms ExtensionReload.gapInsideBlock
#print axioms ExtensionReload.gapNewGuardFailedLoad
#print axioms ExtensionReload.gapGuardFailsAlone
#print axioms ExtensionReload.gapStartFailsAgain
#print axioms ExtensionReload.gapLateAfterHook
#print axioms ExtensionReload.gapStoppedWorker
#print axioms ExtensionReload.gapOtherRoot
