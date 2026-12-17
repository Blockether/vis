/- Lean 4.24.0, no dependencies. Run `lean Resources.lean`.
   Model of resources.rs. The local executor serializes select. A worker
   terminates by publishing or closing its channel. A reader cannot do either.
   Time is monotonic, in nanoseconds. This is a safety proof, not a bound on OS
   scheduling or a proof that the Rust compiler implements these transitions. -/
import Std

namespace ResourceCache

inductive Slot where
  | empty
  | running
  | ready (published : Nat)
  deriving DecidableEq

structure State where
  slot : Slot
  started : Nat
  finished : Nat

inductive Event where
  | read (now : Nat)
  | publish (now : Nat)
  | workerFailure
  | cancel
  | timeout

open Slot Event

def ttl : Nat := 2000000000

def starts (slot : Slot) (now : Nat) : Bool :=
  match slot with
  | empty => true
  | running => false
  | ready t => decide (ttl ≤ now - t)

def step (s : State) (e : Event) : State :=
  match e with
  | Event.read now => if starts s.slot now then
      { s with slot := running, started := s.started + 1 } else s
  | publish now => if s.slot = running then
      { s with slot := ready now, finished := s.finished + 1 } else s
  | workerFailure => if s.slot = running then
      { s with slot := empty, finished := s.finished + 1 } else s
  | cancel | timeout => s

def balanced (s : State) : Prop :=
  s.started = s.finished + if s.slot = running then 1 else 0

theorem preserves (s : State) (e : Event) (h : balanced s) : balanced (step s e) := by
  obtain ⟨slot, a, b⟩ := s
  cases e <;> cases slot <;> simp [balanced, step, starts] at * <;>
    first | assumption | omega | split <;> simp_all <;> omega

def initial : State := ⟨empty, 0, 0⟩

theorem invariant (events : List Event) : balanced (events.foldl step initial) := by
  suffices general : ∀ s, balanced s → balanced (events.foldl step s) from general initial rfl
  induction events with
  | nil => exact fun _ h => h
  | cons e es ih => exact fun s h => ih _ (preserves s e h)

theorem singleFlight (events : List Event) :
    let s := events.foldl step initial
    s.finished ≤ s.started ∧ s.started ≤ s.finished + 1 := by
  have h := invariant events
  unfold balanced at h
  dsimp
  split at h <;> omega

theorem fresh (s : State) (t now : Nat) (h : s.slot = ready t)
    (age : now - t < ttl) : step s (Event.read now) = s := by
  simp [step, h, starts, Nat.not_le.mpr age]

theorem expired (s : State) (t now : Nat) (h : s.slot = ready t)
    (age : ttl ≤ now - t) : (step s (Event.read now)).started = s.started + 1 := by
  simp [step, h, starts, age]

theorem clientsCannotRestart (s : State) (h : s.slot = running)
    (events : List Event) (clients : ∀ e ∈ events, e = cancel ∨ e = timeout ∨ ∃ t, e = Event.read t) :
    events.foldl step s = s := by
  induction events with
  | nil => rfl
  | cons e es ih =>
    have first : step s e = s := by
      rcases clients e (by simp) with rfl | rfl | ⟨t, rfl⟩ <;> simp [step, starts, h]
    rw [List.foldl_cons, first]
    exact ih fun e he => clients e (by simp [he])

-- A whole burst (including cancelled reads and timeouts) cannot refresh early.
theorem cachedBurst (s : State) (t : Nat) (h : s.slot = ready t)
    (events : List Event) (early : ∀ now, Event.read now ∈ events → now - t < ttl) :
    events.foldl step s = s := by
  induction events with
  | nil => rfl
  | cons e es ih =>
    have first : step s e = s := by
      cases e with
      | read now => exact fresh s t now h (early now (by simp))
      | _ => simp [step, h]
    rw [List.foldl_cons, first]
    exact ih fun now mem => early now (List.mem_cons_of_mem _ mem)

end ResourceCache

namespace ResourcePartition

-- A path lists a PID then its ancestors. Each PID has one parent after
-- deduplication. The gateway is a root too. Cutting incoming root edges
-- means a walk may reach an owner only through non-root descendants.
def reachable (root : Nat → Bool) (path : List Nat) (owner : Nat) : Prop :=
  ∃ below above, path = below ++ owner :: above ∧ root owner = true ∧
    ∀ pid ∈ below, root pid = false

theorem nearest (root : Nat → Bool) (path : List Nat) (owner : Nat)
    (h : reachable root path owner) : path.find? root = some owner := by
  obtain ⟨below, above, rfl, yes, no⟩ := h
  induction below with
  | nil => simp [yes]
  | cons pid rest ih =>
    have skip := no pid (by simp)
    simpa [skip] using ih (fun p mem => no p (List.mem_cons_of_mem _ mem))

theorem noDoubleCount (root : Nat → Bool) (path : List Nat) (a b : Nat)
    (ha : reachable root path a) (hb : reachable root path b) : a = b := by
  exact Option.some.inj ((nearest root path a ha).symm.trans (nearest root path b hb))

end ResourcePartition
