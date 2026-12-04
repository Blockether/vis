# Jail artifact acquisition

The current runtime store protects an acquired interpreter with a shared store lock
and a required directory claim. The separate jail provider does not load from that store.

## Current code

Engine paths start at `src/com/blockether/vis/internal`. Java paths start at
`src/java/com/blockether/vis/jail`.

| Model step | Code |
| --- | --- |
| Take the store lock, then resolve or install the runtime library | `python/runtime.clj:150–181`; `paths.clj:465–487` |
| Download, stage, move and check the cold library file | `python/runtime.clj:85–135,150–167` |
| Check the cached library file and require a process-lifetime claim before return | `python/runtime.clj:174–188`; `paths.clj:489–510` |
| Keep the current pin and latest version. Judge and delete an eligible tree under the same store lock. | `foundation/housekeeping.clj:350–370,403–411,695–717` |
| Bind one standalone jail provider in the process. Verify resource bytes, ABI and advertised fields. | `resources/vis-jail/release.json`; `JailProvider.java:60–105,108–134,149–157`; `Jail.java:65–92` |
| Start a managed process through that provider, not through the interpreter library | `sandbox/jail.clj:711–743`; `Jail.java:179–215` |

The earlier `ReturnHasLibrary` witness required the sweep to delete a selected
cached tree before the caller claimed it. The shared store lock prevents that
ordering. The caller does not return the path if the file check or claim fails.
A completed claim protects the tree after the store lock is released.

The PID is part of the archive name (`python/runtime.clj:157–163`). The
store lock lets only one caller in that process use the name at a time.
Each cleanup candidate in the model meets the age limit. Code tests age
only if a directory has no claim (`foundation/housekeeping.clj:372–386`).
A free claim does not need an age test. An in-use claim always blocks
deletion. For the old candidate, the model and code give the same result.

## PROPOSAL: standalone artifact

The current provider does not take a temporary store claim at load time.
The current spawn does not check policy receipts.

- Stage bytes outside the live store. Verify their digest against the expected
  digest before publish. Publish a complete, immutable tree. Reject bad bytes
  or lose staging without changing the selected tree.
- Store a passing receipt for exactly `(digest, platform, PolicyProfile)`.
  A different digest, platform, or profile does not satisfy an enabled policy.
- Selection and rollback change the next-start pointer and its backup, not any
  live process. Prepare a pointer change under the store lock. Commit both
  values or abort without a change. The start of a new gateway takes a
  provisional store claim before native loading. Load failure drops the claim
  and leaves no process pin. Load success transfers the claim to one
  `JailGeneration`. Required and optional symbols and all native handles use
  that same generation. A gateway can bind the library without a receipt;
  it cannot use it for an enabled policy without the exact passing receipt.
- Reject an unknown input key before it can reach the provider. For known
  fields, reject those outside the selected profile. The model checks these
  two guards independently.
- An enabled request can fail because no provider is bound, the provider load
  failed, or native spawn failed. Record that failure for the current request,
  then refuse it. A transition that tries an unconfined retry after one of
  these failures is not permitted. An explicitly disabled policy can use the
  native lifecycle path. It is not a fallback. The model checks the refusal,
  not its error text.
- Keep the selected digest, the rollback digest, and any digest claimed by a
  live process or load in progress. Pointer changes, start-time claim, and GC
  use one cross-process store lock. GC holds the lock from selection of its
  target through removal. Acquire the provisional claim in the same step as
  the selection read. Native loading runs outside the store lock, with the
  claim held. GC can run after the last claim ends; it does not depend on age.
- Clean up old resources using the new generation and the old `OwnerRecord`.
  A failed or interrupted sweep leaves the record. An old artifact does not
  have to stay installed for a later sweep.

## Bounds and assumptions

- Runtime store: two cold callers in one JVM and one in a different JVM,
  one old reader, one independent sweep, one pinned new tree and one eligible
  old tree. The cold and old-reader checks project separate transactions.
  Managed cleanup cannot reclaim the new tree. An external file loss can
  occur between the two cold file checks, but not after a claim. This tests
  the second check, not arbitrary external writes while a process uses a file.
- Standalone provider: two callers, one cache, three supported host examples,
  and one unsupported host. Each candidate has at most one bad check input.
  Resource SHA-256, ABI lookup and capability parsing are symbolic. The model
  does not parse real JSON, verify packages or open a native library.
- Proposal: two digests, two process incarnations, one owner record, one
  pending selection with one rollback slot, one staged candidate, and one
  current launch request at a time. A request has one input key. A sentinel
  stands for any unknown key; this is not a wire parser or a multi-key test.
  A run uses one platform and profile. Four initial pairs: Linux live,
  Linux live with signal scope, macOS live, and Windows copy-in. The model can
  have a receipt for any of the four pairs. It allows one symbolic digest to
  occur in more than one pair so the tuple checks are not vacuous.
- Receipt authenticity and correct probes are inputs to this model. It does
  not prove ABI, OS confinement, signature trust, receipt revocation, or how
  to bind a receipt to a probe suite version.
- Implementation obligations: publish the verified tree atomically; commit
  the selection and rollback pair atomically; use the same OS store lock in
  all claim and GC clients; transfer the provisional claim to the live pin
  without releasing it. The model splits lock acquisition, commit, and abort,
  but does not prove OS lock semantics or durability after power loss.
  A crash before commit leaves the old pair. A load failure leaves no pin.
  Native spawn failure and a request without a provider both refuse.
- This model checks top-level enabled policy. Inherited confinement and
  which callers request disabled policy are separate decisions. It does not
  use an environment flag as proof of confinement. Windows copy-in does not
  claim live-path or signal-scope support. Linux without a signal-scope
  receipt cannot satisfy a request for signal scope; other profiles need
  their own receipts.
- `JailOwnerReap` owns PID plus start-time checks and cleanup semantics. The
  proposal assumes the new provider can clean resources made by the old one
  with the stable owner record (`sandbox/jail.clj:242–273,292–334`). Check this
  compatibility with native probes on each platform. `ShellPtyHandles`,
  `McpStdio`, `WorkerLifecycle` and `JailEgress` own handle and policy use.
- Safety only. Stutter is allowed, including after failure. There is no claim
  that an install, restart, sweep, or GC must finish. There is no fairness.

## EveryState checks

Run `bin/check-tla --only JailArtifact` from Vis. No product test was run.

### Current runtime library store

`JailArtifact.cfg` passes exhaustively (13,428 distinct states). It checks
`BaselineTypeOK`, `OneProvisioner`, `NoJvmOverlap`, `ResolvedColdFileExists`,
`ColdReturnHasLibrary`, `ReturnHasLibrary`, `OldClaimKept` and
`ClaimedReturnHasLibrary`. A JVM monitor prevents an overlapping lock attempt
in one JVM. The exclusive file lock prevents another JVM from entering the
same store operation (`paths.clj:475–487`). `NoFinalFile` admits an invalid
resolution, but the independent claim-time check still refuses it. `NoClaimFile`
permits a return if the file disappears after resolution, before the claim.
Both mutants preserve the old-reader checks and the remaining cold actions.

| Mutant suffix | Expected failed invariant |
| --- | --- |
| `NoClaimFile` | `ColdReturnHasLibrary` |
| `NoFinalFile` | `ResolvedColdFileExists` |
| `NoJvmLock` | `NoJvmOverlap` |
| `NoOsLock` | `OneProvisioner` |
| `NoRequiredClaim` | `ReturnHasLibrary` |
| `NoResolveLock` | `OldClaimKept` |
| `NoSweepLock` | `OldClaimKept` |

### Current standalone provider

`JailArtifact.provider.cfg` passes exhaustively (185 distinct states).
The loader selects a supported host resource, verifies the library digest and
on Windows the helper digest, checks ABI, then validates the capability data
before binding it (`JailProvider.java:40–105,108–134,150–156`). The provider
cache only binds once. An unsupported requested field is refused. The config
checks `ProviderTypeOK` and the provider invariants below.

| Mutant suffix | Expected failed invariant |
| --- | --- |
| `SkipAbi` | `ProviderAbiChecked` |
| `SkipCapsPlatform` | `ProviderCapsMatch` |
| `SkipCapsPresence` | `ProviderCapsMatch` |
| `SkipCapsProfile` | `ProviderCapsMatch` |
| `SkipFieldBlank` | `ProviderFieldsValid` |
| `SkipFieldDuplicate` | `ProviderFieldsValid` |
| `SkipFieldType` | `ProviderFieldsValid` |
| `SkipFieldsList` | `ProviderFieldsValid` |
| `SkipHelperDigest` | `ProviderDigestsChecked` |
| `SkipHost` | `ProviderHostSupported` |
| `SkipLibraryDigest` | `ProviderDigestsChecked` |
| `SkipProviderCache` | `OneProviderBinding` |
| `SkipProviderMonitor` | `OneProviderLoader` |
| `SkipRequiredField` | `ProviderFieldSupported` |

### PROPOSAL checks only

`JailArtifact.adversarial.cfg` passes exhaustively (180,576 distinct states).
It checks `ProposedTypeOK` and the proposal invariants below. These 16
cases are not evidence about the current loader. `TornPointer` omits the
proposed backup write. The other cases change one proposed check or branch.

The cases below are in `faults/`.

| Case suffix | Expected failed invariant |
| --- | --- |
| `CollectClaimed` | `ClaimedKept` |
| `CollectRollback` | `RollbackKept` |
| `CollectSelected` | `SelectedKept` |
| `EarlyForget` | `OwnerRecordKept` |
| `Fallback` | `NoUnconfinedFallback` |
| `FallbackLoad` | `NoUnconfinedFallback` |
| `FallbackNative` | `NoUnconfinedFallback` |
| `NoDigest` | `DigestVerified` |
| `NoReceipt` | `ReceiptOnLaunch` |
| `NoRestart` | `OneJailGeneration` |
| `TornPointer` | `PointerPairCommitted` |
| `UnknownField` | `RefuseUnknownKey` |
| `UnsupportedField` | `RefuseUnsupported` |
| `WrongDigest` | `ReceiptOnLaunch` |
| `WrongPlatform` | `ReceiptOnLaunch` |
| `WrongProfile` | `ReceiptOnLaunch` |
