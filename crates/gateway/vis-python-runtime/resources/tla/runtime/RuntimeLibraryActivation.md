# Runtime library activation

This model describes the retired embedded runtime. See the [original code map and tests](https://github.com/Blockether/vis-python-runtime/blob/8e1001fb9945933be288611cc248972a0ff44d86/resources/tla/runtime/RuntimeLibraryActivation.md).

## Assumptions and bounds

The model has one JVM class loader, two valid library paths, and at most two
start requests. It combines each successful resolution and startup into one
action. It omits failed loads, failed startup, direct concurrent C startup calls,
and guest bytecode. `initCount` counts visits to the native startup body after the
entry check. It does not count CPython interpreter objects.

## Results

`RuntimeLibraryActivation.cfg` passes exhaustively in 14 states.

| Property | Rule | Mutant |
|---|---|---|
| `LibraryDoesNotSwitch` | Path configuration does not replace a published handle table. | `ignoreHandleCache` removes the handle table check. |
| `InitializeOnce` | A second start request does not enter the startup body. | `ignoreStartedOnInit` removes the started check at initialization. |
| `RunOnlyWhenStarted` | No execution enters a native operation before startup. | `ignoreStartedOnRun` removes the started check at execution. |
