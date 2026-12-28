import { useCallback, useEffect, useMemo, useRef, useState } from 'react';
import { onSettingChange } from '../../lib/gateway';
import type { RouterModel, RouterProvider, SessionModelPair, Setting } from '../../lib/wire.generated';
import { hasHardwarePointer } from '../../lib/pointer';
import { onWake } from '../../lib/wake';
import type { SessionParts } from './model';

/** The settings that the composer's response controls read. */
const SCOPED_RESPONSE_CONTROL_SETTINGS = [
  'reasoning_level',
  'verbosity',
  'codex_fast_mode',
  'reasoning_effort',
] as const;

const GLOBAL_RESPONSE_CONTROL_SETTINGS = ['simplified_thinking_modes'] as const;

const RESPONSE_CONTROL_SETTINGS = new Set<string>([...SCOPED_RESPONSE_CONTROL_SETTINGS, ...GLOBAL_RESPONSE_CONTROL_SETTINGS]);

type CycleControl = 'verbosity' | 'codex_fast_mode';

/** The writes of one slider in one session: one on its way, and the newest pick after it. */
type SliderWrites = {
  target: { scope: 'session'; target_id: string };
  next?: SliderPick;
};
type SliderPick = { setting: Setting; value: string; receive: (saved: Setting) => void };

/**
 * The rung of `options` that a turn sends for `wanted`, as Svar picks it: `wanted`
 * when the model offers it, else the strongest offered rung below it, else the
 * weakest. `ladder` orders every rung.
 */
function nearestRung(
  ladder: readonly string[],
  options: readonly string[],
  wanted: string,
): string | null {
  if (options.includes(wanted)) return wanted;
  const rank = ladder.indexOf(wanted);
  if (rank < 0 || options.length === 0) return null;
  const below = options.filter((option) => ladder.indexOf(option) < rank);
  return below[below.length - 1] ?? options[0];
}

/**
 * What the reasoning chip lists for `model`, as the TUI picker does. Simplified
 * thinking modes list `reasoning_level`. With them off, a model with exact rungs
 * lists those rungs through `reasoning_effort`, and `current` is the rung that the
 * next turn sends for the saved effort. A model without rungs keeps the modes.
 */
function reasoningChoices(
  model: RouterModel | undefined,
  level: Setting | null,
  effort: Setting | null,
  simplified: Setting | null,
): {
  setting: Setting;
  choices: readonly string[];
  current: string | null;
} | null {
  const options = model?.reasoning_effort_options ?? [];
  if (simplified?.enabled === false && effort && options.length > 0) {
    const wanted = typeof effort.value === 'string' ? effort.value : null;
    return {
      setting: effort,
      choices: options,
      current: wanted === null ? null : nearestRung(effort.choices ?? [], options, wanted),
    };
  }
  const choices = level?.choices ?? [];
  if (!level || choices.length === 0) return null;
  return {
    setting: level,
    choices,
    current: typeof level.value === 'string' ? level.value : null,
  };
}

export function useModelPreferences({
  route: { client, sid },
  draft: { composerRef },
}: Pick<SessionParts, 'route' | 'draft'>) {
  // The session's provider/model pick. Seeded from the client's snapshot so the
  // header chip names the model on the FIRST frame instead of reading "model"
  // until the gateway answers, then written through by authoritative events and picks.
  const [modelPref, setModelPref] = useState<SessionModelPair>(() =>
    client.cachedSessionModel(sid),
  );
  // An initial GET may finish after a gateway model event. The revision makes that
  // older read observational only instead of letting it roll the session backward.
  const modelPrefRevisionRef = useRef(0);
  const commitModelPref = useCallback((pref: SessionModelPair) => {
    modelPrefRevisionRef.current += 1;
    setModelPref(pref);
  }, []);
  const [routerOpen, setRouterOpen] = useState(false);
  const [routerAnchor, setRouterAnchor] = useState<HTMLElement | null>(null);
  const modelSelection = useRef<{ start: number; end: number } | null>(null);
  const closeRouter = () => {
    setRouterOpen(false);
    const selection = modelSelection.current;
    modelSelection.current = null;
    const editor = composerRef.current;
    // On a phone, focus outside a tap brings no keyboard, but the app makes room for one
    // and jumps. The next tap on the draft brings both.
    if (editor && selection && hasHardwarePointer()) {
      editor.focus({ preventScroll: true });
      editor.setSelectionRange(selection.start, selection.end);
    }
  };
  const openRouter = (anchor: HTMLElement | null) => {
    // Preserve the selection across the keyboard dismissal on iOS.
    const editor = composerRef.current;
    modelSelection.current = editor && editor.ownerDocument.activeElement === editor
      ? { start: editor.selectionStart, end: editor.selectionEnd }
      : null;
    editor?.blur();
    setRouterAnchor(anchor);
    setRouterOpen(true);
  };

  return {
    modelPref, setModelPref, modelPrefRevisionRef, commitModelPref, routerOpen, setRouterOpen,
    routerAnchor, setRouterAnchor, closeRouter, openRouter,
  };
}

export function useResponseSettings({
  route: { client, sid, fresh },
  turnState: { connected },
  draftAttachments: { setComposerNotice },
}: Pick<SessionParts, 'route' | 'turnState' | 'draftAttachments'>) {
  // The default route of THIS session, shown when it pins nothing: a project
  // `.vis/config.yml` overlay can set it. Same seed: resolving the gateway
  // default costs a `/v1/router` probe on a cold daemon.
  const [defaultPref, setDefaultPref] = useState<SessionModelPair>(() =>
    client.cachedDefaultModel(sid),
  );
  const [modelFleet, setModelFleet] = useState<RouterProvider[] | null>(() =>
    client.cachedRouter(),
  );

  // Reasoning effort is the other per-turn dial you change mid-session, so it
  // rides the composer footer right next to the model chip — it is the ONLY
  // control for it (the model picker deliberately has none). The gateway keeps
  // it out of `/v1/settings` (`:settings? false`) because each channel owns its
  // own control.
  // A cycle belongs to this visit, even if another machine uses the same session id.
  const visit = useMemo(() => ({ client, target: { scope: 'session' as const, target_id: sid } }), [client, sid]);
  const settingsTarget = visit.target;
  const activeSettingsTarget = useRef<typeof settingsTarget | null>(null);
  const [pendingCycles, setPendingCycles] = useState<Partial<Record<CycleControl, {
    target: typeof settingsTarget;
    value: string | undefined;
  }>>>({});
  const verbosityCycle = pendingCycles.verbosity?.target === settingsTarget ? pendingCycles.verbosity : undefined;
  const speedCycle = pendingCycles.codex_fast_mode?.target === settingsTarget ? pendingCycles.codex_fast_mode : undefined;
  const [settingsOpen, setSettingsOpen] = useState(false);
  const creation = useMemo(() => fresh ? client.cachedCreationControls(sid) : null, [client, fresh, sid]);
  const [reasoning, setReasoning] = useState<Setting | null>(() =>
    creation?.settings.reasoning_level ?? client.cachedSetting('reasoning_level', settingsTarget),
  );
  const [pendingReasoning, setPendingReasoning] = useState<{ target: typeof settingsTarget; level: string | null }>();
  const sliderWrites = useRef(new Map<'reasoning' | CycleControl, SliderWrites>());
  const reasoningBusy = pendingReasoning?.target === settingsTarget;
  const pendingLevel = reasoningBusy ? pendingReasoning.level : null;
  // With simplified thinking modes off, the chip lists the model's exact levels and
  // saves the pick in `reasoning_effort`.
  const [reasoningEffort, setReasoningEffort] = useState<Setting | null>(() =>
    creation?.settings.reasoning_effort ?? client.cachedSetting('reasoning_effort', settingsTarget),
  );
  // Only the gateway sets simplified thinking modes, so a session reads the global row.
  const [simplifiedThinking, setSimplifiedThinking] = useState<Setting | null>(() =>
    creation?.settings.simplified_thinking_modes ?? client.cachedSetting('simplified_thinking_modes'),
  );
  const [verbosity, setVerbosity] = useState<Setting | null>(() =>
    creation?.settings.verbosity ?? client.cachedSetting('verbosity', settingsTarget),
  );
  const [codexSpeed, setCodexSpeed] = useState<Setting | null>(() =>
    creation?.settings.codex_fast_mode ?? client.cachedSetting('codex_fast_mode', settingsTarget),
  );
  // Switch writes in flight, by setting id. The screen applies their answers itself, so
  // their change notice does not read every control again.
  const ownSwitchWrites = useRef(new Map<string, number>());
  // The latest tap of each switch. Only its answer replaces what the switch shows.
  const switchTaps = useRef(new Map<string, number>());

  // The mount read goes over HTTP, so the first connect after open repeats it for
  // nothing. Count only a connect after a drop, or after a failed control read.
  const controlsFailedRef = useRef(false);
  const controlsConnectRef = useRef({ previous: connected, seen: connected });
  const reconnectControls = useRef<() => void>(() => undefined);

  useEffect(() => {
    ownSwitchWrites.current = new Map();
    switchTaps.current.clear();
  }, [settingsTarget]);

  // A failed read is not a model capability. Retry the control data on reconnect,
  // wake and session/picker changes, without clearing the last successful values.
  useEffect(() => {
    // A guest talks to the default model of the project and cannot read the controls.
    if (client.isMember) return;
    activeSettingsTarget.current = settingsTarget;
    let controller: AbortController | undefined;
    // A complete creation snapshot needs no settings read until the first refresh.
    const seeded = creation && [...RESPONSE_CONTROL_SETTINGS].every((id) => creation.settings[id]?.id === id);
    // The open read already names the default, so the mount refresh skips that read.
    const refresh = (readDefault = true) => {
      controller?.abort();
      controller = new AbortController();
      const { signal } = controller;
      controlsFailedRef.current = false;
      const fail = () => {
        if (!signal.aborted) controlsFailedRef.current = true;
      };
      if (readDefault || !seeded) {
        void client.settingsItems(SCOPED_RESPONSE_CONTROL_SETTINGS, GLOBAL_RESPONSE_CONTROL_SETTINGS, settingsTarget, signal)
          .then((rows) => {
            if (signal.aborted) return;
            for (const [id, receive] of [
              ['reasoning_level', setReasoning],
              ['verbosity', setVerbosity],
              ['codex_fast_mode', setCodexSpeed],
              ['reasoning_effort', setReasoningEffort],
              ['simplified_thinking_modes', setSimplifiedThinking],
            ] as const) {
              const toggle = rows[id];
              if (toggle) receive(toggle);
            }
          }).catch(fail);
      }
      void client.router(signal).then((fleet) => {
        if (signal.aborted) return;
        setModelFleet(fleet);
        if (!readDefault) return;
        // The router read refreshes limits, and the gateway routes an unpinned session
        // past a model that ran out. Read the session's route again so the chip names it.
        void client.defaultModel(signal, settingsTarget.target_id).then((pref) => {
          if (!signal.aborted && pref?.model) setDefaultPref(pref);
        }).catch(() => undefined);
      }).catch(fail);
    };
    let lastWake = -Infinity;
    reconnectControls.current = () => {
      if (controlsFailedRef.current || Date.now() - lastWake > 1_000) refresh();
    };
    refresh(false);
    const stopWake = onWake(() => {
      lastWake = Date.now();
      refresh();
    });
    // Settings can change a response control while this session is open, for example
    // when it turns off simplified thinking modes. Read the controls again at once.
    const stopSettings = onSettingChange(client.base, (updated) => {
      if (RESPONSE_CONTROL_SETTINGS.has(updated.id) && !ownSwitchWrites.current.get(updated.id))
        refresh();
    });
    return () => {
      activeSettingsTarget.current = null;
      stopWake();
      stopSettings();
      controller?.abort();
      reconnectControls.current = () => undefined;
    };
  }, [client, settingsTarget, creation]);

  useEffect(() => {
    const state = controlsConnectRef.current;
    const isRecovery = connected && !state.previous && (state.seen || controlsFailedRef.current);
    controlsConnectRef.current = { previous: connected, seen: state.seen || connected };
    if (isRecovery) reconnectControls.current();
  }, [connected]);

  function clearSettingNotice(id: string) {
    setComposerNotice((current) => typeof current === 'object' && current?.settingId === id ? null : current);
  }

  // Optimistic: the switch shows the new state at once. The write names the exact value,
  // so a repeated tap ends in the state that the switch shows.
  async function flipSwitch(
    setting: Setting,
    shown: boolean,
    receive: (toggle: Setting) => void,
  ) {
    const { id } = setting;
    const tap = (switchTaps.current.get(id) ?? 0) + 1;
    switchTaps.current.set(id, tap);
    receive({ ...setting, enabled: !shown });
    const writes = ownSwitchWrites.current;
    writes.set(id, (writes.get(id) ?? 0) + 1);
    const isCurrentTap = () => activeSettingsTarget.current === settingsTarget && switchTaps.current.get(id) === tap;
    try {
      const saved = await client.setSetting(id, 'value', !shown, settingsTarget);
      if (isCurrentTap()) {
        receive(saved);
        clearSettingNotice(id);
      }
    } catch (e) {
      if (isCurrentTap()) {
        receive(setting);
        setComposerNotice({ settingId: id, message: (e as Error).message });
      }
    }
    const left = (writes.get(id) ?? 1) - 1;
    if (left > 0) writes.set(id, left);
    else writes.delete(id);
  }

  // A slider can name a new level while the last one is on its way. The writes go one
  // after the other, and only the newest level waits, so the gateway ends on the last pick.
  async function chooseLevel(
    slider: 'reasoning' | CycleControl,
    pick: SliderPick,
    show: (value: string | null) => void,
  ) {
    // Optimistic: the slider shows the pick at once, and the gateway's answer replaces it.
    show(pick.value);
    const running = sliderWrites.current.get(slider);
    if (running?.target === settingsTarget) {
      running.next = pick;
      return;
    }
    const writes: SliderWrites = { target: settingsTarget, next: pick };
    sliderWrites.current.set(slider, writes);
    while (writes.next) {
      const { setting: { id }, value, receive } = writes.next;
      writes.next = undefined;
      try {
        const saved = await client.setSetting(id, 'value', value, settingsTarget);
        if (activeSettingsTarget.current !== settingsTarget) continue;
        receive(saved);
        clearSettingNotice(id);
      } catch (e) {
        if (activeSettingsTarget.current === settingsTarget)
          setComposerNotice({ settingId: id, message: (e as Error).message });
      }
    }
    if (sliderWrites.current.get(slider) === writes) sliderWrites.current.delete(slider);
    if (activeSettingsTarget.current === settingsTarget) show(null);
  }

  function chooseReasoning(setting: Setting, value: string) {
    const receive = setting.id === 'reasoning_effort' ? setReasoningEffort : setReasoning;
    return chooseLevel('reasoning', { setting, value, receive }, (level) =>
      setPendingReasoning(level === null ? undefined : { target: settingsTarget, level }));
  }

  // Simplified thinking modes have three levels, so a tap steps to the next one.
  async function cycleReasoning(setting: Setting, choices: readonly string[], current: string) {
    if (reasoningBusy) return;
    // Optimistic like `chooseReasoning`: the gateway's answer replaces the guess.
    const at = choices.indexOf(current);
    setPendingReasoning({ target: settingsTarget, level: choices[(at + 1) % choices.length] ?? null });
    await client.setSetting(setting.id, 'cycle', undefined, settingsTarget).then((saved) => {
      if (activeSettingsTarget.current !== settingsTarget) return;
      setReasoning(saved);
      clearSettingNotice(setting.id);
    }).catch((e: unknown) => {
      if (activeSettingsTarget.current !== settingsTarget) return;
      setComposerNotice({ settingId: setting.id, message: (e as Error).message });
    }).finally(() => {
      if (activeSettingsTarget.current !== settingsTarget) return;
      setPendingReasoning(undefined);
    });
  }

  async function cycleResponseControl(
    id: CycleControl,
    setting: Setting,
    receive: (toggle: Setting) => void,
  ) {
    if (pendingCycles[id]?.target === settingsTarget) return;
    const choices = setting.choices ?? [];
    const at = typeof setting.value === 'string' ? choices.indexOf(setting.value) : -1;
    const value = choices.length ? choices[(at + 1) % choices.length] : undefined;
    // Only the chip previews the change. The gateway still cycles its own saved value.
    setPendingCycles((current) => ({ ...current, [id]: { target: settingsTarget, value } }));
    await client.setSetting(setting.id, 'cycle', undefined, settingsTarget).then((saved) => {
      if (activeSettingsTarget.current === settingsTarget) {
        receive(saved);
        clearSettingNotice(setting.id);
      }
    }).catch((e: unknown) => {
      if (activeSettingsTarget.current === settingsTarget) {
        setComposerNotice({ settingId: setting.id, message: (e as Error).message });
      }
    }).finally(() => {
      setPendingCycles((current) => current[id]?.target === settingsTarget
        ? { ...current, [id]: undefined }
        : current);
    });
  }

  function chooseResponseValue(id: CycleControl, setting: Setting, value: string, receive: (toggle: Setting) => void) {
    return chooseLevel(id, { setting, value, receive }, (level) =>
      setPendingCycles((current) => ({
        ...current, [id]: level === null ? undefined : { target: settingsTarget, value: level },
      })));
  }

  return {
    defaultPref, setDefaultPref, modelFleet, settingsTarget, verbosityCycle, speedCycle, settingsOpen,
    setSettingsOpen, creation, reasoning, reasoningBusy, pendingLevel, reasoningEffort, simplifiedThinking,
    verbosity, setVerbosity, codexSpeed, setCodexSpeed, flipSwitch,
    chooseReasoning, cycleReasoning, cycleResponseControl, chooseResponseValue,
  };
}

export function buildModelOptions({
  modelPreferences: { modelPref },
  responseSettings: {
    defaultPref, modelFleet, creation, reasoning, pendingLevel, reasoningEffort, simplifiedThinking,
    verbosity, codexSpeed,
  },
}: Pick<SessionParts, 'modelPreferences' | 'responseSettings'>) {
  const activeProvider = modelPref?.provider ?? defaultPref?.provider;
  const codexSpeedAvailable = activeProvider === 'openai-codex' ? codexSpeed : null;
  const selectedModel = modelPref?.model ?? defaultPref?.model;
  // Match the TUI resolver: session provider/model, then the provider's default.
  // Capabilities belong to the model's wire, never to a provider name.
  const modelProvider =
    modelFleet?.find((row) => row.id === activeProvider) ??
    modelFleet?.find((row) => row.is_default) ??
    modelFleet?.[0];
  const modelInfo =
    modelProvider?.model_details?.find((model) => model.name === selectedModel) ??
    (creation?.provider === activeProvider && creation?.detail?.name === selectedModel ? creation?.detail : null) ??
    modelProvider?.model_details?.find((model) => model.name === modelProvider.default_model) ??
    modelProvider?.model_details?.[0];
  // What the chip lists and SAYS: the optimistic pick while the write is in flight,
  // the gateway's own value the rest of the time. Never empty — that is the whole
  // point of the swap.
  const reasoningPick = reasoningChoices(modelInfo, reasoning, reasoningEffort, simplifiedThinking);
  const reasoningLevel = pendingLevel ?? reasoningPick?.current ?? 'default';
  const verbosityAvailable = modelInfo?.verbosity_style != null ? verbosity : null;

  return {
    activeProvider, codexSpeedAvailable, selectedModel, modelProvider, reasoningPick, reasoningLevel,
    verbosityAvailable,
  };
}
