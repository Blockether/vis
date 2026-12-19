export type ModelChoice = { provider: string; model: string };
export type ModelPresets = Record<'quality' | 'balanced' | 'cost', ModelChoice[]>;
export type ModelPriority = {
  mode: 'recommended' | 'custom';
  preset: keyof ModelPresets;
  // null seeds Custom from the current preset. An empty list is intentional.
  custom: ModelChoice[] | null;
};

/** The priority a models setting starts with: the balanced preset, untouched. */
export const DEFAULT_PRIORITY: ModelPriority = { mode: 'recommended', preset: 'balanced', custom: null };

/** One entry of a priority list, or null for an entry that names no model. */
function choiceOf(value: unknown): ModelChoice | null {
  if (!value || typeof value !== 'object' || Array.isArray(value)) return null;
  const { provider, model } = value as { provider?: unknown; model?: unknown };
  return typeof provider === 'string' && provider && typeof model === 'string' && model
    ? { provider, model }
    : null;
}

/** A models setting value as a priority; a value of another shape reads as the default. */
export function parsePriority(value: unknown): ModelPriority {
  if (!value || typeof value !== 'object' || Array.isArray(value)) return DEFAULT_PRIORITY;
  const { mode, preset, custom } = value as Record<string, unknown>;
  if (mode !== 'recommended' && mode !== 'custom') return DEFAULT_PRIORITY;
  if (preset !== 'quality' && preset !== 'balanced' && preset !== 'cost') return DEFAULT_PRIORITY;
  return {
    mode,
    preset,
    custom: Array.isArray(custom)
      ? custom.map(choiceOf).filter((entry): entry is ModelChoice => entry !== null)
      : null,
  };
}

export function sameChoice(a: ModelChoice, b: ModelChoice) {
  return a.provider === b.provider && a.model === b.model;
}

/** An omitted provider has no restriction. An empty allowlist hides every model. */
export function availableChoices(
  fleet: readonly { id: string; models: string[] }[],
  allowed: Readonly<Record<string, readonly string[]>>,
): ModelChoice[] {
  return fleet.flatMap(({ id, models }) => {
    const list = Object.hasOwn(allowed, id) ? new Set(allowed[id]) : undefined;
    return models.filter((model) => !list || list.has(model)).map((model) => ({ provider: id, model }));
  });
}

/** Preserve rank, not fleet order. Never silently substitute a model outside the list. */
export function resolvePriority(value: ModelPriority, presets: ModelPresets, available: ModelChoice[]) {
  const preset = presets[value.preset];
  const order = value.mode === 'custom' ? value.custom ?? preset : preset;
  return order.filter((entry, index) => available.some((item) => sameChoice(entry, item))
    && order.findIndex((item) => sameChoice(entry, item)) === index);
}
