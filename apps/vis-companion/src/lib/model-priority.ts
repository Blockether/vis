import type { ModelsValue } from './wire.generated';

/** One entry of a model order. It can name the account of its provider. */
export type ModelChoice = NonNullable<ModelsValue['custom']>[number];
/** A model that the fleet offers. It is no entry of an order and names no account. */
export type FleetModel = Omit<ModelChoice, 'account'>;
export type ModelPresets = Record<ModelsValue['preset'], ModelChoice[]>;

/** The priority a models setting starts with: the balanced preset, untouched. */
export const DEFAULT_PRIORITY: ModelsValue = { mode: 'recommended', preset: 'balanced', custom: null };

/** One entry of a priority list, or null for an entry that names no model. */
function choiceOf(value: unknown): ModelChoice | null {
  if (!value || typeof value !== 'object' || Array.isArray(value)) return null;
  const { provider, model, account } = value as { provider?: unknown; model?: unknown; account?: unknown };
  if (typeof provider !== 'string' || !provider || typeof model !== 'string' || !model) return null;
  return typeof account === 'string' && account ? { provider, model, account } : { provider, model };
}

/** A models setting value as a priority; a value of another shape reads as the default. */
export function parsePriority(value: unknown): ModelsValue {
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

function sameModel(a: FleetModel, b: FleetModel) {
  return a.provider === b.provider && a.model === b.model;
}

/** Two accounts of one model are two routes. */
export function sameChoice(a: ModelChoice, b: ModelChoice) {
  return sameModel(a, b) && a.account === b.account;
}

/** An omitted provider has no restriction. An empty allowlist hides every model. */
export function availableChoices(
  fleet: readonly { id: string; models: string[] }[],
  allowed: Readonly<Record<string, readonly string[]>>,
): FleetModel[] {
  return fleet.flatMap(({ id, models }) => {
    const list = Object.hasOwn(allowed, id) ? new Set(allowed[id]) : undefined;
    return models.filter((model) => !list || list.has(model)).map((model) => ({ provider: id, model }));
  });
}

/**
 * Preserve rank, not fleet order. Never silently substitute a model outside the list.
 * A null custom list starts from the current preset. An empty list is intentional.
 */
export function resolvePriority(value: ModelsValue, presets: ModelPresets, available: FleetModel[]) {
  const preset = presets[value.preset];
  const order = value.mode === 'custom' ? value.custom ?? preset : preset;
  return distinct(order).filter((entry) => available.some((item) => sameModel(entry, item)));
}

/** Each entry at its first rank. */
function distinct(order: ModelChoice[]) {
  return order.filter((entry, index) => order.findIndex((item) => sameChoice(entry, item)) === index);
}

/**
 * The list that an edit changes: the whole custom list, also the entries that `shown` leaves
 * out because their provider is signed out. The first custom list starts from `shown`.
 */
export function editableOrder({ custom }: ModelsValue, shown: ModelChoice[]) {
  return custom ? distinct(custom) : shown;
}
