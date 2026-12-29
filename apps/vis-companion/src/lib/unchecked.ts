/**
 * Readers for data that no protocol check covers: a record in a file, a frame of an
 * app, an answer of a model. The app reads an answer of the gateway by its type.
 */
import type { JsonValue } from './wire.generated';

/** JSON whose keys the contract does not fix: a result of an MCP tool, the state of an app, a command of the desktop host. */
export type JsonObject = { [key: string]: JsonValue };

type KeyOf<T> = T extends unknown ? keyof T : never;

/** The keys of `T` with any value under them. A reader can name only a key that `T` has. */
export type Unchecked<T> = string extends KeyOf<T>
  ? Record<string, JsonValue>
  : { readonly [K in KeyOf<T>]?: JsonValue };

export function record<T>(value: unknown): Unchecked<T> | null {
  return value !== null && typeof value === 'object' && !Array.isArray(value) ? (value as Unchecked<T>) : null;
}

export function jsonObject(value: unknown): JsonObject | null {
  return record<JsonObject>(value);
}

export function text(value: unknown): string {
  return typeof value === 'string' ? value : '';
}

export function optionalText(value: unknown): string | undefined {
  const trimmed = text(value).trim();
  return trimmed === '' ? undefined : trimmed;
}

export function optionalNumber(value: unknown): number | undefined {
  return typeof value === 'number' && Number.isFinite(value) ? value : undefined;
}

/** The items that `read` accepts, in their order. */
export function keyed<T, R>(value: unknown, read: (raw: Unchecked<T>) => R | null): R[] {
  if (!Array.isArray(value)) return [];
  return value.flatMap((item) => {
    const raw = record<T>(item);
    const one = raw && read(raw);
    return one === null ? [] : [one];
  });
}

/** The map that the app saved as JSON, with the values that `read` accepts. Text of another shape gives an empty map. */
export function savedMap<R>(raw: string | null | undefined, read: (value: JsonValue) => R | null): Record<string, R> {
  if (!raw) return {};
  let saved: JsonObject | null;
  try {
    saved = jsonObject(JSON.parse(raw));
  } catch {
    return {};
  }
  const out: Record<string, R> = {};
  for (const [key, value] of Object.entries(saved ?? {})) {
    const one = read(value);
    if (one !== null) out[key] = one;
  }
  return out;
}

export function flag(value: unknown): boolean | null {
  return typeof value === 'boolean' ? value : null;
}
