import type { ViewSortDirection } from './wire.generated';

type State = Record<string, unknown>;
export type StatePath = readonly string[];
export type ExprEnv = { state: State; item?: unknown; index?: number };
type Eval = (env: ExprEnv) => unknown;
export type Expr = { eval: Eval; reads: readonly StatePath[]; usesItem: boolean };
export type LocalAction = { path: StatePath; value?: Expr; sortKey?: string };
export type SortSlot = { by: string; dir: ViewSortDirection };

export function flipSort(slot: unknown, key: string): SortSlot {
  const current = jsonObject(slot);
  return { by: key, dir: current?.by === key && current.dir === 'asc' ? 'desc' : 'asc' };
}

export class ExprError extends Error {
  readonly rule: string;
  readonly path: string;

  constructor(rule: string, path: string) {
    super(`${path}: ${rule}`);
    this.rule = rule;
    this.path = path;
  }
}

export function jsonObject(value: unknown): State | undefined {
  return value !== null && typeof value === 'object' && !Array.isArray(value) ? value as State : undefined;
}

function oneEntry(value: unknown, at: string): [string, unknown] {
  const entries = Object.entries(jsonObject(value) ?? {});
  if (entries.length !== 1) throw new ExprError('expr_shape', at);
  return entries[0];
}

export function parsePath(value: unknown, at = ''): StatePath {
  if (typeof value !== 'string') throw new ExprError('expr_shape', at);
  if (value === '') return [];
  const segments = value.slice(1).split('/');
  if (!value.startsWith('/') || segments.length > 8 || segments.some((s) => !s || /~(?![01])/.test(s))) {
    throw new ExprError('expr_path', at);
  }
  return segments.map((segment) => segment.replace(/~1/g, '/').replace(/~0/g, '~'));
}

export function readPath(root: unknown, path: StatePath): unknown {
  let value = root;
  for (const key of path) {
    if (Array.isArray(value)) {
      value = /^\+?[0-9]+$/.test(key) ? value[Number(key)] : null;
    } else {
      const object = jsonObject(value);
      value = object && Object.hasOwn(object, key) ? object[key] : null;
    }
  }
  return value ?? null;
}

function writePath(state: State, path: StatePath, value: unknown): State | undefined {
  const write = (object: State, index: number): State | undefined => {
    const key = path[index];
    const hasKey = Object.hasOwn(object, key);
    const before = hasKey ? object[key] : undefined;
    let after = value;
    if (index + 1 < path.length) {
      const child = hasKey ? jsonObject(before) : {};
      if (!child) return undefined;
      after = write(child, index + 1);
      if (after === undefined) return undefined;
    }
    return hasKey && before === after ? object : { ...object, [key]: after };
  };
  return path.length ? write(state, 0) : undefined;
}

const encoder = new TextEncoder();
function fitsState(value: unknown, depth = 0): boolean {
  if (Array.isArray(value)) return depth < 16 && value.every((child) => fitsState(child, depth + 1));
  const object = jsonObject(value);
  return !object || (depth < 16 && Object.values(object).every((child) => fitsState(child, depth + 1)));
}

function boundedState(before: State, after: State): State {
  return before === after || (fitsState(after) && encoder.encode(JSON.stringify(after)).length <= 64 * 1024)
    ? after : before;
}

export function setStatePath(state: State, path: StatePath, value: unknown): State {
  return boundedState(state, writePath(state, path, value) ?? state);
}

export function truthy(value: unknown): boolean {
  return Boolean(value) && (!Array.isArray(value) || value.length > 0);
}

export function exprText(value: unknown): string {
  return typeof value === 'string' || typeof value === 'number' || typeof value === 'boolean' ? String(value) : '';
}

export function jsonEqual(left: unknown, right: unknown): boolean {
  if (left === right) return true;
  if (Array.isArray(left)) {
    return Array.isArray(right) && left.length === right.length && left.every((v, i) => jsonEqual(v, right[i]));
  }
  const a = jsonObject(left);
  const b = jsonObject(right);
  if (!a || !b) return false;
  const keys = Object.keys(a);
  return keys.length === Object.keys(b).length && keys.every((key) => Object.hasOwn(b, key) && jsonEqual(a[key], b[key]));
}

function order<T extends number | string>(a: T, b: T): number {
  return a < b ? -1 : a > b ? 1 : 0;
}

/** Missing keys go last in both directions. */
export function compareSortKeys(a: string | number | null, b: string | number | null, descending: boolean): number {
  if (a === null) return b === null ? 0 : 1;
  if (b === null) return -1;
  return descending ? order(b, a) : order(a, b);
}

function compare(op: string, a: unknown, b: unknown): boolean {
  if (op === '$eq') return jsonEqual(a, b);
  if (op === '$ne') return !jsonEqual(a, b);
  if (op === '$contains') {
    return Array.isArray(a) ? a.some((v) => jsonEqual(v, b))
      : typeof a === 'string' && typeof b === 'string' && a.toLowerCase().includes(b.toLowerCase());
  }
  const cmp = typeof a === 'string' && typeof b === 'string' ? order(a, b)
    : typeof a === 'number' && typeof b === 'number' ? order(a, b) : null;
  if (cmp === null) return false;
  switch (op) {
    case '$lt': return cmp < 0;
    case '$lte': return cmp <= 0;
    case '$gt': return cmp > 0;
    default: return cmp >= 0;
  }
}

function count(value: unknown): number {
  if (typeof value === 'string') return [...value].length;
  if (Array.isArray(value)) return value.length;
  return Object.keys(jsonObject(value) ?? {}).length;
}

export function compileExpr(value: unknown, hasItem = false, at = ''): Expr {
  const reads: StatePath[] = [];
  let usesItem = false;
  let ops = 0;
  const build = (raw: unknown, path: string, depth: number): Eval => {
    if (Array.isArray(raw)) throw new ExprError('expr_shape', path);
    if (!jsonObject(raw)) return () => raw;
    if (depth >= 16) throw new ExprError('expr_depth', path);
    if (++ops > 256) throw new ExprError('expr_size', path);
    const [op, arg] = oneEntry(raw, path);
    const here = `${path}/${op.replace(/~/g, '~0').replace(/\//g, '~1')}`;
    const one = () => build(arg, here, depth + 1);
    const list = (min: number, max = min) => {
      if (!Array.isArray(arg) || arg.length < min || arg.length > max) throw new ExprError('expr_shape', here);
      return arg.map((entry, i) => build(entry, `${here}/${i}`, depth + 1));
    };
    if (op === '$item' || op === '$index') {
      if (!hasItem) throw new ExprError('expr_scope', here);
      usesItem = true;
    }
    switch (op) {
      case '$lit': return () => arg;
      case '$state': {
        const segments = parsePath(arg, here);
        reads.push(segments);
        return (env) => readPath(env.state, segments);
      }
      case '$item': {
        const segments = parsePath(arg, here);
        return (env) => readPath(env.item, segments);
      }
      case '$index':
        if (arg !== true) throw new ExprError('expr_shape', here);
        return (env) => env.index ?? 0;
      case '$not': {
        const inner = one();
        return (env) => !truthy(inner(env));
      }
      case '$count': {
        const inner = one();
        return (env) => count(inner(env));
      }
      case '$and': {
        const items = list(1, 16);
        return (env) => items.every((evalItem) => truthy(evalItem(env)));
      }
      case '$or': {
        const items = list(1, 16);
        return (env) => items.some((evalItem) => truthy(evalItem(env)));
      }
      case '$if': {
        const [condition, yes, no] = list(3);
        return (env) => (truthy(condition(env)) ? yes : no)(env);
      }
      case '$text': {
        const parts = list(1, 32);
        return (env) => {
          const out = parts.map((part) => exprText(part(env))).join('');
          return out.length <= 20_000 ? out : [...out].slice(0, 20_000).join('');
        };
      }
      case '$eq': case '$ne': case '$lt': case '$lte': case '$gt': case '$gte': case '$contains': {
        const [left, right] = list(2);
        return (env) => compare(op, left(env), right(env));
      }
      default: throw new ExprError('expr_op', here);
    }
  };
  const evaluate = build(value, at, 0);
  return { eval: evaluate, reads, usesItem };
}

export function compileActions(value: unknown, hasItem = false, at = ''): LocalAction[] {
  if (!Array.isArray(value) || value.length < 1 || value.length > 8) throw new ExprError('expr_shape', at);
  return value.map((raw, index) => {
    const here = `${at}/${index}`;
    const [op, arg] = oneEntry(raw, here);
    const target = (rawPath: unknown) => {
      const path = parsePath(rawPath, here);
      if (!path.length) throw new ExprError('expr_path', here);
      return path;
    };
    if (op === '$toggle') return { path: target(arg) };
    if (op !== '$set' && op !== '$sort') throw new ExprError('expr_op', here);
    if (!Array.isArray(arg) || arg.length !== 2) throw new ExprError('expr_shape', here);
    if (op === '$sort') {
      const key: unknown = arg[1];
      if (typeof key !== 'string' || !key || [...key].length > 40) throw new ExprError('expr_shape', here);
      return { path: target(arg[0]), sortKey: key };
    }
    return { path: target(arg[0]), value: compileExpr(arg[1], hasItem, `${here}/$set/1`) };
  });
}

export function applyActions(actions: readonly LocalAction[], env: ExprEnv): State {
  let state = env.state;
  for (const action of actions) {
    const current = readPath(state, action.path);
    const value = action.value ? action.value.eval({ ...env, state })
      : action.sortKey ? flipSort(current, action.sortKey) : !truthy(current);
    const next = writePath(state, action.path, value);
    if (!next) return env.state;
    state = next;
  }
  return boundedState(env.state, state);
}
