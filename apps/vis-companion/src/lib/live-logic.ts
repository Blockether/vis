import {
  applyActions, compareSortKeys, compileActions, compileExpr, ExprError, exprText, jsonObject, readPath, setStatePath, truthy,
  type Expr, type ExprEnv, type LocalAction, type StatePath,
} from './live-expr';
import {
  bindingAllowed, isLiveInputNode, liveLogicPath, nestedLiveNodes, type LiveNode,
} from './live-view';
import type { ViewCopy } from './view';
import { isViewTone } from './view-detail';

type State = ExprEnv['state'];
type IndexedItem = { item: unknown; index: number };
type Item = IndexedItem & { prefix: string; copy: ViewCopy };
type Eval = (env: ExprEnv, prefix: string) => unknown;
type Tabs = { selected?: string; choices: { id: string; label: string; hint?: string }[]; path?: StatePath };
type Entry = {
  node: LiveNode; templateId: string; actions?: LocalAction[]; item?: Item; tabs?: Tabs;
  each?: { id: string; children: LiveNode[] }[];
};
export type LiveProjection = { nodes: LiveNode[]; entries: Map<string, Entry> };

const STRING_FIELDS = new Set(['label', 'text', 'title', 'description', 'detail', 'meta']);
const BOOL_FIELDS = new Set(['is_disabled', 'is_open', 'is_selected', 'is_active']);
const NUMBER_FIELDS = new Set(['done', 'total', 'value']);
const VARIANTS: Record<string, readonly string[]> = {
  button: ['primary', 'secondary', 'destructive'],
  spinner: ['braille', 'dots', 'line', 'pulse'],
  skeleton: ['text', 'block'],
};

function validField(type: string, key: string, value: unknown): boolean {
  if (STRING_FIELDS.has(key)) return typeof value === 'string';
  if (BOOL_FIELDS.has(key)) return typeof value === 'boolean';
  if (NUMBER_FIELDS.has(key)) return typeof value === 'number' && Number.isFinite(value);
  if (key === 'tone') return isViewTone(value);
  return key === 'variant' && typeof value === 'string' && VARIANTS[type]?.includes(value) === true;
}

function checked<T>(compile: () => T): T | undefined {
  try {
    return compile();
  } catch (error) {
    if (!(error instanceof ExprError)) throw error;
    return undefined;
  }
}

function memoExpr(expr: Expr): Eval {
  type Held = { env: ExprEnv; result: unknown };
  const copies = new Map<string, Held>();
  let shared: Held | undefined;
  return (env, prefix) => {
    const held = expr.usesItem ? copies.get(prefix) : shared;
    const sameItem = !expr.usesItem || (held?.env.item === env.item && held?.env.index === env.index);
    if (held && sameItem && (held.env.state === env.state || expr.reads.every((path) =>
      readPath(held.env.state, path) === readPath(env.state, path),
    ))) {
      held.env = env;
      return held.result;
    }
    const next = { env, result: expr.eval(env) };
    if (expr.usesItem) {
      if (copies.size >= 1000) copies.clear();
      copies.set(prefix, next);
    } else shared = next;
    return next.result;
  };
}

const expressions = new WeakMap<object, [Expr?, Expr?]>();
const actions = new WeakMap<object, [LocalAction[]?, LocalAction[]?]>();

function compileCached<T>(cache: WeakMap<object, [T?, T?]>, raw: unknown, hasItem: boolean, compile: (raw: unknown, hasItem: boolean) => T): T {
  if (!raw || typeof raw !== 'object') return compile(raw, hasItem);
  const slots = cache.get(raw) ?? [];
  cache.set(raw, slots);
  return slots[Number(hasItem)] ??= compile(raw, hasItem);
}

function compileEachOrder(raw: unknown) {
  const sort = jsonObject(raw);
  const slot = liveLogicPath(sort?.state);
  const keys = new Map(Object.entries(jsonObject(sort?.keys) ?? {}).flatMap(([key, spec]) => {
    const field = jsonObject(spec);
    const path = liveLogicPath(field?.path);
    return path ? [[key, { path, kind: field?.kind === 'number' ? 'number' : 'string' }] as const] : [];
  }));
  let held: { items: unknown[]; key: unknown; dir: unknown; ordered: IndexedItem[] } | undefined;
  return (items: unknown[], state: State): IndexedItem[] => {
    const order = slot && jsonObject(readPath(state, slot));
    const key = order?.by;
    const dir = order?.dir;
    if (held?.items === items && held.key === key && held.dir === dir) return held.ordered;
    const indexed = items.slice(0, 500).map((item, index) => ({ item, index }));
    const spec = typeof key === 'string' ? keys.get(key) : undefined;
    const ordered = spec && (dir === 'asc' || dir === 'desc') ? indexed.map((entry) => {
      const value = readPath(entry.item, spec.path);
      return { entry, key: typeof value === spec.kind ? value as number | string : null };
    }).sort((a, b) => compareSortKeys(a.key, b.key, dir === 'desc')).map(({ entry }) => entry) : indexed;
    held = { items, key, dir, ordered };
    return ordered;
  };
}

function compileNode(node: LiveNode, hasItem: boolean) {
  const memo = (raw: unknown) => checked(() => memoExpr(compileCached(expressions, raw, hasItem, compileExpr)));
  const bindings = Object.entries(node.bind ?? {}).flatMap(([key, raw]) => {
    if (!bindingAllowed(node.type, key) || (key === 'value' && node.type !== 'progress')) return [];
    const evalField = memo(raw);
    return evalField ? [{ key, evalField }] : [];
  });
  return {
    when: node.when === undefined ? undefined : memo(node.when),
    bindings,
    actions: node.type === 'button' && node.on !== undefined ? checked(() => compileCached(actions, node.on, hasItem, compileActions)) : undefined,
    items: node.type === 'each' && !hasItem ? memo(node.items) : undefined,
    key: node.type === 'each' ? liveLogicPath(node.key) : undefined,
    eachOrder: node.type === 'each' ? compileEachOrder(node.sort) : undefined,
    tabPath: node.type === 'tabs' ? liveLogicPath(node.state) : undefined,
  };
}

const compiledNodes = new WeakMap<LiveNode, [ReturnType<typeof compileNode>?, ReturnType<typeof compileNode>?]>();

function compiled(node: LiveNode, item?: Item) {
  const slots = compiledNodes.get(node) ?? [];
  compiledNodes.set(node, slots);
  return slots[Number(item !== undefined)] ??= compileNode(node, item !== undefined);
}

function bindNode(node: LiveNode, env: ExprEnv, item?: Item): LiveNode | null {
  const { when, bindings } = compiled(node, item);
  const prefix = item?.prefix ?? '';
  if (node.when !== undefined && !truthy(when?.(env, prefix))) return null;
  let painted = item ? { ...node, id: prefix + node.id } : node;
  for (const { key, evalField } of bindings) {
    const value = evalField(env, prefix);
    if (!validField(node.type, key, value)) continue;
    painted = { ...painted, [key]: value };
    if (isLiveInputNode(painted) && (key === 'label' || key === 'description')) {
      painted.field = { ...painted.field, [key]: value };
    }
  }
  return painted;
}

export function projectLiveNodes(
  nodes: readonly LiveNode[], state: State, localTabs: ReadonlyMap<string, string>, settled = false,
): LiveProjection {
  const entries = new Map<string, Entry>();
  let copies = 0;
  const walk = (list: readonly LiveNode[], item?: Item) => list.flatMap((source): LiveNode[] => {
    if (item && ++copies > 5000) return [];
    const env = { ...item, state };
    const painted = bindNode(source, env, item);
    return painted ? visit(source, painted, env, item) : [];
  });
  const visit = (source: LiveNode, node: LiveNode, env: ExprEnv, item?: Item): LiveNode[] => {
    const logic = compiled(source, item);
    const entry: Entry = { node, templateId: source.id, item, actions: logic.actions };
    entries.set(node.id, entry);
    if (node.type === 'dialog' && (!node.is_open || settled)) return [];
    const original = nestedLiveNodes(source);
    if (!('children' in node) || !original.length) return [node];
    let children: LiveNode[];
    if (node.type === 'tabs') {
      const available = original.flatMap((child) => {
        const tab = bindNode(child, env, item);
        return tab ? [{ child, tab }] : [];
      });
      const path = logic.tabPath?.length ? logic.tabPath : undefined;
      const desired = path ? readPath(state, path) : localTabs.get(node.id);
      const active = available.find(({ child }) => child.id === desired)
        ?? available.find(({ child }) => child.id === node.default) ?? available[0];
      entry.tabs = {
        path, selected: active?.child.id,
        choices: available.map(({ child, tab }) => ({ id: child.id, label: tab.label ?? child.id, hint: tab.hint })),
      };
      if (item && active) copies++;
      children = active && copies <= 5000 ? visit(active.child, active.tab, env, item) : [];
    } else if (node.type === 'each') {
      const items = logic.items?.(env, '');
      const key = logic.key;
      const seen = new Set<string>();
      const rows = Array.isArray(items) && key ? (logic.eachOrder?.(items, state) ?? []).flatMap((one) => {
        const id = exprText(readPath(one.item, key));
        if (!id || seen.has(id) || copies >= 5000) return [];
        seen.add(id);
        const copy = { each_id: node.id, key: id };
        return [{ id, children: walk(original, { ...one, prefix: `${node.id}/${id}/`, copy }) }];
      }) : [];
      if (node.is_reorderable && Array.isArray(jsonObject(node.items)?.$lit)) entry.each = rows;
      children = rows.flatMap((row) => row.children);
    } else {
      children = walk(original, item);
    }
    entry.node = node.children?.length === children.length && children.every((child, i) => child === node.children?.[i])
      ? node : { ...node, children };
    return [entry.node];
  };
  return { nodes: walk(nodes), entries };
}

type Snapshot = { state: State; tabs: ReadonlyMap<string, string> };

/** Keeps local writes synchronous, including the writes before an owner event. */
export class LiveState {
  private current: Snapshot;
  private listeners = new Set<() => void>();

  constructor(state: State) {
    this.current = { state, tabs: new Map() };
  }

  get = () => this.current;

  subscribe = (listener: () => void) => {
    this.listeners.add(listener);
    return () => { this.listeners.delete(listener); };
  };

  private update(state: State, tabs = this.current.tabs) {
    if (state === this.current.state && tabs === this.current.tabs) return;
    this.current = { state, tabs };
    this.listeners.forEach((listen) => listen());
  }

  press(entry?: Entry) {
    if (entry?.actions && entry.node.type === 'button' && !entry.node.is_disabled) {
      this.update(applyActions(entry.actions, { ...entry.item, state: this.current.state }));
    }
  }

  tab(entry: Entry | undefined, id: string) {
    const tabs = entry?.tabs;
    if (!entry || !tabs || !tabs.choices.some((choice) => choice.id === id)) return;
    if (tabs.path) this.update(setStatePath(this.current.state, tabs.path, id));
    else if (this.current.tabs.get(entry.node.id) !== id) {
      this.update(this.current.state, new Map(this.current.tabs).set(entry.node.id, id));
    }
  }
}
