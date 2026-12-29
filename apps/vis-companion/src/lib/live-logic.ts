import {
  applyActions, compareSortKeys, compileActions, compileExpr, ExprError, exprText, readPath, setStatePath, truthy,
  type Expr, type ExprEnv, type LocalAction, type StatePath,
} from './live-expr';
import {
  bindingAllowed, isLiveInputNode, liveLogicPath, nestedLiveNodes, type LiveNode,
} from './live-view';
import { isViewTone } from './view-detail';
import { jsonObject } from './unchecked';
import type { JsonValue, ViewEachCopy } from './wire.generated';

type State = ExprEnv['state'];
type IndexedItem = { item: JsonValue; index: number };
type Item = IndexedItem & { prefix: string; copy: ViewEachCopy };
type Eval = ((env: ExprEnv, prefix: string) => JsonValue) & Pick<Expr, 'reads'>;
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
  type Held = { env: ExprEnv; result: JsonValue };
  const copies = new Map<string, Held>();
  let shared: Held | undefined;
  return Object.assign((env: ExprEnv, prefix: string) => {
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
  }, { reads: expr.reads });
}

const expressions = new WeakMap<object, [Expr?, Expr?]>();
const actions = new WeakMap<object, [LocalAction[]?, LocalAction[]?]>();

function compileCached<T>(cache: WeakMap<object, [T?, T?]>, raw: JsonValue, hasItem: boolean, compile: (raw: JsonValue, hasItem: boolean) => T): T {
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
  let held: { items: JsonValue[]; key?: JsonValue; dir?: JsonValue; ordered: IndexedItem[] } | undefined;
  return (items: JsonValue[], state: State): IndexedItem[] => {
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
  const presses = node.type === 'button' ? node.on : undefined;
  const memo = (raw: JsonValue) => checked(() => memoExpr(compileCached(expressions, raw, hasItem, compileExpr)));
  const bindings = Object.entries(node.bind ?? {}).flatMap(([key, raw]) => {
    if (!bindingAllowed(node.type, key) || (key === 'value' && node.type !== 'progress')) return [];
    const evalField = memo(raw);
    return evalField ? [{ key, evalField }] : [];
  });
  return {
    when: node.when === undefined ? undefined : memo(node.when),
    bindings,
    actions: presses === undefined ? undefined : checked(() => compileCached(actions, presses, hasItem, compileActions)),
    items: node.type === 'each' && node.items !== undefined && !hasItem ? memo(node.items) : undefined,
    key: node.type === 'each' ? liveLogicPath(node.key) : undefined,
    eachOrder: node.type === 'each' ? compileEachOrder(node.sort) : undefined,
    sortPath: node.type === 'each' ? liveLogicPath(jsonObject(node.sort)?.state) : undefined,
    tabPath: node.type === 'tabs' ? liveLogicPath(node.state) : undefined,
  };
}

const compiledNodes = new WeakMap<LiveNode, [ReturnType<typeof compileNode>?, ReturnType<typeof compileNode>?]>();

function compiled(node: LiveNode, hasItem: boolean) {
  const slots = compiledNodes.get(node) ?? [];
  compiledNodes.set(node, slots);
  return slots[Number(hasItem)] ??= compileNode(node, hasItem);
}

function bindNode(node: LiveNode, env: ExprEnv, item?: Item): LiveNode | null {
  const { when, bindings } = compiled(node, item !== undefined);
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

type Snapshot = { state: State; tabs: ReadonlyMap<string, string> };
type Reads = { paths: StatePath[]; localTabs: boolean };

function mergeReads(parts: readonly Reads[], own: readonly StatePath[] = [], localTabs = false): Reads {
  const paths = new Map(own.map((path) => [JSON.stringify(path), path]));
  for (const part of parts) {
    localTabs ||= part.localTabs;
    for (const path of part.paths) paths.set(JSON.stringify(path), path);
  }
  return { paths: [...paths.values()], localTabs };
}

const MAX_COPIES = 5000;
type Branch = {
  source: LiveNode;
  item?: Item;
  entry?: Entry;
  node?: LiveNode;
  children: readonly Branch[];
  copies: number;
  limit: number;
  rows?: ReadonlyMap<string, readonly Branch[]>;
};

function sameList<T>(left: readonly T[], right: readonly T[]) {
  return left.length === right.length && left.every((value, i) => value === right[i]);
}

function sameReads(reads: Reads, before: Snapshot, after: Snapshot) {
  return (!reads.localTabs || before.tabs === after.tabs) &&
    // Writes copy the ancestors they touch. Compare reads, not the whole state:
    // this finds changes from either direction of path overlap, but skips siblings.
    (before.state === after.state || reads.paths.every((path) => readPath(before.state, path) === readPath(after.state, path)));
}

const subtreeReads = new WeakMap<LiveNode, [Reads?, Reads?]>();
function readsFor(node: LiveNode, hasItem: boolean): Reads {
  const slots = subtreeReads.get(node) ?? [];
  subtreeReads.set(node, slots);
  const slot = Number(hasItem);
  if (slots[slot]) return slots[slot];
  const logic = compiled(node, hasItem);
  const paths = [...logic.when?.reads ?? [], ...logic.items?.reads ?? [], ...logic.bindings.flatMap(({ evalField }) => evalField.reads)];
  if (logic.sortPath) paths.push(logic.sortPath);
  if (logic.tabPath?.length) paths.push(logic.tabPath);
  return slots[slot] = mergeReads(nestedLiveNodes(node).map((child) => readsFor(child, hasItem || node.type === 'each')),
    paths, node.type === 'tabs' && !logic.tabPath?.length);
}

function paintedNodes(branches: readonly Branch[]): LiveNode[] {
  return branches.flatMap(({ node }) => node ? [node] : []);
}

function addEntries(branches: readonly Branch[], entries: LiveProjection['entries'], byNode?: WeakMap<LiveNode, Entry>) {
  for (const { entry, children } of branches) {
    if (entry) {
      entries.set(entry.node.id, entry);
      byNode?.set(entry.node, entry);
    }
    addEntries(children, entries, byNode);
  }
}

function createProjector(nodes: readonly LiveNode[], settled: boolean, byNode?: WeakMap<LiveNode, Entry>) {
  const reads = mergeReads(nodes.map((node) => readsFor(node, false)));
  let held: { snapshot: Snapshot; branches: readonly Branch[]; projection: LiveProjection } | undefined;
  return (snapshot: Snapshot): LiveProjection => {
    const before = held;
    if (before && sameReads(reads, before.snapshot, snapshot)) return before.projection;
    const { state, tabs } = snapshot;
    let remaining = MAX_COPIES;

    const walk = (list: readonly LiveNode[], old: readonly Branch[], item?: Item): readonly Branch[] => {
      const next = list.map((source, i) => visit(source, old[i], item));
      return sameList(next, old) ? old : next;
    };
    const visit = (source: LiveNode, old: Branch | undefined, item?: Item, bound?: LiveNode): Branch => {
      const limit = remaining;
      // A clipped branch can be reused only at the same remaining budget.
      if (before && old?.source === source && old.item?.item === item?.item && old.item?.index === item?.index &&
        (old.limit === limit || (old.copies < old.limit && old.copies < limit)) &&
        sameReads(readsFor(source, item !== undefined), before.snapshot, snapshot)) {
        remaining -= old.copies;
        return old;
      }
      const finish = (branch: Pick<Branch, 'entry' | 'node' | 'rows' | 'children'>): Branch =>
        ({ source, item, limit, copies: limit - remaining, ...branch });
      if (item && remaining === 0) return finish({ children: [] });
      if (item) remaining--;
      const env: ExprEnv = { ...item, state };
      const node = bound ?? bindNode(source, env, item);
      if (!node) return finish({ children: [] });
      const logic = compiled(source, item !== undefined);
      const entry: Entry = { node, templateId: source.id, item, actions: logic.actions };
      if (node.type === 'dialog' && (!node.is_open || settled)) return finish({ entry, children: [] });
      const original = nestedLiveNodes(source);
      if (!('children' in node) || !original.length) return finish({ entry, node, children: [] });
      const prior = old?.source === source ? old : undefined;
      let children: readonly Branch[];
      let rows: Map<string, readonly Branch[]> | undefined;
      if (node.type === 'tabs') {
        const available = original.flatMap((child) => {
          const tab = bindNode(child, env, item);
          return tab ? [{ child, tab }] : [];
        });
        const path = logic.tabPath?.length ? logic.tabPath : undefined;
        const desired = path ? readPath(state, path) : tabs.get(node.id);
        const active = available.find(({ child }) => child.id === desired)
          ?? available.find(({ child }) => child.id === node.default) ?? available[0];
        entry.tabs = {
          path, selected: active?.child.id,
          choices: available.map(({ child, tab }) => ({ id: child.id, label: tab.label ?? child.id, hint: tab.hint })),
        };
        children = active ? [visit(active.child, prior?.children[0], item, active.tab)] : [];
      } else if (node.type === 'each') {
        const items = logic.items?.(env, '');
        const key = logic.key;
        rows = new Map();
        if (Array.isArray(items) && key) {
          for (const one of logic.eachOrder?.(items, state) ?? []) {
            if (remaining === 0) break;
            const id = exprText(readPath(one.item, key));
            if (!id || rows.has(id)) continue;
            const copy = { each_id: node.id, key: id };
            rows.set(id, walk(original, prior?.rows?.get(id) ?? [], { ...one, prefix: `${node.id}/${id}/`, copy }));
          }
        }
        if (node.is_reorderable && Array.isArray(jsonObject(node.items)?.$lit)) {
          entry.each = [...rows].map(([id, row]) => ({ id, children: paintedNodes(row) }));
        }
        children = [...rows.values()].flat();
      } else {
        children = walk(original, prior?.children ?? [], item);
      }
      const painted = paintedNodes(children);
      entry.node = !entry.tabs && !entry.each && node.children && sameList(node.children, painted)
        ? node : { ...node, children: painted };
      return finish({ entry, node: entry.node, children, rows });
    };
    const branches = walk(nodes, before?.branches ?? []);
    if (before && branches === before.branches) return before.projection;
    const entries = new Map<string, Entry>();
    addEntries(branches, entries, byNode);
    const projection = { nodes: paintedNodes(branches), entries };
    held = { snapshot, branches, projection };
    return projection;
  };
}

export function projectLiveNodes(
  nodes: readonly LiveNode[], state: State, localTabs: ReadonlyMap<string, string>, settled = false,
): LiveProjection {
  return createProjector(nodes, settled)({ state, tabs: localTabs });
}

/** Keeps local writes synchronous, including the writes before an owner event. */
export class LiveState {
  private current: Snapshot;
  private listeners = new Set<() => void>();
  private entriesByNode = new WeakMap<LiveNode, Entry>();
  private projectors = new WeakMap<readonly LiveNode[], [ReturnType<typeof createProjector>?, ReturnType<typeof createProjector>?]>();

  constructor(state: State) {
    this.current = { state, tabs: new Map() };
  }

  get = () => this.current;

  entryFor = (node: LiveNode) => this.entriesByNode.get(node);

  project(nodes: readonly LiveNode[], settled = false): LiveProjection {
    const slots = this.projectors.get(nodes) ?? [];
    this.projectors.set(nodes, slots);
    const project = slots[Number(settled)] ??= createProjector(nodes, settled, this.entriesByNode);
    return project(this.current);
  }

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
