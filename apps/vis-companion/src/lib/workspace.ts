import { randomUuid } from './uuid';

export const titles = { files: 'Files', review: 'Review', browser: 'Browser', processes: 'Tasks', live: 'Live' };
export type PluginKind = `plugin:${string}`;
export type Kind = keyof typeof titles | PluginKind;
export function isPlugin(kind: Kind): kind is PluginKind {
  return typeof kind === 'string' && kind.startsWith('plugin:') && kind.length > 7;
}
// Tools are available in the group menu but never open by themselves.
export function isPanelTool(kind: Kind): kind is 'browser' | PluginKind {
  return kind === 'browser' || isPlugin(kind);
}
export type Tab = { id: string; kind: Kind };
export type Group = { id: string; tabs: Tab[]; active: string };
export type Split = { id: string; across: boolean; ratio: number; first: Tree; second: Tree };
export type Tree = Group | Split;
export type Edge = 'left' | 'right' | 'top' | 'bottom';
export type Box = { x: number; y: number; w: number; h: number };
export const full: Box = { x: 0, y: 0, w: 100, h: 100 };

export function groups(tree: Tree): Group[] {
  return 'tabs' in tree ? [tree] : [...groups(tree.first), ...groups(tree.second)];
}

export function change(tree: Tree, id: string, replace: (node: Tree) => Tree): Tree {
  if (tree.id === id) return replace(tree);
  if ('tabs' in tree) return tree;
  return { ...tree, first: change(tree.first, id, replace), second: change(tree.second, id, replace) };
}

export function remove(tree: Tree, id: string): Tree | null {
  if ('tabs' in tree) {
    const index = tree.tabs.findIndex(tab => tab.id === id);
    if (index < 0) return tree;
    const tabs = tree.tabs.filter(tab => tab.id !== id);
    if (!tabs.length) return null;
    return { ...tree, tabs, active: tree.active === id ? (tabs[index] ?? tabs[index - 1]).id : tree.active };
  }
  const first = remove(tree.first, id);
  const second = remove(tree.second, id);
  return first && second ? { ...tree, first, second } : first ?? second;
}

// Temporary loss of a session feature must not destroy its saved dock position.
export function visible(tree: Tree, kinds: Kind[]): Tree | null {
  if ('tabs' in tree) {
    const tabs = tree.tabs.filter(tab => kinds.includes(tab.kind));
    if (!tabs.length) return null;
    return { ...tree, tabs, active: tabs.some(t => t.id === tree.active) ? tree.active : tabs[0].id };
  }
  const first = visible(tree.first, kinds);
  const second = visible(tree.second, kinds);
  return first && second ? { ...tree, first, second } : first ?? second;
}

export function dock(tree: Tree, tab: Tab, target: Group, edge?: Edge, before?: string): Tree {
  if (before === tab.id || (target.tabs.length === 1 && target.tabs[0].id === tab.id)) return tree;
  const rest = remove(tree, tab.id);
  if (!rest) return tree;
  return change(rest, target.id, node => {
    if (!('tabs' in node)) return node;
    if (!edge) {
      const tabs = [...node.tabs];
      const index = tabs.findIndex(item => item.id === before);
      tabs.splice(index < 0 ? tabs.length : index, 0, tab);
      return { ...node, tabs, active: tab.id };
    }
    const group = { id: randomUuid(), tabs: [tab], active: tab.id };
    const leading = edge === 'left' || edge === 'top';
    return { id: randomUuid(), across: edge === 'left' || edge === 'right', ratio: 0.5,
      first: leading ? group : node, second: leading ? node : group };
  });
}

// Keep tab surfaces as siblings. Reparenting an iframe reloads the document.
export function layout(tree: Tree, box = full): { node: Tree; box: Box }[] {
  const here = { node: tree, box };
  if ('tabs' in tree) return [here];
  const { x, y, w, h } = box;
  const width = w * tree.ratio;
  const height = h * tree.ratio;
  return [here,
    ...layout(tree.first, tree.across ? { ...box, w: width } : { ...box, h: height }),
    ...layout(tree.second, tree.across ? { ...box, x: x + width, w: w - width } : { ...box, y: y + height, h: h - height }),
  ];
}

export function initial(kinds: Kind[], selected: string): Group {
  return { id: 'main', active: selected, tabs: kinds.map(kind => ({ id: kind, kind })) };
}

type Saved = { tree: Tree; focus: string; available: string };

export function restore(key: string, kinds: Kind[], selected: string): Saved {
  const seen = new Set<string>();
  function unique(id: string) {
    if (!id || typeof id !== 'string' || seen.has(id)) return false;
    seen.add(id);
    return true;
  }
  function valid(node: Tree): boolean {
    if (!unique(node.id)) return false;
    if ('tabs' in node) return Array.isArray(node.tabs) && node.tabs.some(t => t.id === node.active)
      && node.tabs.every(t => unique(t.id) && (Object.hasOwn(titles, t.kind) || isPlugin(t.kind)) && (t.kind === 'browser' || t.kind === 'files' || t.id === t.kind));
    return typeof node.across === 'boolean' && Number.isFinite(node.ratio) && node.ratio >= 0.1 && node.ratio <= 0.9
      && valid(node.first) && valid(node.second);
  }
  try {
    const saved: Saved = JSON.parse(localStorage.getItem(key) ?? 'null');
    if (saved && typeof saved.available === 'string' && valid(saved.tree)) return saved;
  } catch { /* Storage may be unavailable. */ }
  const defaults = kinds.filter(kind => !isPanelTool(kind) || selected === kind);
  return { tree: initial(defaults, selected), focus: 'main', available: kinds.join(',') };
}

export function position({ x, y, w, h }: Box) {
  return { left: x + '%', top: y + '%', width: w + '%', height: h + '%' };
}
