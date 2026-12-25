import { useId } from 'react';
import { useChunkDisclosure } from '../lib/chunk-hold';
import type { AgentsAgent } from '../lib/wire.generated';

type Stage = {
  key: string;
  label: string;
  agent?: AgentsAgent;
  inputs: Stage[];
  level: number;
  slot: number;
};

export function stageGraph(rows: readonly AgentsAgent[]) {
  const nodes = new Map<string, Stage>();
  function get(parent: string, id: string) {
    const key = JSON.stringify([parent, id]);
    let node = nodes.get(key);
    if (!node) {
      node = { key, label: id.toUpperCase(), inputs: [], level: 0, slot: 0 };
      nodes.set(key, node);
    }
    return node;
  }
  for (const agent of rows) {
    if (agent.id) get(agent.parent_id, agent.id).agent = agent;
  }
  const linked = new Set<Stage>();
  for (const agent of rows) {
    if (!agent.after?.length) continue;
    const target = get(agent.parent_id, agent.id ?? agent.session_id);
    target.agent = agent;
    target.inputs = [...new Set(agent.after)].map(id => get(agent.parent_id, id));
    linked.add(target);
    for (const input of target.inputs) linked.add(input);
  }
  const stages = [...nodes.values()];
  // Work back from the outputs so short branches meet the next stage without a detour.
  const pending = new Set(linked);
  const levels: Stage[][] = [];
  while (pending.size) {
    const inputs = new Set([...pending].flatMap(node => node.inputs));
    const ready = [...pending].filter(node => !inputs.has(node));
    if (!ready.length) break;
    for (const node of ready) pending.delete(node);
    levels.unshift(ready);
  }
  // Agents without a dependency link still belong to the team, so they start with the first stage.
  if (levels.length) {
    const first = new Set(levels[0]);
    levels[0] = stages.filter(node => !linked.has(node) || first.has(node));
  }
  for (const [level, group] of levels.entries()) {
    for (const [slot, node] of group.entries()) {
      node.level = level;
      node.slot = slot;
    }
  }
  const breadth = Math.max(0, ...levels.map(level => level.length));
  const nodeWidth = Math.max(48, ...stages.map(node => 26 + 8 * node.label.length));
  return { levels, breadth, nodeWidth };
}

export function stageLayout(graph: ReturnType<typeof stageGraph>, available: number) {
  const { levels, breadth, nodeWidth } = graph;
  const depth = levels.length;
  const vertical = available > 0 && available < depth * (nodeWidth + 32) && breadth < depth;
  const step = vertical ? 78 : nodeWidth + 48;
  const gap = vertical ? nodeWidth + 10 : 48;
  const width = vertical ? breadth * gap : (depth - 1) * step + nodeWidth + 8;
  const height = vertical ? (depth - 1) * step + 48 : breadth * gap;
  function point(node: Stage) {
    const across = (node.slot - (levels[node.level].length - 1) / 2) * gap;
    const along = (node.level - (depth - 1) / 2) * step;
    return { x: width / 2 + (vertical ? across : along), y: height / 2 + (vertical ? along : across) };
  }
  function path(from: Stage, to: Stage, index: number) {
    const a = point(from);
    const b = point(to);
    const xy = (along: number, across: number) => vertical ? `${across} ${along}` : `${along} ${across}`;
    const start = vertical ? a.y + 16 : a.x + nodeWidth / 2;
    const end = vertical ? b.y - 16 : b.x - nodeWidth / 2;
    const origin = vertical ? a.x : a.y;
    const center = vertical ? b.x : b.y;
    const offset = (index - (to.inputs.length - 1) / 2) * Math.min(5, 14 / to.inputs.length);
    const target = origin === center ? center : center + offset;
    const arrow = vertical ? 'm -3 -4 l 3 4 3 -4' : 'm -4 -3 l 4 3 -4 3';
    const move = 'M' + xy(start, origin);
    const finish = 'L' + xy(end, target) + ' ' + arrow;
    if (to.level > from.level + 1) {
      // Go around the labels in the intervening levels.
      return `${move} L${xy(start + 20, origin)} L${xy(start + 20, 2)} L${xy(end - 20, 2)} L${xy(end - 20, target)} ${finish}`;
    }
    if (origin === target) return `${move} ${finish}`;
    // Keep the middle straight and round the same length at each end.
    const delta = target - origin;
    const fraction = 8 / Math.hypot(end - start - 16, delta);
    const dx = (end - start - 16) * fraction;
    const dy = delta * fraction;
    return [
      move,
      `Q${xy(start + 8, origin)} ${xy(start + 8 + dx, origin + dy)}`,
      `L${xy(end - 8 - dx, target - dy)}`,
      `Q${xy(end - 8, target)} ${xy(end, target)}`,
      arrow,
    ].join(' ');
  }
  return { width, height, point, path };
}

export function useTeamStages() {
  const [open, setOpen] = useChunkDisclosure('team-stages');
  return { id: useId(), open, setOpen };
}

export type StageControl = ReturnType<typeof useTeamStages>;
