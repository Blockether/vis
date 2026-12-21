import { createContext } from 'react';

/**
 * A team on one line: a status dot for each agent, `TEAM ●●● +2 more`, then its time at the right, like the time of a
 * digest row. `action` stands after the time, at the end of the line. `labelId` names the word and the time `${labelId}-team` and `${labelId}-time`, so a control can
 * take them as its name.
 */
export const TeamView = createContext<'mix' | 'codex' | 'claude' | 'original' | 'progress' | 'focus' | 'time'>('original');

export type ArrowMode = 'requires' | 'flow' | 'fork' | 'horizontal' | 'vertical' | 'inline';
export const TeamArrows = createContext<ArrowMode>('horizontal');
