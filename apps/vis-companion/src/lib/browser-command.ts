export const keys = ['Enter', 'Escape', 'Tab', 'Space', 'ArrowUp', 'ArrowDown', 'ArrowLeft', 'ArrowRight', 'Backspace', 'Home', 'End', 'PageUp', 'PageDown'] as const;
export const directions = ['up', 'down', 'left', 'right'] as const;

export type PageCommand =
  | { kind: 'screenshot' }
  | { kind: 'snapshot' | 'console' | 'trace.start' | 'trace.stop' | 'trace.analyze' | 'heap.snapshot' | 'detach' }
  | { kind: 'evaluate'; expression: string }
  | { kind: 'network.list'; filter?: string }
  | { kind: 'network.wait'; filter: string }
  | { kind: 'network.get'; id: string }
  | { kind: 'wait' | 'find'; text: string }
  | { kind: 'click'; ref: string }
  | { kind: 'fill'; ref: string; text: string }
  | { kind: 'press'; key: typeof keys[number] }
  | { kind: 'scroll'; direction: typeof directions[number] };

export type BrowserCommand = Exclude<PageCommand, { kind: 'screenshot' }>;

// Local controls on the cooperating frame port. Never registered as agent tools.
export type BrowserUiCommand = { kind: 'find-in-page'; text: string; backwards: boolean };
