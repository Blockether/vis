export const machines = [
  { id: 'local', name: 'This device', address: 'This device' },
  { id: 'remote', name: 'kate140', address: 'kate140-7890.mikrus.cloud' },
] as const;

export type Machine = (typeof machines)[number]['id'];

export const projects = [
  { id: 'companion', name: 'Vis Companion', path: '~/vis' },
  { id: 'runtime', name: 'Python Runtime', path: '~/vis-python-runtime' },
  { id: 'docs', name: 'Extension Center', path: '~/vis-docs' },
] as const;

export const sessions = [
  { id: 'nav', title: 'Companion navigation', project: 'companion', machine: 'local', pinned: true, state: 'live', age: 'now', request: 'Can we give Board and Automations a home without losing the session list?', answer: 'I made four desktop layouts and two phone layouts. They share the same projects and transcript so we can compare the navigation directly.' },
  { id: 'compiler', title: 'React Compiler checks', project: 'companion', machine: 'local', pinned: true, state: 'unread', age: '12m', request: 'Check which components the compiler skips.', answer: 'The lint check now reports new skips by file and function. The existing list can only shrink.' },
  { id: 'mobile', title: 'iOS keyboard inset', project: 'companion', machine: 'remote', pinned: false, state: 'waiting', age: '36m', request: 'Keep the composer visible when the keyboard opens.', answer: 'I tested the layout with the keyboard open and closed. The composer now follows the visible viewport.' },
  { id: 'runtime', title: 'Native runtime smoke test', project: 'runtime', machine: 'remote', pinned: false, state: 'idle', age: '1h', request: 'Verify that the packaged runtime can start a sandbox.', answer: 'The runtime started, loaded the example, and returned its output.' },
  { id: 'plugins', title: 'Extension quick start', project: 'docs', machine: 'local', pinned: false, state: 'idle', age: '2h', request: 'Draft a short example for the Extension Center.', answer: 'The example now shows how to register a command and where it appears.' },
] as const;

export type Session = (typeof sessions)[number];

export const destinations = {
  sessions: { label: 'Sessions', badge: 1, badgeLabel: '1 unread' },
  board: { label: 'Board', badge: 2, badgeLabel: '2 items to review' },
  automations: { label: 'Automations', badge: 3, badgeLabel: '3 active' },
  improve: { label: 'Improve', badge: 1, badgeLabel: '1 suggestion' },
  usage: { label: 'Usage', badge: 0, badgeLabel: '' },
  settings: { label: 'Settings', badge: 0, badgeLabel: '' },
  search: { label: 'Search', badge: 0, badgeLabel: '' },
  commands: { label: 'Commands', badge: 0, badgeLabel: '' },
} as const;

export type Destination = keyof typeof destinations;

export const automations = [
  { name: 'Morning triage', machine: 'This device', schedule: 'Weekdays at 09:00', status: 'Scheduled' },
  { name: 'Refresh compiler report', machine: 'This device', schedule: 'After a build', status: 'Running' },
  { name: 'Weekly runtime check', machine: 'kate140-7890.mikrus.cloud', schedule: 'Mondays at 10:00', status: 'Scheduled' },
];
