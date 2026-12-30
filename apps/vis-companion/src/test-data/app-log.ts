import type { ViewLogEntry } from '@/lib/wire.generated';

const at = new Date(2027, 0, 12, 14, 3, 7, 42).getTime();
export const APP_LOG: ViewLogEntry[] = [
  { seq: 1, at, level: 'info', source: 'app', message: 'Loaded 240 rows.' },
  { seq: 2, at: at + 180, level: 'debug', source: 'app', message: 'The cache holds the last 7 days.' },
  { seq: 3, at: at + 950, level: 'warn', source: 'host', message: 'The refresh took 2.4 s. The limit is 5 s.' },
  { seq: 4, at: at + 1210, level: 'error', source: 'host', message: 'The callback "refresh" failed.',
    detail: 'TypeError: rows is undefined\n  at refresh (app.ts:41:12)\n  at run (host.ts:88:5)' },
];
