import { createContext, useRef, useState } from 'react';
import { useSaveStatus, type SaveStatus } from './use-save-status';

export const NestedFieldStatus = createContext<(path: string) => SaveStatus>(() => 'idle');

type Values = Record<string, string>;
type Write = { values: Values; save: () => Promise<boolean>; leave?: () => void };
const changes = (values: Values, base: Values) => Object.keys(values).filter((key) => values[key] !== base[key]);

/** Each request writes a whole record. Keep the next input live and serialize snapshots. */
export function useFieldSaves(values: Values) {
  const { status, setStatus } = useSaveStatus();
  const [base, setBase] = useState<Values>(values);
  const [attempt, setAttempt] = useState<Values>({});
  const [fields, setFields] = useState<string[]>([]);
  const [closing, setClosing] = useState(false);
  const queue = useRef<{ running?: Write; next?: Write }>({});

  function begin(initial: Values) {
    setBase(initial);
    setFields([]);
    setAttempt({});
    setClosing(false);
    setStatus('idle');
    queue.current = {};
  }

  async function commit(save: Write['save'], leave?: () => void) {
    const jobs = queue.current;
    const job = { values, save, leave };
    if (jobs.running) {
      if (changes(values, jobs.running.values).length) jobs.next = job;
      else {
        jobs.next = undefined;
        jobs.running.leave = leave;
      }
      if (leave) setClosing(true);
      return;
    }
    let previous = base;
    let current: Write | undefined = job;
    while (current) {
      const changed = changes(current.values, previous);
      if (!changed.length) {
        current.leave?.();
        break;
      }
      jobs.running = current;
      setClosing(!!current.leave);
      setFields(changed);
      setAttempt(current.values);
      setStatus('saving');
      const ok = await current.save().catch(() => false);
      if (jobs !== queue.current) return;
      if (ok) {
        previous = current.values;
        setBase(previous);
        setStatus('saved');
        if (!jobs.next) current.leave?.();
      } else setStatus('error');
      current = jobs.next;
      jobs.running = jobs.next = undefined;
    }
    setClosing(false);
  }

  function field(key: string): SaveStatus {
    if (fields.includes(key) && values[key] === attempt[key]) return status;
    if (status === 'saving' && attempt[key] !== values[key]) return 'dirty';
    return base[key] !== values[key] ? 'dirty' : 'idle';
  }

  const dirty = changes(values, base).length > 0;
  const summary: SaveStatus = status === 'saving' ? status
    : dirty ? status === 'error' && !changes(values, attempt).length ? 'error' : 'dirty'
    : status === 'saved' ? status : 'idle';
  return { begin, commit, field, summary, closing, dirty };
}
