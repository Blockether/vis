import { useEffect, useRef, useState } from 'react';
import type { GatewayClient } from '../lib/gateway';
import type { GatewayStatus } from '../lib/types';
import { KeepAwakeIcon } from './icons';
import { ButtonBase } from './ui/button';
import { useDialogFocus } from './ui/dialog';
import { Popover, PopoverContent } from './ui/popover';

const choices = [
  ['on', 'On', 'Keep this computer awake continuously'],
  ['agent', 'Agent', 'Stay awake while an agent is working'],
  ['off', 'Off', 'Allow normal system sleep behavior'],
] as const;
const states = { active: 'Active', inactive: 'Inactive', unavailable: 'Unavailable' };
const label = 'Keep computer awake';

export function KeepAwake({ client }: { client: GatewayClient }) {
  const [open, setOpen] = useState(false);
  const [mode, setMode] = useState<string>();
  const [status, setStatus] = useState<GatewayStatus['keep_awake']>();
  const [saving, setSaving] = useState(false);
  const [error, setError] = useState('');
  const panel = useRef<HTMLDivElement>(null);
  const keyDown = useDialogFocus(panel, () => setOpen(false), undefined, open);

  useEffect(() => {
    if (!open) return;
    const controller = new AbortController();
    const { signal } = controller;
    void client.setting('keep_awake', signal).then(({ value }) => {
      if (signal.aborted) return;
      if (typeof value === 'string' && choices.some(([id]) => id === value)) setMode(value);
      else setError('Sleep mode unavailable');
    }).catch(() => {
      if (!signal.aborted) setError('Sleep mode unavailable');
    });
    return () => controller.abort();
  }, [client, open]);

  useEffect(() => {
    const controller = new AbortController();
    const { signal } = controller;
    let timer: ReturnType<typeof setTimeout>;
    async function refresh() {
      if (!document.hidden) {
        const result = await client.status(signal).catch(() => null);
        if (signal.aborted) return;
        if (result && !result.keep_awake) {
          setOpen(false);
          setStatus(undefined);
          return;
        }
        setStatus(result?.keep_awake);
      }
      timer = setTimeout(() => void refresh(), open ? 1500 : 15000);
    }
    void refresh();
    return () => { controller.abort(); clearTimeout(timer); };
  }, [client, open, mode]);

  async function choose(value: string) {
    setSaving(true);
    setError('');
    try {
      const saved = await client.setSetting('keep_awake', 'value', value);
      if (typeof saved.value === 'string') setMode(saved.value);
    } catch {
      setError('Could not save the sleep mode.');
    } finally {
      setSaving(false);
    }
  }

  const selected = choices.find(([id]) => id === mode)?.[1];
  if (!status && !open) return null;
  const state = status ? states[status] : 'Reconnecting…';
  return <>
    <ButtonBase type="button" aria-label={label} aria-haspopup="dialog" aria-expanded={open}
      title={`${label}: ${state}. The screen can still turn off.`}
      className={`app-focus-ring flex h-full shrink-0 items-center justify-center px-2 hover:bg-hover aria-expanded:bg-hover ${
        status === 'active' ? 'text-accent-ink' : status === 'unavailable' ? 'text-warn' : 'text-muted'}`}
      onClick={() => { setError(''); setMode(undefined); setOpen(true); }}>
      <KeepAwakeIcon />
    </ButtonBase>
    <Popover open={open} onOpenChange={setOpen}>
      <PopoverContent ref={panel} tabIndex={-1} onKeyDown={keyDown} label={label} size="menu"
        at={{ left: 0, bottom: 32 }} className="left-auto right-2 w-[min(20rem,calc(100vw-16px))] text-ui text-fg outline-none">
        <div className="flex min-h-10 shrink-0 items-center justify-between gap-2 border-b border-edge px-3 text-muted">
          <span className="font-medium text-fg">{label}</span>
          <span role="status">{selected ? `${selected} · ${state}` : null}</span>
        </div>
        <div className="overflow-y-auto">
          {!selected && <p role="status" className="px-3 py-2 text-muted">{error || 'Loading…'}</p>}
          {selected && choices.map(([id, name, hint]) => (
            <ButtonBase key={id} type="button" aria-label={`${name} ${hint}`} aria-pressed={mode === id} disabled={saving}
              className="app-focus-ring flex w-full items-center gap-2 px-3 py-1.5 text-left hover:bg-hover aria-pressed:bg-hover"
              onClick={() => void choose(id)}>
              <span className="flex w-3 shrink-0 justify-center" aria-hidden="true">
                {mode === id && <span className="size-1.5 rounded-full bg-current" />}
              </span>
              <span className="flex flex-col">
                <span className="font-medium">{name}</span>
                <span className="text-meta text-muted">{hint}</span>
              </span>
            </ButtonBase>
          ))}
          {selected && error && <p role="alert" className="px-3 py-1 text-err">{error}</p>}
        </div>
      </PopoverContent>
    </Popover>
  </>;
}
