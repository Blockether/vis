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
      className={`app-focus-ring flex h-full shrink-0 items-center justify-center w-5 hover:bg-hover aria-expanded:bg-transparent ${
        status === 'active' ? 'text-accent-ink' : status === 'unavailable' ? 'text-warn' : 'text-muted'}`}
      onClick={() => { setError(''); setMode(undefined); setOpen(true); }}>
      <KeepAwakeIcon />
    </ButtonBase>
    <Popover open={open} onOpenChange={setOpen}>
      <PopoverContent ref={panel} tabIndex={-1} onKeyDown={keyDown} label={label} size="menu"
        at={{ left: 0, bottom: 34 }} className="left-auto right-[7px] w-[min(16rem,calc(100vw-16px))] rounded-[12px] border-current/8 shadow-[0_6px_24px_rgb(0_0_0/0.07),0_1px_3px_rgb(0_0_0/0.04)] [font-family:system-ui,sans-serif] text-fg blockether-light:bg-[white] blockether-light:text-[black] outline-none">
        <div className="flex min-h-9 shrink-0 items-center justify-between gap-1 border-b border-current/10 px-4 text-ui text-current/60">
          <span className="font-semibold">{label}</span>
          <span role="status">{selected ? `${selected} · ${state}` : null}</span>
        </div>
        <div className="overflow-y-auto p-1.5">
          {!selected && <p role="status" className="px-2.5 py-2 text-body text-muted">{error || 'Loading…'}</p>}
          {selected && choices.map(([id, name, hint]) => (
            <ButtonBase key={id} type="button" aria-label={`${name} ${hint}`} aria-pressed={mode === id} disabled={saving}
              className="app-focus-ring flex w-full items-center rounded-[8px] px-1 py-1 text-left hover:bg-current/4 aria-pressed:bg-current/7"
              onClick={() => void choose(id)}>
              <span className="flex w-7 shrink-0 justify-center" aria-hidden="true">
                {mode === id && <span className="size-[7px] rounded-[50%] bg-current" />}
              </span>
              <span className="flex flex-col">
                <span className="text-title">{name}</span>
                <span className={`text-ui text-current/60 ${id === 'on' ? 'max-w-[10rem]' : ''}`}>{hint}</span>
              </span>
            </ButtonBase>
          ))}
          {selected && error && <p role="alert" className="px-3 py-1 text-ui text-err">{error}</p>}
        </div>
      </PopoverContent>
    </Popover>
  </>;
}
