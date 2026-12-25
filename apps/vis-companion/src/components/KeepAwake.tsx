import { useEffect, useRef, useState } from 'react';
import type { GatewayClient } from '../lib/gateway';
import type { GatewayStatus } from '../lib/types';
import { HelpIcon, KeepAwakeIcon } from './icons';
import { ButtonBase } from './ui/button';
import { useDialogFocus } from './ui/use-dialog-focus';
import { Popover, PopoverContent } from './ui/popover';

const choices = [
  ['on', 'On', 'Keep this computer awake continuously'],
  ['agent', 'Agent', 'Stay awake while an agent is working'],
  ['off', 'Off', 'Allow normal system sleep behavior'],
] as const;
const states = { active: 'Active', inactive: 'Inactive', unavailable: 'Unavailable' };
const label = 'Keep computer awake';

/** The last state per gateway. A new screen mounts a new control; it shows this until it reads again. */
const lastStatus = new Map<string, GatewayStatus['keep_awake']>();

export function KeepAwake({ client, compact }: { client: GatewayClient; compact?: boolean }) {
  const [open, setOpen] = useState(false);
  const [mode, setMode] = useState<string>();
  const [status, setStatus] = useState<GatewayStatus['keep_awake']>(() => lastStatus.get(client.base));
  const [saving, setSaving] = useState(false);
  const [error, setError] = useState('');
  const [about, setAbout] = useState<string>();
  const [isAboutShown, setAboutShown] = useState(false);
  const panel = useRef<HTMLDivElement>(null);
  const keyDown = useDialogFocus(panel, () => setOpen(false), undefined, open);

  // The phone list defers settings until the menu opens.
  useEffect(() => {
    if (compact && !open) return;
    const controller = new AbortController();
    const { signal } = controller;
    void client.setting('keep_awake', signal).then(({ value, description }) => {
      if (signal.aborted) return;
      setAbout(description);
      if (typeof value === 'string' && choices.some(([id]) => id === value)) setMode(value);
      else if (open) setError('Sleep mode unavailable');
    }).catch(() => {
      if (!signal.aborted && open) setError('Sleep mode unavailable');
    });
    return () => controller.abort();
  }, [client, open, compact]);

  useEffect(() => {
    const controller = new AbortController();
    const { signal } = controller;
    let timer: ReturnType<typeof setTimeout>;
    function schedule() {
      timer = setTimeout(refresh, open ? 1500 : 15000);
    }
    function refresh() {
      if (document.hidden) return schedule();
      void client.status(signal).catch(() => null).then((result) => {
        if (signal.aborted) return;
        if (result && !result.keep_awake) {
          setOpen(false);
          lastStatus.delete(client.base);
          setStatus(undefined);
          return;
        }
        if (result?.keep_awake) lastStatus.set(client.base, result.keep_awake);
        setStatus(result?.keep_awake);
        schedule();
      });
    }
    void refresh();
    return () => { controller.abort(); clearTimeout(timer); };
  }, [client, open, mode]);

  async function choose(value: string) {
    setSaving(true);
    setError('');
    await client.setSetting('keep_awake', 'value', value).then((saved) => {
      if (typeof saved.value === 'string') setMode(saved.value);
    }).catch(() => setError('Could not save the sleep mode.')).finally(() => setSaving(false));
  }

  const selected = choices.find(([id]) => id === mode)?.[1];
  if (!status && !open) return null;
  const state = status ? states[status] : 'Reconnecting…';
  return <>
    <ButtonBase type="button" aria-label={label} aria-haspopup="dialog" aria-expanded={open}
      title={`${label}: ${state}. The screen can still turn off.`}
      className="app-focus-ring flex h-full shrink-0 items-center justify-center text-dialog-hint transition-colors hover:text-white aria-expanded:text-white"
      onClick={() => { setError(''); setAboutShown(false); setOpen(true); }}>
      <KeepAwakeIcon />
    </ButtonBase>
    <Popover open={open} onOpenChange={setOpen}>
      <PopoverContent ref={panel} tabIndex={-1} onKeyDown={keyDown} label={label} size="menu"
        at={{ left: 0, bottom: 32 }} className="left-auto right-2 w-[min(20rem,calc(100vw-16px))] select-none type-detail text-fg outline-none">
        <div className="flex min-h-10 shrink-0 items-center justify-between gap-(--layout-gap) border-b border-edge px-(--layout-gutter) text-muted">
          <span className="emphasis-label text-fg">{label}</span>
          {about && <ButtonBase type="button" aria-label="What is this?" aria-expanded={isAboutShown} aria-controls="keep-awake-about"
            className="app-focus-ring flex size-6 shrink-0 items-center justify-center hover:text-fg aria-expanded:text-fg"
            onClick={() => setAboutShown((shown) => !shown)}><HelpIcon className="size-(--vis-icon-action)" /></ButtonBase>}
        </div>
        {about && isAboutShown && <p id="keep-awake-about" className="border-b border-edge px-(--layout-md) py-(--layout-sm) text-justify type-caption text-muted">{about}</p>}
        <div className="overflow-y-auto">
          {!selected && <p role="status" className="px-(--layout-md) py-(--layout-sm) text-muted">{error || 'Loading…'}</p>}
          {selected && choices.map(([id, name, hint]) => (
            <ButtonBase key={id} type="button" aria-label={`${name} ${hint}`} aria-pressed={mode === id} disabled={saving}
              className="group app-focus-ring flex w-full flex-col px-(--layout-md) py-(--layout-compact) text-left hover:bg-hover aria-pressed:bg-accent aria-pressed:text-accent-foreground"
              onClick={() => void choose(id)}>
                <span className="emphasis-label">{name}</span>
                <span className="type-caption text-muted group-aria-pressed:text-current/70">{hint}</span>
            </ButtonBase>
          ))}
          {selected && error && <p role="alert" className="px-(--layout-md) py-(--layout-xs) text-err">{error}</p>}
        </div>
      </PopoverContent>
    </Popover>
  </>;
}
