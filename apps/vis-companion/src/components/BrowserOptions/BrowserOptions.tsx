import { useContext, useEffect, type ReactNode } from 'react';
import { BrowserComposer } from '@/lib/browser-composer';
import { OpenBrowserSettings } from '@/lib/open-settings';
import { viewports } from '@/lib/browser-viewport';
import type { Viewport } from '@/components/PageSurface/PageSurface';
import type { BrowserHost } from '@/lib/useProfileAction';
import { MinusIcon, MoreIcon, PlusIcon, RefreshIcon } from '@/components/Icons/Icons';
import { Button } from '@/components/Button/Button';
import { iconSize } from '@/lib/ui/classes';
import { DropdownMenu } from '@/components/DropdownMenu/DropdownMenu';

function Zoom({ zoom, change, ready }: { zoom: number; change: (value: number) => void; ready: boolean }) {
  function step(label: string, value: number, icon: ReactNode) {
    const disabled = !ready || value === zoom;
    return <Button data-slot="dropdown-menu-item" role="menuitem" size="icon" variant="ghost" tabIndex={-1}
      aria-label={label} title={label} aria-disabled={disabled} className="aria-disabled:opacity-(--disabled-item-opacity)"
      onClick={() => { if (!disabled) change(value); }}>{icon}</Button>;
  }
  return <div className="flex items-center gap-(--layout-icon-gap)" onKeyDown={event => {
    if (event.key !== 'ArrowLeft' && event.key !== 'ArrowRight') return;
    const buttons = Array.from(event.currentTarget.querySelectorAll('button'));
    const index = buttons.findIndex(button => button === event.target);
    if (index < 0) return;
    event.preventDefault();
    buttons[(index + (event.key === 'ArrowLeft' ? -1 : 1) + buttons.length) % buttons.length].focus();
  }}>
    <div className="flex items-center gap-(--layout-icon-gap)">
      {step('Zoom out', Math.max(0.5, zoom - 0.25), <MinusIcon className={iconSize.row} />)}
      <span className="min-w-[5ch] text-center tabular-nums" aria-live="polite">{Math.round(zoom * 100)}%</span>
      {step('Zoom in', Math.min(2, zoom + 0.25), <PlusIcon className={iconSize.row} />)}
    </div>
    {step('Reset zoom', 1, <RefreshIcon className={iconSize.row} />)}
  </div>;
}

type Props = {
  session: string;
  focused: boolean;
  ready: boolean;
  host: BrowserHost;
  autofill: boolean;
  zoom: number;
  changeZoom: (factor: number) => void;
  devices: boolean;
  device: Viewport;
  choose: (value: Viewport, enabled: boolean) => void;
  onSelect: (id: string) => void;
};

export function BrowserOptions({ session, focused, ready, host, autofill, zoom, changeZoom, devices, device, choose, onSelect }: Props) {
  const settings = useContext(OpenBrowserSettings);
  const composer = useContext(BrowserComposer);
  const hidden = composer?.hiddenBy === session;
  const hide = composer?.hide;
  useEffect(() => {
    if (hidden && focused) return () => hide?.(null);
  }, [hidden, focused, hide]);
  const selected = !devices ? 'off' : device === 'width' ? 'width' : device?.id ?? 'responsive';
  return <DropdownMenu label="Browser options" icon={<MoreIcon />} align="end" spacious onSelect={id => {
    if (id === 'settings') return settings?.();
    if (id === 'composer') return hide?.(hidden ? null : session);
    if (id === 'off') return choose(null, false);
    if (id === 'responsive') return choose(null, true);
    if (id === 'width') return choose('width', true);
    const preset = viewports.find(row => row.id === id);
    if (preset) return choose(preset, true);
    onSelect(id);
  }} items={[
    { id: 'find', label: 'Find in page', disabled: !ready },
    { id: 'print', label: 'Print', disabled: !ready },
    { id: 'before-zoom', label: '', isSeparator: true },
    { id: 'zoom', label: 'Zoom', controls: <Zoom ready={ready} zoom={zoom} change={changeZoom} /> },
    { id: 'after-zoom', label: '', isSeparator: true },
    { id: 'composer', label: hidden ? 'Show composer' : 'Hide composer', disabled: !hide },
    { id: 'after-composer', label: '', isSeparator: true },
    { id: 'device', label: 'Device toolbar', children: [
      { id: 'off', label: 'Off' }, { id: 'responsive', label: 'Responsive' }, { id: 'width', label: 'Fit desktop width' },
      ...viewports.map(({ id }) => ({ id, label: id })),
    ].map(row => ({ ...row, indicator: 'radio', checked: selected === row.id })) },
    { id: 'capture', label: 'Take a screenshot', disabled: !ready },
    { id: 'before-profile', label: '', isSeparator: true },
    { id: 'import', label: 'Import from browser…' },
    { id: 'credentials', label: 'Passwords and autofill', children: [
      ...(host === 'web' ? [] : [{ id: 'autofill', label: 'AutoFill login…', disabled: !autofill }]),
      ...(host === 'desktop' ? [] : [
        { id: 'passwords', label: 'Password manager' }, { id: 'autofillSettings', label: 'Autofill settings' },
      ]),
    ] },
    { id: 'downloads', label: 'Downloads' },
    { id: 'history', label: 'History' },
    { id: 'clear', label: 'Clear browsing data' },
    { id: 'before-settings', label: '', isSeparator: true },
    { id: 'settings', label: 'Browser settings', disabled: !settings },
  ]} />;
}
