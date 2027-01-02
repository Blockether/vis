import { useContext, type ReactNode } from 'react';
import { OpenBrowserSettings } from '@/lib/open-settings';
import { viewports } from '@/lib/browser-viewport';
import type { Viewport } from '@/components/PageSurface';
import type { BrowserHost } from '@/lib/useProfileAction';
import {
  AccountKeyIcon, AppIcon, CameraIcon, CodeIcon, CopyIcon, WebLinkIcon, DeviceIcon, DownloadIcon, MinusIcon, MoreIcon, PlusIcon, PrintIcon,
  RefreshIcon, SearchIcon, SettingsIcon, SignInIcon, TrashIcon, UploadIcon, ZoomIcon,
} from '@/components/Icons';
import { Button } from '@/components/Button';
import { DropdownMenu } from '@/components/DropdownMenu';

function Zoom({ zoom, change, ready }: { zoom: number; change: (value: number) => void; ready: boolean }) {
  function step(label: string, value: number, icon: ReactNode) {
    const disabled = !ready || value === zoom;
    return <Button data-slot="dropdown-menu-item" role="menuitem" size="icon" variant="plain" tabIndex={-1}
      aria-label={label} title={label} aria-disabled={disabled} className="[&_svg]:size-(--icon-row) aria-disabled:opacity-(--disabled-item-opacity)"
      onClick={() => { if (!disabled) change(value); }}>{icon}</Button>;
  }
  return <div className="flex items-center icon-row" onKeyDown={event => {
    if (event.key !== 'ArrowLeft' && event.key !== 'ArrowRight') return;
    const buttons = Array.from(event.currentTarget.querySelectorAll('button'));
    const index = buttons.findIndex(button => button === event.target);
    if (index < 0) return;
    event.preventDefault();
    buttons[(index + (event.key === 'ArrowLeft' ? -1 : 1) + buttons.length) % buttons.length].focus();
  }}>
    <div className="flex items-center icon-row">
      {step('Zoom out', Math.max(0.5, zoom - 0.25), <MinusIcon />)}
      <span className="min-w-[5ch] text-center tabular-nums" aria-live="polite">{Math.round(zoom * 100)}%</span>
      {step('Zoom in', Math.min(2, zoom + 0.25), <PlusIcon />)}
    </div>
    {step('Reset zoom', 1, <RefreshIcon />)}
  </div>;
}

type Props = {
  address?: boolean;
  devtools?: boolean;
  javascript?: boolean;
  profileName?: string;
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

export function BrowserOptions({ address, devtools, javascript, profileName, ready, host, autofill, zoom, changeZoom, devices, device, choose, onSelect }: Props) {
  const settings = useContext(OpenBrowserSettings);
  const selected = !devices ? 'off' : device === 'width' ? 'width' : device?.id ?? 'responsive';
  return <DropdownMenu label="Browser options" icon={<MoreIcon />} align="end" spacious onSelect={id => {
    if (id === 'settings') return settings?.();
    if (id === 'off') return choose(null, false);
    if (id === 'responsive') return choose(null, true);
    if (id === 'width') return choose('width', true);
    const preset = viewports.find(row => row.id === id);
    if (preset) return choose(preset, true);
    onSelect(id);
  }} items={[
    { id: 'copy', icon: <CopyIcon />, label: 'Copy URL', disabled: !(address ?? ready) },
    { id: 'open', icon: <WebLinkIcon />, label: 'Open in browser', disabled: !(address ?? ready) },
    { id: 'before-find', label: '', isSeparator: true },
    { id: 'find', icon: <SearchIcon />, label: 'Find in page', disabled: !ready },
    { id: 'print', icon: <PrintIcon />, label: 'Print', disabled: !ready },
    { id: 'before-zoom', label: '', isSeparator: true },
    { id: 'zoom', icon: <ZoomIcon />, label: 'Zoom', controls: <Zoom ready={ready} zoom={zoom} change={changeZoom} /> },
    { id: 'after-zoom', label: '', isSeparator: true },
    { id: 'device', icon: <DeviceIcon />, label: 'Device toolbar', disabled: !ready, children: [
      { id: 'off', label: 'Off' }, { id: 'responsive', label: 'Responsive' }, { id: 'width', label: 'Fit desktop width' },
      ...viewports.map(({ id }) => ({ id, label: id })),
    ].map(row => ({ ...row, indicator: 'radio', checked: selected === row.id })) },
    { id: 'capture', icon: <CameraIcon />, label: 'Take a screenshot', disabled: !ready },
    ...(devtools ? [{ id: 'devtools', icon: <CodeIcon />, label: 'Open DevTools', disabled: !address }] : []),
    ...(javascript === undefined ? [] : [{ id: 'javascript', icon: <CodeIcon />, label: javascript ? 'Stop JS' : 'Allow JS' }]),
    { id: 'before-profile', label: '', isSeparator: true },
    { id: 'profiles', icon: <AccountKeyIcon />, label: profileName && host !== 'web' ? 'Browser profiles · ' + profileName : 'Browser profiles' },
    { id: 'import', icon: <UploadIcon />, label: 'Import from browser…' },
    { id: 'credentials', icon: <AccountKeyIcon />, label: 'Passwords and autofill', children: [
      ...(host === 'web' ? [] : [{ id: 'autofill', icon: <SignInIcon />, label: 'AutoFill login…', disabled: !autofill }]),
      ...(host === 'desktop' ? [] : [
        { id: 'passwords', icon: <AccountKeyIcon />, label: 'Password manager' }, { id: 'autofillSettings', icon: <SettingsIcon />, label: 'Autofill settings' },
      ]),
    ] },
    { id: 'downloads', icon: <DownloadIcon />, label: 'Downloads' },
    { id: 'history', icon: <AppIcon name="clock" />, label: 'History' },
    { id: 'clear', icon: <TrashIcon />, label: 'Clear browsing data' },
    { id: 'before-settings', label: '', isSeparator: true },
    { id: 'settings', icon: <SettingsIcon />, label: 'Browser settings', disabled: !settings },
  ]} />;
}
