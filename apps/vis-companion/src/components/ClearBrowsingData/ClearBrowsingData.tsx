import { useId, useState } from 'react';
import type { useBrowserHistory } from '@/lib/browser-history';
import { CheckIcon } from '@/components/Icons/Icons';
import { Button } from '@/components/Button/Button';
import { Checkbox } from '@/components/Checkbox/Checkbox';
import { DropdownMenu } from '@/components/DropdownMenu/DropdownMenu';
import { ToggleGroup, ToggleGroupItem } from '@/components/ToggleGroup/ToggleGroup';
import { browserError, type BrowserHost, type useProfileAction } from '@/lib/useProfileAction';

const hour = 3_600_000;
const periods = [
  { id: 'minutes', label: 'Last 15 minutes', duration: hour / 4 },
  { id: 'hour', label: 'Last hour', duration: hour },
  { id: 'day', label: 'Last 24 hours', duration: 24 * hour },
  { id: 'week', label: 'Last 7 days', duration: 7 * 24 * hour },
  { id: 'month', label: 'Last 4 weeks', duration: 28 * 24 * hour },
  { id: 'all', label: 'All time', duration: 0 },
];

type Props = {
  host: BrowserHost;
  call: ReturnType<typeof useProfileAction>;
  recent: ReturnType<typeof useBrowserHistory>;
  close(): void;
};

function DataType({ label, detail, checked, select, disabled }: {
  label: string;
  detail: string;
  checked: boolean;
  select(value: boolean): void;
  disabled: boolean;
}) {
  const hint = useId();
  return <Checkbox variant="bare" className="m-0 w-full py-(--layout-md)" disabled={disabled}
    aria-label={label} aria-describedby={hint} checked={checked} onCheckedChange={select}>
    <span className="block type-ui emphasis-strong">{label}</span>
    <span id={hint} className="mt-(--layout-xs) block type-control-caption text-dialog-hint">{detail}</span>
  </Checkbox>;
}

export function ClearBrowsingData({ host, call, recent, close }: Props) {
  const [period, choose] = useState(periods[1]);
  // Use one cutoff for the displayed count, local history and WebKit.
  const [now] = useState(Date.now);
  const [history, selectHistory] = useState(true);
  const [sites, selectSites] = useState(false);
  const [cache, selectCache] = useState(false);
  const [passwords, selectPasswords] = useState(false);
  const [confirm, ask] = useState(false);
  const [pending, busy] = useState(false);
  const [error, fail] = useState('');
  const since = period.duration ? now - period.duration : 0;
  const pages = recent.pages.filter(page => !since || (page.visitedAt !== null && page.visitedAt >= since));
  const visible = periods.filter((item, index) => index < 3 || item.id === 'all' || item === period);
  const more = periods.filter(item => !visible.includes(item));
  function change(id: string) {
    const next = periods.find(item => item.id === id);
    if (!next) return;
    if (next.duration) selectPasswords(false);
    choose(next);
  }
  async function clear() {
    if (pending) return;
    if (passwords && !confirm) return ask(true);
    busy(true);
    fail('');
    let removed = false;
    try {
      if (passwords && host !== 'web' && !since) {
        await call({ kind: 'clearPasswords' });
        selectPasswords(false);
        removed = true;
      }
      if ((sites || cache) && host === 'mac') {
        await call({ kind: 'clearData', since, data: sites && cache ? 'both' : sites ? 'sites' : 'cache' });
      }
      if (history) recent.remove(pages);
      close();
    } catch (reason) {
      fail((removed ? 'Imported passwords removed. ' : '') + browserError(reason));
      ask(false);
      busy(false);
    }
  }
  function cancel() {
    if (pending) return;
    if (confirm) ask(false);
    else close();
  }
  return <section aria-label="Delete browsing data" aria-busy={pending}
    className="min-h-0 flex-1 overflow-y-auto bg-panel type-ui text-fg"
    onKeyDown={event => {
      if (event.key !== 'Escape') return;
      event.stopPropagation();
      cancel();
    }}>
    <div className="mx-auto flex w-full max-w-xl flex-col gap-(--layout-lg) p-(--layout-gutter) @sm:p-(--layout-xl)">
      <h2 className="type-title emphasis-heading">Delete browsing data</h2>
      <div hidden={confirm}>
        <div className="mb-(--layout-md) flex flex-wrap items-center gap-(--layout-compact)">
          <ToggleGroup type="single" variant="spaced" className="contents" aria-label="Time range" disabled={pending} value={period.id} onValueChange={change}>
            {visible.map(item => <ToggleGroupItem key={item.id} value={item.id}>
              {item === period && <CheckIcon className="size-(--icon-mark)" />}{item.label}
            </ToggleGroupItem>)}
          </ToggleGroup>
          <DropdownMenu label="More" variant="outline" className="min-h-(--layout-control-height) px-(--layout-sm) type-compact-control"
            items={more} disabled={pending} onSelect={change} />
        </div>
        <div className="border-y border-edge">
          <DataType label="Browsing history" detail={pages.length === 1 ? '1 item' : pages.length + ' items'}
            checked={history} disabled={pending} select={selectHistory} />
          {host === 'mac' && <>
            <DataType label="Cookies and other site data" detail="You may be signed out of sites."
              checked={sites} disabled={pending} select={selectSites} />
            <DataType label="Cached images and files" detail="Sites may load more slowly next time."
              checked={cache} disabled={pending} select={selectCache} />
          </>}
          {host !== 'web' && <DataType label="Imported passwords"
            detail={since ? 'Choose All time to remove imported logins.' : 'Only copies saved in Vis. Requires confirmation.'}
            checked={passwords} disabled={pending || !!since} select={selectPasswords} />}
        </div>
        <p className="mt-(--layout-md) type-control-caption text-dialog-hint">
          Only this Space on this device.{host === 'web' && ' Manage cookies and cache in your web browser.'}
          {(sites || cache) && ' This closes pages in this profile.'}
        </p>
      </div>
      {confirm && <div role="alert">
        <p className="emphasis-heading">Remove imported passwords from this Space?</p>
        <p className="mt-(--layout-sm) text-dialog-hint">This deletes all imported logins for this Space on this device. Safari and Chrome stay unchanged.</p>
        {(history || sites || cache) && <p className="mt-(--layout-sm)">Vis also deletes the other data you selected.</p>}
      </div>}
      {error && <p role="alert">{error}</p>}
      <div className="flex flex-wrap justify-end gap-(--layout-sm)">
        <Button key={confirm ? 'back' : 'cancel'} autoFocus disabled={pending} variant="outline" onClick={cancel}>
          {confirm ? 'Back to data types' : 'Cancel'}
        </Button>
        <Button key={confirm ? 'remove' : 'delete'} variant={confirm ? 'destructive' : 'default'}
          disabled={pending || (!history && !sites && !cache && !passwords)} onClick={() => void clear()}>
          {pending ? 'Deleting…' : confirm ? 'Remove passwords' : 'Delete data'}
        </Button>
      </div>
    </div>
  </section>;
}
