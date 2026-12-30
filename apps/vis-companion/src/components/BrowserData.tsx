import { useEffect, useState } from 'react';
import { record } from '../lib/unchecked';
import { Button } from './ui/button';
import { Checkbox } from './ui/checkbox';
import { Dialog, DialogContent } from './ui/dialog';
import { ToggleGroup, ToggleGroupItem } from './ui/toggle-group';
import { ArrowOutIcon, RefreshIcon } from './icons';
import { browserError, type BrowserHost, type useProfileAction } from './useProfileAction';

const titles = {
  downloads: 'Downloads',
  clear: 'Clear browsing data',
  import: 'Import from browser',
  passwords: 'Password manager',
  autofillSettings: 'Autofill settings',
};
export type BrowserSheet = keyof typeof titles;
type Download = { id: string; name: string; bytes: number; modifiedAt: number };
type Profile = ReturnType<typeof useProfileAction>;
const importLabels = {
  safari: 'Choose CSV or ZIP…',
  chrome: 'Choose CSV file…',
  passwords: 'Receive passwords…',
};
type Source = keyof typeof importLabels;

function importSummary(result: unknown) {
  const counts = record<{ imported: number; skipped: number }>(result);
  if (!counts || !Number.isSafeInteger(counts.imported) || !Number.isSafeInteger(counts.skipped)) {
    throw new Error('Invalid import result.');
  }
  return 'Imported ' + counts.imported + '. Skipped ' + counts.skipped + '.';
}

function PasswordImport({ call, mac, pending, busy }: {
  call: Profile;
  mac: boolean;
  pending: boolean;
  busy(value: boolean): void;
}) {
  const [source, choose] = useState<Source>(mac ? 'safari' : 'chrome');
  const [exchange, enableExchange] = useState<boolean>();
  const [summary, report] = useState('');
  const [error, fail] = useState('');
  const direct = source === 'passwords';
  const progress = direct ? 'Waiting for transfer…' : 'Importing…';
  useEffect(() => {
    if (!mac) return;
    let closed = false;
    void call({ kind: 'passwordImportOptions' }).then(result => {
      if (!closed) enableExchange(record<{ exchange: boolean }>(result)?.exchange === true);
    }).catch(() => { if (!closed) enableExchange(false); });
    return () => { closed = true; };
  }, [call, mac]);

  async function start() {
    busy(true);
    fail('');
    report('');
    try {
      const result = await call(direct ? { kind: 'receivePasswords' } : { kind: 'importPasswords', source });
      if (result !== null) report(importSummary(result));
    } catch (reason) {
      fail(browserError(reason));
    }
    busy(false);
  }
  return <>
    <ToggleGroup type="single" variant="segments" aria-label="Import passwords from" value={source}
      disabled={pending} onValueChange={value => {
        if (value === source) return;
        if (value !== 'chrome' && value !== 'safari' && value !== 'passwords') return;
        choose(value);
        fail('');
        report('');
      }}>
      <ToggleGroupItem className="flex-1" value="safari">Safari</ToggleGroupItem>
      <ToggleGroupItem className="flex-1" value="chrome">Chrome</ToggleGroupItem>
      {exchange && <ToggleGroupItem className="flex-1" value="passwords">Transfer</ToggleGroupItem>}
    </ToggleGroup>
    {direct ? <>
      <p>Select Receive, then start a transfer in a supported password manager and choose Vis. Return to Vis to confirm this Space.</p>
      <p>Vis waits up to two minutes. You can cancel in the transfer window.</p>
    </> : <>
      {source === 'safari' ? <>
        <p>Choose a Safari ZIP or passwords CSV exported on a Mac. Vis imports only passwords from the ZIP.</p>
        {exchange === false && <p className="text-dialog-hint">Direct transfer is unavailable. It requires macOS 26 or later and a Vis build with credential exchange enabled.</p>}
      </> : <p>In Chrome, open Google Password Manager → Settings → Export passwords. Choose the CSV you saved.</p>}
      <p>Delete the unencrypted export after importing.</p>
    </>}
    <p>Vis encrypts logins on this device for this Space profile. It skips existing logins and non-HTTPS sites.</p>
    <p className="text-dialog-hint">To fill a login, turn off agent control and choose Passwords and autofill → AutoFill login.</p>
    {summary && <p role="status">{summary}</p>}
    {error && <p role="alert">{error}</p>}
    <div className="flex flex-wrap justify-end gap-(--layout-sm)">
      {mac && source === 'safari' && <Button variant="ghost" disabled={pending}
        onClick={() => void call({ kind: 'passwords' }).catch(reason => fail(browserError(reason)))}>Open Passwords</Button>}
      <Button disabled={pending} onClick={() => void start()}>{pending ? progress : importLabels[source]}</Button>
    </div>
  </>;
}

function download(value: unknown): value is Download {
  const item = record<Download>(value);
  return !!item && typeof item.id === 'string' && typeof item.name === 'string'
    && typeof item.bytes === 'number' && typeof item.modifiedAt === 'number';
}

function Downloads({ call, revision }: { call: Profile; revision: number }) {
  const [files, list] = useState<Download[]>();
  const [error, fail] = useState('');
  const [tick, refresh] = useState(0);
  useEffect(() => {
    let closed = false;
    void call({ kind: 'downloads' }).then(items => {
      if (closed) return;
      if (!Array.isArray(items) || !items.every(download)) throw new Error('Invalid download list.');
      list(items);
      fail('');
    }).catch(reason => { if (!closed) fail(browserError(reason)); });
    return () => { closed = true; };
  }, [call, tick, revision]);
  return <>
    <div className="flex items-center justify-between gap-(--layout-sm)">
      <Button variant="ghost" onClick={() => void call({ kind: 'openDownloads' }).catch(reason => fail(browserError(reason)))}>
        Open downloads folder
      </Button>
      <Button variant="ghost" size="icon" aria-label="Refresh downloads" title="Refresh downloads"
        onClick={() => refresh(value => value + 1)}><RefreshIcon /></Button>
    </div>
    {error && <p role="alert">{error}</p>}
    {!error && !files?.length && <p role="status">{files ? 'No downloads yet.' : 'Loading downloads…'}</p>}
    {files?.map(file => <div key={file.id} className="flex items-center gap-(--layout-sm) border-t border-edge py-(--layout-sm)">
      <div className="min-w-0 flex-1">
        <p className="truncate" title={file.name}>{file.name}</p>
        <p className="type-control-caption text-dialog-hint">{file.bytes.toLocaleString()} B · {new Date(file.modifiedAt).toLocaleString()}</p>
      </div>
      <Button size="icon" variant="ghost" aria-label={'Show ' + file.name + ' in Finder'} title="Show in Finder"
        onClick={() => void call({ kind: 'revealDownload', id: file.id }).catch(reason => fail(browserError(reason)))}>
        <ArrowOutIcon />
      </Button>
    </div>)}
  </>;
}

type Props = {
  sheet: BrowserSheet;
  call: Profile;
  host: BrowserHost;
  canDownload: boolean;
  downloads: boolean;
  toggleDownloads(): void;
  revision: number;
  clearHistory(): void;
  close(): void;
};

export function BrowserData({ sheet, host, call, canDownload, downloads, toggleDownloads, revision, clearHistory, close }: Props) {
  const desktop = host !== 'web';
  const mac = host === 'mac';
  const [history, selectHistory] = useState(true);
  const [sites, selectSites] = useState(false);
  const [passwords, selectPasswords] = useState(false);
  const [pending, busy] = useState(false);
  const [error, fail] = useState('');
  async function clear() {
    busy(true);
    fail('');
    let removed = false;
    try {
      if (passwords && desktop) {
        if (await call({ kind: 'clearPasswords' }) !== true) {
          busy(false);
          return;
        }
        selectPasswords(false);
        removed = true;
      }
      if (sites && mac) await call({ kind: 'clearData' });
      if (history) clearHistory();
      close();
    } catch (reason) {
      fail((removed ? 'Imported passwords removed. ' : '') + browserError(reason));
      busy(false);
    }
  }
  function dismiss() { if (!pending) close(); }

  return <Dialog variant="fit" onOpenChange={dismiss}>
    <DialogContent title={titles[sheet]} aria-busy={pending} onClose={pending ? undefined : dismiss} manageFocus>
      <div className="flex min-h-0 flex-col gap-(--layout-md) overflow-auto p-(--layout-gutter) type-control-detail text-dialog-foreground">
        {sheet === 'downloads' && (desktop ? <Downloads call={call} revision={revision} /> : <>
          <p>Open Downloads in your browser to see the files saved on this device.</p>
          {canDownload && <>
            <p>Changing download permission reloads this tab. The permission lasts until you close it or turn it off.</p>
            <Button onClick={toggleDownloads}>{downloads ? 'Block downloads and reload' : 'Allow downloads and reload'}</Button>
          </>}
        </>)}
        {sheet === 'clear' && <>
          <Checkbox disabled={pending} checked={history} onCheckedChange={selectHistory}>Browsing history for this Space on this device</Checkbox>
          {mac && <>
            <Checkbox disabled={pending} checked={sites} onCheckedChange={selectSites}>Cookies, site data and cache for this Space profile</Checkbox>
            {sites && <p>This closes pages in this profile and signs you out of its sites.</p>}
          </>}
          {desktop ? <Checkbox disabled={pending} checked={passwords} onCheckedChange={selectPasswords}>Imported passwords for this Space profile</Checkbox>
            : <p>Manage cookies, site data and cache in the browser that runs Vis.</p>}
          <div className="flex justify-end gap-(--layout-sm)">
            <Button variant="ghost" disabled={pending} onClick={dismiss}>Cancel</Button>
            <Button disabled={pending || (!history && !sites && !passwords)} onClick={() => void clear()}>{pending ? 'Clearing…' : 'Clear data'}</Button>
          </div>
        </>}
        {sheet === 'import' && (desktop ? <PasswordImport mac={mac} call={call} pending={pending} busy={busy} />
          : <p>Use your browser’s password manager to import saved logins. To import passwords for this Space, open the Vis desktop app.</p>)}
        {sheet === 'passwords' && <p>Open the password manager of the browser that runs Vis to view or change saved logins.</p>}
        {sheet === 'autofillSettings' && <p>Open your browser’s settings and choose Autofill to manage suggestions for passwords, addresses and payment details.</p>}
        {error && <p role="alert">{error}</p>}
      </div>
    </DialogContent>
  </Dialog>;
}
