import { useEffect, useState } from 'react';
import { record } from '../lib/unchecked';
import { Button } from './ui/button';
import { Checkbox } from './ui/checkbox';
import { Dialog, DialogContent } from './ui/dialog';
import { ArrowOutIcon, RefreshIcon } from './icons';
import { browserError, type useProfileAction } from './useProfileAction';

const titles = {
  downloads: 'Downloads',
  clear: 'Clear browsing data',
  import: 'Import passwords',
  passwords: 'Password manager',
  autofillSettings: 'Autofill settings',
};
export type BrowserSheet = keyof typeof titles;
type Download = { id: string; name: string; bytes: number; modifiedAt: number };
type Profile = ReturnType<typeof useProfileAction>;

function importSummary(result: unknown) {
  const counts = record<{ imported: number; skipped: number }>(result);
  if (!counts || !Number.isSafeInteger(counts.imported) || !Number.isSafeInteger(counts.skipped)) {
    throw new Error('Invalid import result.');
  }
  return 'Imported ' + counts.imported + '. Skipped ' + counts.skipped + '.';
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
  desktop: boolean;
  canDownload: boolean;
  downloads: boolean;
  toggleDownloads(): void;
  revision: number;
  clearHistory(): void;
  mac: boolean;
  close(): void;
};

export function BrowserData({ sheet, desktop, call, canDownload, downloads, toggleDownloads, revision, clearHistory, mac, close }: Props) {
  const [history, selectHistory] = useState(true);
  const [sites, selectSites] = useState(false);
  const [passwords, selectPasswords] = useState(false);
  const [summary, report] = useState('');
  const [pending, busy] = useState(false);
  const [error, fail] = useState('');
  async function importPasswords() {
    busy(true);
    fail('');
    report('');
    try {
      const result = await call({ kind: 'importPasswords' });
      if (result !== null) report(importSummary(result));
    } catch (reason) {
      fail(browserError(reason));
    }
    busy(false);
  }
  async function clear() {
    busy(true);
    fail('');
    let removed = false;
    try {
      if (passwords && mac && await call({ kind: 'clearPasswords' }) !== true) {
        busy(false);
        return;
      }
      if (passwords && mac) {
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
    <DialogContent title={titles[sheet]} onClose={dismiss} manageFocus>
      <div className="flex min-h-0 flex-col gap-(--layout-md) overflow-auto p-(--layout-gutter) type-control-detail text-dialog-foreground">
        {sheet === 'downloads' && (desktop ? <Downloads call={call} revision={revision} /> : <>
          <p>Open Downloads in your browser to see the files saved on this device.</p>
          {canDownload && <>
            <p>Changing download permission reloads this tab. The permission lasts until you close it or turn it off.</p>
            <Button onClick={toggleDownloads}>{downloads ? 'Block downloads and reload' : 'Allow downloads and reload'}</Button>
          </>}
        </>)}
        {sheet === 'clear' && <>
          <Checkbox checked={history} onCheckedChange={selectHistory}>Browsing history for this Space on this device</Checkbox>
          {mac ? <>
            <Checkbox checked={sites} onCheckedChange={selectSites}>Cookies, site data and cache for this Space profile</Checkbox>
            {sites && <p>This closes pages in this profile and signs you out of its sites.</p>}
            <Checkbox checked={passwords} onCheckedChange={selectPasswords}>Imported passwords for this Space profile</Checkbox>
          </> : <p>Manage cookies, site data and cache in the browser that runs Vis.</p>}
          <div className="flex justify-end gap-(--layout-sm)">
            <Button variant="ghost" disabled={pending} onClick={dismiss}>Cancel</Button>
            <Button disabled={pending || (!history && !sites && !passwords)} onClick={() => void clear()}>{pending ? 'Clearing…' : 'Clear data'}</Button>
          </div>
        </>}
        {sheet === 'import' && <>
          {mac ? <>
            <p>Choose the passwords CSV exported from Safari or Google Password Manager in Chrome. Unzip a Safari export first.</p>
            <p>Vis encrypts logins on this Mac for this Space profile. It skips non-HTTPS sites and existing logins. It does not copy sign-in cookies.</p>
            <p>Delete the unencrypted export after importing. To fill a login, turn off agent control and choose Passwords and autofill → AutoFill login.</p>
            {summary && <p role="status">{summary}</p>}
            <div className="flex flex-wrap justify-end gap-(--layout-sm)">
              <Button variant="ghost" disabled={pending} onClick={() => void call({ kind: 'passwords' }).catch(reason => fail(browserError(reason)))}>Open Passwords</Button>
              <Button disabled={pending} onClick={() => void importPasswords()}>{pending ? 'Importing…' : 'Choose CSV file…'}</Button>
            </div>
          </> : <p>Use your browser’s password manager to import saved logins. Space password import is available in Vis for Mac.</p>}
        </>}
        {sheet === 'passwords' && <p>Open the password manager of the browser that runs Vis to view or change saved logins.</p>}
        {sheet === 'autofillSettings' && <p>Open your browser’s settings and choose Autofill to manage suggestions for passwords, addresses and payment details.</p>}
        {error && <p role="alert">{error}</p>}
      </div>
    </DialogContent>
  </Dialog>;
}
