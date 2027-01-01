import { useState, type ComponentProps } from 'react';
import { Button } from '@/components/Button';
import { Example, Row } from '@/design/Example';
import { BrowserData } from './BrowserData';

export const group = 'Browser';

type Props = ComponentProps<typeof BrowserData>;
const files = [
  { id: 'report', name: 'monthly-report.pdf', bytes: 482_113, modifiedAt: Date.UTC(2026, 10, 4, 9, 30) },
  { id: 'export', name: 'a-very-long-file-name-of-an-export-with-all-columns-and-filters.csv', bytes: 12_804, modifiedAt: Date.UTC(2026, 10, 3, 16, 5) },
];

const call: Props['call'] = async action => {
  if (action.kind === 'downloads') return files;
  if (action.kind === 'passwordImportOptions') return { exchange: true };
  if (action.kind === 'importPasswords') return { imported: 12, skipped: 3 };
  return null;
};
const empty: Props['call'] = async () => [];
const failing: Props['call'] = async () => { throw new Error('The browser profile is locked.'); };

const views: { row: string; items: { label: string; sheet: Props['sheet']; host: Props['host']; call: Props['call'] }[] }[] = [
  { row: 'Mac app', items: [
    { label: 'Browser profiles', sheet: 'profiles', host: 'mac', call },
    { label: 'Downloads', sheet: 'downloads', host: 'mac', call },
    { label: 'Import passwords', sheet: 'import', host: 'mac', call },
  ] },
  { row: 'web', items: [
    { label: 'Download permission', sheet: 'downloads', host: 'web', call },
    { label: 'Password manager', sheet: 'passwords', host: 'web', call },
    { label: 'Autofill settings', sheet: 'autofillSettings', host: 'web', call },
  ] },
  { row: 'empty and error', items: [
    { label: 'No downloads', sheet: 'downloads', host: 'desktop', call: empty },
    { label: 'Failed list', sheet: 'downloads', host: 'desktop', call: failing },
  ] },
];

export default function BrowserDataExample() {
  const [open, setOpen] = useState<typeof views[number]['items'][number]>();
  const [names, setNames] = useState(['Default', 'Personal X', 'Work X']);
  const [active, select] = useState('Default');
  const rows = names.map(name => ({ name, id: name }));
  const [downloads, setDownloads] = useState(false);
  return (
    <Example component="BrowserData" summary="Dialogs for downloads, saved logins and autofill of the browser.">
      {views.map(({ row, items }) => (
        <Row key={row} label={row}>
          {items.map(item => <Button key={item.label} variant="outline" aria-haspopup="dialog" onClick={() => setOpen(item)}>{item.label}</Button>)}
        </Row>
      ))}
      {open && <BrowserData profiles={{
        rows, current: { id: active, name: active }, scope: 'example', session: 'example', error: '', select,
        create(name) { if (!names.includes(name)) { setNames([...names, name]); select(name); } },
      }} sheet={open.sheet} host={open.host} call={open.call} canDownload downloads={downloads}
        toggleDownloads={() => setDownloads(!downloads)} revision={0} close={() => setOpen(undefined)} />}
    </Example>
  );
}
