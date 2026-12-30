import { useState, type ComponentProps } from 'react';
import { Example, Row } from '@/design/Example';
import { BrowserComposer } from '@/lib/browser-composer';
import { OpenBrowserSettings } from '@/lib/open-settings';
import { BrowserOptions } from './BrowserOptions';

export const group = 'Browser';

type Props = ComponentProps<typeof BrowserOptions>;

function Menu({ label, host, ready }: { label: string; host: Props['host']; ready: boolean }) {
  const [zoom, setZoom] = useState(1);
  const [view, setView] = useState<{ device: Props['device']; enabled: boolean }>({ device: null, enabled: false });
  const [hiddenBy, hide] = useState<string | null>(null);
  const [chosen, setChosen] = useState('');
  const device = view.device === 'width' ? 'desktop width' : view.device?.id ?? 'responsive';
  return (
    <Row compact label={label}>
      <OpenBrowserSettings.Provider value={() => setChosen('settings')}>
        <BrowserComposer.Provider value={{ hiddenBy, hide }}>
          <BrowserOptions session="example" focused ready={ready} host={host} autofill={ready} zoom={zoom} changeZoom={setZoom}
            devices={view.enabled} device={view.device} choose={(next, enabled) => setView({ device: next, enabled })} onSelect={setChosen} />
        </BrowserComposer.Provider>
      </OpenBrowserSettings.Provider>
      <span role="status" className="type-ui text-dialog-hint">
        {[Math.round(zoom * 100) + '%', view.enabled && device, hiddenBy && 'composer hidden', chosen].filter(Boolean).join(' · ')}
      </span>
    </Row>
  );
}

export default function BrowserOptionsExample() {
  return (
    <Example component="BrowserOptions" summary="The menu of a browser tab: zoom, device size, passwords and history.">
      <Menu label="Mac app" host="mac" ready />
      <Menu label="web" host="web" ready />
      <Menu label="no page yet" host="web" ready={false} />
    </Example>
  );
}
