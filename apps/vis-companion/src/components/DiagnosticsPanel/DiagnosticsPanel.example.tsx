import { useState } from 'react';
import { Example } from '@/design/Example';
import { DiagnosticsPanel } from './DiagnosticsPanel';

export const group = 'Settings';

export default function DiagnosticsPanelExample() {
  const [isOpen, setOpen] = useState(true);
  return (
    <Example component="DiagnosticsPanel" summary="The version, build and protocol of this app, for a bug report.">
      <div className="settings-view @container w-full min-w-0 border border-edge">
        <DiagnosticsPanel isOpen={isOpen} onToggle={() => setOpen(!isOpen)} onReload={() => setOpen(false)} />
      </div>
    </Example>
  );
}
