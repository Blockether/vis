import { useState } from 'react';

import { APP_BUILD_COMMIT, APP_BUILD_NUMBER } from '@/lib/build-info';
import { APP_MIN_GATEWAY_PROTOCOL, APP_PROTOCOL, APP_VERSION } from '@/lib/compat';
import { RETAINED_LOG_POLICY } from '@/lib/diagnostics';
import { PERF_BUILD, perfActive, reloadWithStoredPerf, setPerfEnabled } from '@/lib/perf';
import { Alert } from '@/components/Alert/Alert';
import { Button } from '@/components/Button/Button';
import { Text } from '@/components/Text/Text';
import { SettingsPanel } from '@/components/SettingsLayout/SettingsLayout';

function DiagnosticFact({ label, value }: { label: string; value: string }) {
  return (
    <tr className="h-(--layout-diagnostics-row) border-b border-edge last:border-b-0 type-body">
      <th scope="row" className="border-r border-edge bg-panel-2 px-(--layout-picker-inset) text-left align-middle emphasis-strong text-dialog-hint">
        {label}
      </th>
      <td className="pl-(--layout-xs) pr-(--layout-picker-inset) text-right align-middle emphasis-regular text-setting-value [overflow-wrap:anywhere]">
        {value}
      </td>
    </tr>
  );
}

export function DiagnosticsPanel({
  isOpen,
  onToggle,
  onReload = reloadWithStoredPerf,
}: {
  isOpen: boolean;
  onToggle: () => void;
  /** Starts the page again, so the memory probes install or stay out. */
  onReload?: () => void;
}) {
  const [overlayError, setOverlayError] = useState('');
  const isOverlayOn = perfActive();

  /** The probes install at startup, so the choice applies when the page loads again. */
  function switchOverlay() {
    if (setPerfEnabled(!isOverlayOn)) onReload();
    else setOverlayError('This device did not save the setting.');
  }

  const foldLabel = isOpen ? 'Hide diagnostics' : 'Show diagnostics';

  return (
    <SettingsPanel title="Diagnostics" disclosure={{ isOpen, onToggle, label: foldLabel }}>
      <div className="px-(--layout-gutter) pb-(--layout-gutter)">
        <div data-table-frame className="overflow-hidden border border-edge-strong">
          <table aria-label="Application diagnostics" className="w-full table-fixed border-collapse bg-panel">
            <tbody>
              <DiagnosticFact label="Version" value={APP_VERSION} />
              <DiagnosticFact label="Build" value={APP_BUILD_NUMBER} />
              <DiagnosticFact label="Commit" value={APP_BUILD_COMMIT} />
              <DiagnosticFact label="Gateway protocol" value={`${APP_MIN_GATEWAY_PROTOCOL}+`} />
              <DiagnosticFact label="Client protocol" value={`${APP_PROTOCOL}`} />
              <DiagnosticFact
                label="Retention"
                value={`${RETAINED_LOG_POLICY.days} days · ${RETAINED_LOG_POLICY.megabytes} MB`}
              />
            </tbody>
          </table>
        </div>
        {!PERF_BUILD && import.meta.env.VITE_VIS_MEMORY_OVERLAY === '1' && (
          <div className="grid items-center gap-(--layout-gutter) pt-(--layout-gutter) @md:grid-cols-[1fr_auto] [&>[data-slot=alert]]:col-span-full">
            <Text as="p" variant="description">
              The memory overlay shows memory use per session. Switching it reloads Vis.
            </Text>
            <Button
              variant="outline"
              size="panel"
              className="w-full bg-input ring-1 ring-inset ring-field-edge hover:bg-hover"
              onClick={switchOverlay}
            >
              {isOverlayOn ? 'Hide memory overlay' : 'Show memory overlay'}
            </Button>
            {overlayError && <Alert variant="destructive">{overlayError}</Alert>}
          </div>
        )}
      </div>
    </SettingsPanel>
  );
}
