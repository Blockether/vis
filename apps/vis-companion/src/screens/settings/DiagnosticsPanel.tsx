import { useState } from 'react';

import { APP_BUILD_COMMIT, APP_BUILD_NUMBER } from '../../lib/build-info';
import { APP_MIN_GATEWAY_PROTOCOL, APP_PROTOCOL, APP_VERSION } from '../../lib/compat';
import { RETAINED_LOG_POLICY, exportDiagnostics } from '../../lib/diagnostics';
import { PERF_BUILD, perfActive, reloadWithStoredPerf, setPerfEnabled } from '../../lib/perf';
import { Alert } from '@/components/ui/alert';
import { Button } from '@/components/ui/button';
import { Text } from '@/components/ui/text';
import { SettingsPanel } from './SettingsLayout';

/** Compact reference facts share the app's readable metadata role.
 * Labels use hint ink; values keep the primary ink without adding another weight.
 * Each answer stays at the trailing edge of its cell. */
function DiagnosticFact({ label, value }: { label: string; value: string }) {
  return (
    <div className="flex min-h-(--layout-row) min-w-0 items-center gap-(--layout-gap) bg-panel px-(--layout-gutter)">
      <dt className="min-w-0 flex-1 break-words">
        <Text variant="description">{label}</Text>
      </dt>
      <dd className="max-w-[70%] break-words text-right text-white">
        <Text variant="setting-value" ink="inherit">
          {value}
        </Text>
      </dd>
    </div>
  );
}

/** Source identity, wire compatibility, the one deliberate way out for app-private
 *  logs and the memory overlay switch — one band that opens, and nothing painted
 *  until it does.
 *
 *  The whole named band is the control. A trailing chevron turns to confirm the
 *  state, but it is not a tiny separate target beside inert copy. Reported in the
 *  app: pressing Diagnostics itself did nothing even though the neighbouring
 *  Application band opened as expected. Hidden remains HIDDEN — the facts, the
 *  sentences and the verbs are not on the page until the band is pressed. */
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
  const [isExporting, setIsExporting] = useState(false);
  const [exported, setExported] = useState('');
  const [exportError, setExportError] = useState('');
  const [overlayError, setOverlayError] = useState('');
  const isOverlayOn = perfActive();

  async function exportLogs() {
    setIsExporting(true);
    setExported('');
    setExportError('');
    try {
      setExported(await exportDiagnostics());
    } catch (cause) {
      setExportError(
        cause instanceof Error && cause.message
          ? cause.message
          : 'The app logs could not be exported.',
      );
    }
    setIsExporting(false);
  }

  /** The probes install at startup, so the choice applies when the page loads again. */
  function switchOverlay() {
    if (setPerfEnabled(!isOverlayOn)) onReload();
    else setOverlayError('This device did not save the setting.');
  }

  const foldLabel = isOpen ? 'Hide diagnostics' : 'Show diagnostics';

  return (
    <SettingsPanel title="Diagnostics" disclosure={{ isOpen, onToggle, label: foldLabel }}>
      {/* THE PANEL'S FACTS ARE A COMPACT MATRIX, NOT SIX SETTINGS ROWS. Related
          identity, protocol and retention facts pair across three shared rows; no
          fact disappears merely to make the panel quiet. Each sentence that survives
          qualifies the verb beside it: the trust promise, and the reload. */}
      <>
        <dl
          aria-label="Application diagnostics"
          className="grid grid-cols-1 @md:grid-cols-2 gap-(--layout-pixel) bg-edge"
        >
          <DiagnosticFact label="Version" value={APP_VERSION} />
          <DiagnosticFact label="Build" value={APP_BUILD_NUMBER} />
          <DiagnosticFact label="Commit" value={APP_BUILD_COMMIT} />
          <DiagnosticFact label="Gateway protocol" value={`${APP_MIN_GATEWAY_PROTOCOL}+`} />
          <DiagnosticFact label="Client protocol" value={`${APP_PROTOCOL}`} />
          <DiagnosticFact
            label="Retention"
            value={`${RETAINED_LOG_POLICY.days} days · ${RETAINED_LOG_POLICY.megabytes} MB`}
          />
        </dl>
        <div className="grid items-center gap-(--layout-gutter) p-(--layout-gutter) @md:grid-cols-[1fr_auto] [&>[data-slot=alert]]:col-span-full">
          <Text as="p" variant="description">
            No credentials or request bodies are recorded.
          </Text>
          <Button
            variant="outline"
            size="panel"
            className="w-full bg-input ring-1 ring-inset ring-field-edge hover:bg-hover"
            disabled={isExporting}
            aria-busy={isExporting}
            onClick={() => void exportLogs()}
          >
            {isExporting ? 'Preparing logs…' : 'Export app logs'}
          </Button>
          {exportError && <Alert variant="destructive">{exportError}</Alert>}
          {exported && <Alert variant="success">{exported}</Alert>}
          {!PERF_BUILD && (
            <>
              <Text as="p" variant="description">
                The memory overlay counts what Vis keeps in memory for each session.
                Switching it reloads Vis.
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
            </>
          )}
        </div>
      </>
    </SettingsPanel>
  );
}
