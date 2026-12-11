/**
 * THE SECRETS OF A SESSION, as the gateway holds them: names, classes and reach.
 *
 * A secret reaches the model as the marker `[secret:NAME]` and never as a value, and no
 * answer of any route carries one — so this panel can only ever show what masking left
 * behind. The header's `⋯` opens it, and the composer's kept notice opens the way to
 * forget one. A secret from configuration (`vis.yml`) is listed WITHOUT a delete: the
 * gateway answers `409 secret-in-config` for it, and the row says so by having no control.
 */

import { useCallback, useEffect } from 'react';
import { createPortal } from 'react-dom';

import { deletable, secretFacts } from '../lib/secrets';
import type { SecretInfo } from '../lib/types';
import { useBackLayer } from '../lib/edge-back';
import { AccountKeyIcon } from './icons';
import { Alert } from '@/components/ui/alert';
import { Button } from '@/components/ui/button';
import { DialogHeader } from '@/components/ui/dialog';
import { sessionLayer } from '@/components/ui/layers';
import { Text } from '@/components/ui/text';

export function SecretsSheet({
  rows,
  error,
  busy,
  onDelete,
  onClose,
}: {
  rows: readonly SecretInfo[];
  /** The gateway refused the read or a delete, in its own words. */
  error: string | null;
  /** The name a delete is in flight for; every other row keeps its control. */
  busy: string | null;
  onDelete: (name: string) => void;
  onClose: () => void;
}) {
  const dismiss = useCallback(() => onClose(), [onClose]);
  useBackLayer(dismiss);

  useEffect(() => {
    const onKey = (event: KeyboardEvent) => {
      if (event.key !== 'Escape') return;
      event.preventDefault();
      event.stopPropagation();
      dismiss();
    };
    window.addEventListener('keydown', onKey);
    return () => window.removeEventListener('keydown', onKey);
  }, [dismiss]);

  const { host, position } = sessionLayer();
  return createPortal(
    <div
      role="region"
      aria-label="Secrets this session can use"
      className={`${position} inset-0 z-30 flex flex-col bg-ink pt-[env(safe-area-inset-top)]`}
    >
      <DialogHeader
        title="Secrets"
        isUnderNotch
        isWindowTop
        isCloseLeading
        closeLabel="Close secrets"
        onClose={onClose}
      />
      <div className="min-h-0 flex-1 overflow-y-auto px-3 pt-3 pb-[max(0.75rem,env(safe-area-inset-bottom))] sm:px-4 sm:pt-4">
        {error && <Alert variant="destructive">{error}</Alert>}
        {/* One sentence says why there is no value here, so a reader never wonders. */}
        <Text as="p" variant="description" className="pb-2">
          A secret reaches the model as <code>[secret:NAME]</code>. Its value never leaves the gateway.
        </Text>
        {rows.length === 0 ? (
          !error && (
            <Text as="p" variant="description" className="py-4 text-center">
              No secrets in this session.
            </Text>
          )
        ) : (
          <ul className="flex flex-col border-t border-edge">
            {rows.map((row) => (
              <li key={row.name} className="flex items-center gap-2 border-b border-edge py-1.5">
                <AccountKeyIcon className="size-3.5 shrink-0 text-dialog-hint" />
                <div className="min-w-0 flex-1">
                  <p className="truncate font-mono text-chip text-ink" title={row.name}>
                    {row.name}
                  </p>
                  <p className="truncate font-mono text-chip text-dialog-hint">{secretFacts(row)}</p>
                </div>
                {deletable(row.source) && (
                  <Button
                    variant="link"
                    size="caption"
                    disabled={busy !== null}
                    aria-label={`Delete secret ${row.name}`}
                    onClick={() => onDelete(row.name)}
                  >
                    {busy === row.name ? 'Deleting…' : 'Delete'}
                  </Button>
                )}
              </li>
            ))}
          </ul>
        )}
      </div>
    </div>,
    host,
  );
}
