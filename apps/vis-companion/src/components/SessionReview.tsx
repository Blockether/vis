import { useEffect } from 'react';
import type { GatewayClient } from '../lib/gateway';

type ReviewProps = {
  client: Pick<GatewayClient, 'base' | 'sessionReview'>;
  sid: string;
  target?: { path: string; handled: () => void };
};

export function SessionReview({ target }: ReviewProps) {
  useEffect(() => {
    target?.handled();
  }, [target]);

  return (
    <section
      aria-label="Review changes"
      data-app-surface="review"
      className="sidebar-scroll grid min-h-0 min-w-0 flex-1 place-items-center bg-panel p-(--layout-lg) text-center type-document-detail text-dialog-hint"
    >
      <p lang="pl">do poprawki</p>
    </section>
  );
}
