import { Component, type ErrorInfo, type ReactNode } from 'react';

import { ChevronRight, RotateCw } from 'lucide-react';
import { BrandLogo } from './BrandLogo';
import { useBrand, VIS_NAME } from '../lib/brand';
import { recordDiagnostic } from '../lib/diagnostics';
import { Button } from '@/components/ui/button';
import { Text } from '@/components/ui/text';

/** The deterministic recovery surface; the boundary only supplies the caught message. */
export function ErrorFallback({ message, onReload }: { message: string; onReload: () => void }) {
  const name = useBrand().name ?? VIS_NAME;
  return (
    <main className="flex min-h-svh flex-col items-center justify-center gap-6 bg-ink px-(--layout-safe-left-xl) py-(--layout-safe-top-xl) text-center text-white">
      <BrandLogo alt={name} className="h-14 w-auto max-w-full object-contain sm:h-16" />
      <div role="alert" className="flex max-w-sm flex-col gap-2 text-balance">
        <Text as="h3" variant="heading">This screen couldn’t load</Text>
        <Text as="p" variant="description">
          Your sessions are on the gateway. Your drafts are on this device.
        </Text>
      </div>
      <div className="flex w-full max-w-sm flex-col items-center gap-3">
        <Button type="button" className="inline-flex items-center gap-(--layout-sm)" nativeClick onClick={onReload}>
          <RotateCw aria-hidden className="size-3.5" />
          Reload {name}
        </Button>
        {message.trim() && (
          <details className="group w-full text-dialog-hint type-trace-detail">
            <summary className="mx-auto flex min-h-8 w-fit cursor-pointer list-none items-center gap-1 hover:text-accent-ink [&::-webkit-details-marker]:hidden">
              <ChevronRight aria-hidden className="size-3 group-open:rotate-90" />
              Technical details
            </summary>
            <p className="mt-2 max-h-[25svh] overflow-auto whitespace-pre-wrap border-t border-edge pt-3 text-left face-code [overflow-wrap:anywhere]">{message}</p>
          </details>
        )}
      </div>
    </main>
  );
}

/**
 * The last line between a thrown render and a BLANK app.
 *
 * React unmounts the whole tree when a render throws, and this is a webview: an
 * unmounted tree is a white screen with no console, no back button and nothing
 * to tap. On iOS that reads exactly like a crash, and the session — unsent
 * message, streamed turn, everything — looks lost even though its durable data
 * survives. Catching it here keeps a surface on screen that says what happened
 * and can restart the app in one tap.
 *
 * It deliberately does NOT try to re-render the failed subtree in place: the
 * state that produced the throw is still there, so it would throw again. A
 * reload is the honest recovery: session data stays on the gateway and unsent
 * messages stay on this device.
 */
export class ErrorBoundary extends Component<{ children: ReactNode }, { error: Error | null }> {
  state: { error: Error | null } = { error: null };

  static getDerivedStateFromError(error: Error): { error: Error } {
    return { error };
  }

  componentDidCatch(error: Error, info: ErrorInfo): void {
    // The webview has no attached inspector in production, so leave the stack
    // where a remote-debug session can still find it.
    recordDiagnostic('error', 'react', 'render_failed', {
      error,
      componentStack: info.componentStack,
    });
    globalThis.console?.error?.('vis: render failed', error, info.componentStack);
  }

  render(): ReactNode {
    const { error } = this.state;
    if (!error) return this.props.children;
    return <ErrorFallback message={error.message} onReload={() => window.location.reload()} />;
  }
}
