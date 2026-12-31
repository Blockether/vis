import { useEffect, useEffectEvent, useLayoutEffect, useMemo, useRef } from 'react';
import { themeBindings } from '../../../../../plugins/sdk/theme';
import { randomUuid } from '@/lib/uuid';
import type { PluginManifest } from '@/lib/wire.generated';
import type { FrameMessage, HostMessage, PluginAction, PluginState, Review } from '@/plugins/client';

// The outer sandbox owns frame-src. A plugin cannot navigate its own frame
// to a remote URL, and never receives a handle to the gateway.
function frameDocument(web: string) {
  const nonce = randomUuid();
  const head = `<!doctype html><meta http-equiv="Content-Security-Policy" content="default-src 'none'; script-src 'nonce-${nonce}'; style-src 'unsafe-inline'; img-src data:; font-src data:; frame-src 'none'; base-uri 'none'; form-action 'none'">
<meta name="viewport" content="width=device-width, initial-scale=1">
<style>html,body,#root,iframe{border:0;margin:0;height:100%;width:100%;display:block}body{overflow:hidden;background:var(--palette-bg,transparent);color:var(--palette-fg);font-family:var(--font-app)}</style>
<script nonce="${nonce}">
  addEventListener('message', event => {
    if (event.source !== parent || event.data?.kind !== 'viewport') return;
    const {width, height} = event.data;
    if (!(width > 0 && height > 0)) return;
    const nested = document.querySelector('iframe');
    for (const element of [document.documentElement, document.body, document.getElementById('root'), nested]) {
      if (!element) continue;
      element.style.width = width + 'px';
      element.style.height = height + 'px';
    }
    nested?.contentWindow.postMessage({kind:'viewport',width,height}, '*');
  });
</script>`;
  const inner = head + '<div id="root"></div><script nonce="' + nonce + '">' +
    web.replace(/<\/script/gi, '<\\/script') + '</script>';
  return head + `<script nonce="${nonce}">
    addEventListener('message', event => {
      if (event.source === document.querySelector('iframe')?.contentWindow &&
          event.data?.kind === 'ready' && event.ports.length === 1)
        parent.postMessage({kind:'ready'}, '*', [event.ports[0]]);
    });
  </script><iframe title="Plugin view" sandbox="allow-scripts" srcdoc="${inner.replaceAll('&', '&amp;').replaceAll('"', '&quot;')}"></iframe>`;
}

function themeValues() {
  const styles = getComputedStyle(document.documentElement);
  const theme: Record<string, string> = {};
  for (const { name, key } of themeBindings) {
    const value = styles.getPropertyValue(name);
    if (value) theme[key] = value;
  }
  return theme;
}

function allowed(manifest: PluginManifest, action: PluginAction) {
  if (!action || typeof action !== 'object' || Array.isArray(action)) return false;
  const spec = manifest.actions.find(item => item.kind === action.kind && item.kind !== 'read');
  return spec && Object.keys(action).length === spec.params.length + 1 &&
    spec.params.every(name => typeof action[name] === 'string' && action[name].length <= 65536);
}

type Props = {
  manifest: PluginManifest;
  web: string;
  state: PluginState;
  busy: boolean;
  dispatch: (action: PluginAction) => Promise<void>;
  onReview?: (draft: Review) => void;
};

export function PluginFrame({ manifest, web, state, busy, dispatch, onReview }: Props) {
  const frame = useRef<HTMLIFrameElement>(null);
  const port = useRef<MessagePort | null>(null);
  const theme = useRef<Record<string, string>>({});
  const html = useMemo(() => frameDocument(web), [web]);
  const send = useEffectEvent(() => {
    const { theme: palette, style } = document.documentElement.dataset;
    port.current?.postMessage({ kind: 'render', state, busy, theme: theme.current, palette, style } satisfies HostMessage);
  });
  const review = useEffectEvent((request: Review) => {
    if (document.activeElement !== frame.current || document.hidden) return;
    if (typeof request.text !== 'string' || request.text.length > 8000 || !request.text.trim()) return;
    if (request.destination !== 'copy' && request.destination !== 'x') return;
    onReview?.(request);
  });
  const accept = useEffectEvent((action: PluginAction) => allowed(manifest, action));
  const apply = useEffectEvent((action: PluginAction) => dispatch(action));

  useLayoutEffect(() => {
    // Embedded webviews can expose a different layout viewport inside srcdoc.
    // Use the host's CSS pixels at both sandbox boundaries.
    const element = frame.current!;
    function resize() {
      const { clientWidth: width, clientHeight: height } = element;
      if (width && height) element.contentWindow?.postMessage({ kind: 'viewport', width, height }, '*');
    }
    const size = typeof ResizeObserver !== 'undefined' ? new ResizeObserver(resize) : undefined;
    size?.observe(element);
    function refreshTheme() {
      theme.current = themeValues();
      send();
    }
    function ready(event: MessageEvent<FrameMessage>) {
      if (port.current || event.source !== frame.current?.contentWindow || event.origin !== 'null' ||
        event.data?.kind !== 'ready' || event.ports.length !== 1) return;
      const channel = event.ports[0];
      port.current = channel;
      let start = 0;
      let count = 0;
      channel.onmessage = async ({ data }: MessageEvent<FrameMessage>) => {
        if (channel !== port.current) return;
        if (data?.kind === 'review') return review(data);
        if (data?.kind !== 'dispatch' || !Number.isSafeInteger(data.id)) return;
        const now = performance.now();
        if (now - start > 1000) { start = now; count = 0; }
        let error: string | undefined;
        if (++count > 20) error = 'Too many changes. Try again.';
        else if (!accept(data.action)) error = 'Invalid action.';
        else {
          try { await apply(data.action); }
          catch (reason) { error = reason instanceof Error ? reason.message : 'Change failed.'; }
        }
        if (channel === port.current) channel.postMessage({ kind: 'result', id: data.id, error } satisfies HostMessage);
      };
      resize();
      refreshTheme();
    }
    window.addEventListener('message', ready);
    const observer = new MutationObserver(refreshTheme);
    observer.observe(document.documentElement, { attributes: true, attributeFilter: ['data-theme', 'data-style', 'style'] });
    window.addEventListener('resize', refreshTheme);
    return () => {
      size?.disconnect();
      observer.disconnect();
      window.removeEventListener('resize', refreshTheme);
      window.removeEventListener('message', ready);
      port.current?.close();
      port.current = null;
    };
  }, []);
  useEffect(() => { send(); }, [state, busy]);

  return <iframe ref={frame} sandbox="allow-scripts" title={manifest.title}
    className="min-h-0 w-full flex-1 border-0" srcDoc={html} />;
}
