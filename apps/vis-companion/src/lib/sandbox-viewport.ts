import { useSyncExternalStore } from 'react';

// Chrome can divide sandbox viewports by the emulated pixel ratio. Measure
// one empty sandbox for the whole page. Never trust a preview to set its scale.
const listeners = new Set<() => void>();
let ratio = 0;
let probe: HTMLIFrameElement | undefined;
let crop: { width: string; height: string; clipPath: string } | undefined;

function publish(scale: number) {
  const size = 100 * scale + '%';
  const trim = 100 - 100 / scale + '%';
  crop = scale === 1 ? undefined : { width: size, height: size, clipPath: `inset(0 ${trim} ${trim} 0)` };
  for (const listener of listeners) listener();
}

function measure(event: MessageEvent) {
  if (!probe?.contentWindow || event.source !== probe.contentWindow) return;
  const width = event.data?.previewWidth;
  // During a reload Chrome can report 300 before applying device emulation.
  // Keep observing until the scaled width arrives or the last preview closes.
  if (!Number.isFinite(width) || Math.abs(width - 300 / ratio) >= 1) return;
  probe.remove();
  probe = undefined;
  publish(ratio);
}

function check() {
  const next = window.devicePixelRatio || 1;
  if (next === ratio) return;
  ratio = next;
  probe?.remove();
  probe = undefined;
  if (crop) publish(1);
  if (ratio <= 1) return;
  probe = document.createElement('iframe');
  probe.setAttribute('aria-hidden', 'true');
  probe.tabIndex = -1;
  probe.setAttribute('sandbox', 'allow-scripts');
  probe.style.cssText = 'position:fixed;top:0;left:0;opacity:0;pointer-events:none;width:300px;height:30px;border:0';
  probe.srcdoc = '<script>new ResizeObserver(()=>{if(innerWidth)parent.postMessage({previewWidth:innerWidth}, "*")}).observe(document.documentElement)</script>';
  document.body.append(probe);
}

function subscribe(listener: () => void) {
  listeners.add(listener);
  if (listeners.size === 1) {
    window.addEventListener('message', measure);
    window.addEventListener('resize', check);
    check();
  }
  return () => {
    listeners.delete(listener);
    if (listeners.size) return;
    window.removeEventListener('resize', check);
    window.removeEventListener('message', measure);
    probe?.remove();
    probe = undefined;
    ratio = 0;
    crop = undefined;
  };
}

export function useSandboxViewport() {
  return useSyncExternalStore(subscribe, () => crop, () => undefined);
}
