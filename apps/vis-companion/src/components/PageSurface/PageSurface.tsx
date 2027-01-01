import { useLayoutEffect, useRef, useState, type ReactNode } from 'react';
import type { PageLayout } from '@/lib/browser-proxy';
import { fitViewport, viewports, type BrowserViewport } from '@/lib/browser-viewport';
import { RotateLeftIcon } from '@/components/Icons/Icons';
import { Button } from '@/components/Button/Button';
import { CommitInput } from '@/components/Input/Input';
import { Select } from '@/components/Select/Select';

export type Viewport = BrowserViewport | 'width' | null;
type Size = { width: number; height: number };
type Fit = Size & { scale: number };

const dimensions = [
  { value: 'responsive', label: 'Responsive' },
  { value: 'width', label: 'Fit desktop width' },
  ...viewports.map(({ id }) => ({ value: id, label: id })),
];

function layout(device: Viewport, available: Size, percent: number | null): Fit {
  if (!device || !available.width || !available.height) return { ...available, scale: 1 };
  if (device === 'width') return { ...available, scale: Math.min(1, available.width / 1280) };
  const fit = fitViewport(available.width, available.height, device);
  if (!percent || percent >= 100 * fit.scale) return fit;
  return { width: device.width * percent / 100, height: device.height * percent / 100, scale: percent / 100 };
}

type Props = {
  enabled: boolean;
  device: Viewport;
  choose: (next: Viewport) => void;
  native: boolean;
  onLayout: (layout: PageLayout) => void;
  zoom: number;
  children: (size: Fit | null) => ReactNode;
};

// The native child must stay inside the panel. Offer only scales that fit both axes.
export function PageSurface({ enabled, device, choose, native, onLayout, zoom, children }: Props) {
  const box = useRef<HTMLDivElement>(null);
  const [available, setAvailable] = useState({ width: 0, height: 0 });
  const [percent, setPercent] = useState<number | null>(null);
  const selected = enabled ? device : null;
  const fixed = selected && selected !== 'width' ? selected : null;
  useLayoutEffect(() => {
    if ((!enabled && native) || typeof ResizeObserver === 'undefined') return;
    const node = box.current!;
    const size = () => {
      const { clientWidth: width, clientHeight: height } = node;
      if (!width || !height) return;
      if (enabled) setAvailable({ width, height });
      if (!native) {
        const mobile = fixed && fixed.id !== 'responsive'
          ? fixed.agent !== 'desktop' : selected !== 'width' && (fixed?.width ?? width) / zoom < 992;
        onLayout(mobile ? 'mobile' : 'desktop');
      }
    };
    const observer = new ResizeObserver(size);
    observer.observe(node);
    size();
    return () => observer.disconnect();
  }, [enabled, native, fixed, selected, zoom, onLayout]);

  const fit = layout(selected, available, percent);
  const limit = layout(selected, available, null).scale * 100;
  const width = Math.round(fit.width / fit.scale);
  const height = Math.round(fit.height / fit.scale);
  const responsive = (w: number, h: number) => {
    setPercent(null);
    choose({ id: 'responsive', width: w, height: h, agent: 'desktop' });
  };
  const dimension = (key: 'width' | 'height', value: number) => (
    <CommitInput aria-label={'Viewport ' + key} className="w-17 shrink-0 mouse:w-(--layout-tray)" inputMode="numeric" pattern="[0-9]{2,4}" required size={4}
      value={String(value)} onCommit={text => {
        const px = Math.min(4096, Math.max(50, Number(text)));
        if (key === 'width') responsive(px, height);
        else responsive(width, px);
      }} />
  );
  return (
    <>
      {enabled && (
        <div className="@container browser-field flex min-h-[calc(var(--layout-touch-target)+var(--layout-pixel))] shrink-0 flex-wrap items-center icon-row gap-y-(--layout-sm) border-b border-edge bg-panel-2 edge-start edge-end py-(--layout-compact) type-ui mouse:py-(--layout-xs)">
          <div className="flex shrink-0 items-center [&_input]:border [&_input]:border-field-edge [&_input:focus]:border-accent-edge [&_input]:text-center">
            {dimension('width', width)}
            <span aria-hidden="true" className="w-(--layout-lg) text-center">×</span>
            {dimension('height', height)}
          </div>
          <Select aria-label="Scale" className="shrink-0 gap-(--layout-xs) border-0 bg-transparent px-(--layout-xs)"
            value={percent && percent <= limit ? String(percent) : 'fit'}
            options={[
              { value: 'fit', label: 'Fit to window', content: Math.round(limit) + '%', menuContent: 'Fit to window' },
              ...[10, 25, 33, 50, 67, 75, 100].filter(n => n <= limit).map(n => ({ value: String(n), label: n + '%' })),
            ]} onValueChange={value => {
              if (!fixed && value !== 'fit') responsive(width, height);
              setPercent(value === 'fit' ? null : Number(value));
            }} />
          <Button size="icon" variant="ghost" aria-label="Rotate viewport" title="Rotate viewport" onClick={() => {
            if (fixed) choose({ ...fixed, width: height, height: width });
            else responsive(height, width);
          }}><RotateLeftIcon /></Button>
          <div className="flex min-w-0 flex-1 items-center justify-end gap-(--layout-xs) @max-sm:basis-full">
            <span className="emphasis-heading @sm:@max-lg:sr-only">Dimensions:</span>
            <Select aria-label="Dimensions" className="min-w-0 gap-(--layout-xs) border-0 bg-transparent px-(--layout-xs)"
              title={!native ? 'Preview size only. The desktop app can also change the user agent.' : 'Device'}
              value={selected === 'width' ? 'width' : fixed?.id ?? 'responsive'} options={dimensions}
              onValueChange={value => {
                setPercent(null);
                choose(value === 'width' ? 'width' : viewports.find(item => item.id === value) ?? null);
              }} />
          </div>
        </div>
      )}
      <div ref={box} className="flex min-h-0 flex-1 items-center justify-center overflow-hidden bg-panel-2">
        <div className="relative flex h-full w-full shrink-0 overflow-hidden bg-panel"
          style={selected && fit.width ? { width: fit.width, height: fit.height } : undefined}>
          {children(selected && fit.width ? fit : null)}
        </div>
      </div>
    </>
  );
}
