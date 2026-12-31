import { useState } from 'react';
import { Switch } from '@/components/Switch/Switch';
import { Example } from '@/design/Example';
import { viewports } from '@/lib/browser-viewport';
import { PageSurface, type Viewport } from './PageSurface';

export const group = 'Browser';

export default function PageSurfaceExample() {
  const [enabled, setEnabled] = useState(true);
  const [device, setDevice] = useState<Viewport>(viewports[0]);
  const [layout, setLayout] = useState('desktop');
  return (
    <Example component="PageSurface" summary="Shows a page at the size of a device. The page gets smaller to fit the panel.">
      <div className="flex w-full items-center gap-(--layout-md) type-ui text-dialog-hint">
        <Switch className="switch-small" label="Device toolbar" checked={enabled} onCheckedChange={setEnabled} />
        <span>Device toolbar</span>
        <span role="status" className="ml-auto">{layout} layout</span>
      </div>
      <div className="flex h-96 w-full flex-col overflow-hidden border border-edge">
        <PageSurface enabled={enabled} device={device} choose={setDevice} native={false} onLayout={setLayout} zoom={1}>
          {fit => (
            <div className="absolute left-0 top-0 flex origin-top-left flex-col gap-(--layout-lg) bg-ink p-(--layout-xl)"
              style={fit ? { width: fit.width / fit.scale, height: fit.height / fit.scale, transform: `scale(${fit.scale})` }
                : { width: '100%', height: '100%' }}>
              <span className="type-title emphasis-heading">Monthly report</span>
              <p className="type-ui">The page keeps its shape. Change the width, the scale or the device in the bar.</p>
              <div className="h-24 shrink-0 border border-edge bg-panel-2" />
              <div className="h-24 shrink-0 border border-edge bg-panel-2" />
            </div>
          )}
        </PageSurface>
      </div>
    </Example>
  );
}
