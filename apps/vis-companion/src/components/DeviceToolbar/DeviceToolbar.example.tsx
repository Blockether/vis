import { useState } from 'react';
import { Example } from '@/design/Example';
import type { Viewport } from '@/components/PageSurface/PageSurface';
import { DeviceToolbar } from './DeviceToolbar';

export const group = 'Browser';

export default function DeviceToolbarExample() {
  const [device, choose] = useState<Viewport>(null);
  const [percent, setPercent] = useState<number | null>(null);
  const fixed = device && device !== 'width' ? device : null;
  return (
    <Example component="DeviceToolbar" summary="Resize or rotate the page preview and choose its scale.">
      <DeviceToolbar width={fixed?.width ?? 800} height={fixed?.height ?? 411} selected={device} choose={choose}
        native={false} fitPercent={100} percent={percent} setPercent={setPercent} />
    </Example>
  );
}
