import { useState } from 'react';
import type { Selection } from '@/components/DesktopPage/DesktopPage';
import { Example, Row } from '@/design/Example';
import { BrowserRegion } from './BrowserRegion';

export const group = 'Browser';

function Page({ scale }: { scale: number }) {
  const [area, setArea] = useState<Selection>();
  return (
    <Row label={'page at ' + scale * 100 + '%'}>
      <div className="relative h-40 w-full overflow-hidden border border-edge">
        <div className="flex h-full select-none flex-col gap-(--layout-sm) p-(--layout-lg) type-ui">
          <span className="emphasis-heading">Monthly report</span>
          <span className="text-dialog-hint">Drag over the page to mark an area. Click to mark a point.</span>
        </div>
        <BrowserRegion scale={scale} select={setArea} />
      </div>
      <span role="status" className="type-ui text-dialog-hint">{area ? area.label + ' · ' + area.path : 'No area yet'}</span>
    </Row>
  );
}

export default function BrowserRegionExample() {
  return (
    <Example component="BrowserRegion" summary="Marks an area of an embedded page. The result is in the pixels of the page.">
      <Page scale={1} />
      <Page scale={0.5} />
    </Example>
  );
}
