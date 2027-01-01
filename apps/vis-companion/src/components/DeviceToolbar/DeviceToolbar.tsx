import { viewports } from '@/lib/browser-viewport';
import type { Viewport } from '@/components/PageSurface/PageSurface';
import { CloseIcon, RotateLeftIcon } from '@/components/Icons/Icons';
import { Button } from '@/components/Button/Button';
import { CommitInput } from '@/components/Input/Input';
import { Select } from '@/components/Select/Select';

const dimensions = [
  { value: 'responsive', label: 'Responsive' },
  { value: 'width', label: 'Fit desktop width' },
  ...viewports.map(({ id }) => ({ value: id, label: id })),
];

type Props = {
  width: number;
  height: number;
  selected: Viewport;
  choose: (next: Viewport) => void;
  native: boolean;
  limit: number;
  percent: number | null;
  setPercent: (value: number | null) => void;
};

export function DeviceToolbar({ width, height, selected, choose, native, limit, percent, setPercent }: Props) {
  const fixed = selected && selected !== 'width' ? selected : null;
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
    <div role="group" aria-label="Device toolbar" className="@container browser-field flex min-h-[calc(var(--layout-touch-target)+var(--layout-pixel))] shrink-0 flex-wrap items-center icon-row gap-y-(--layout-sm) border-b border-edge bg-panel-2 edge-start edge-end py-(--layout-compact) type-ui mouse:py-(--layout-xs)">
      <Button size="icon" variant="ghost" aria-label="Rotate viewport" title="Rotate viewport" onClick={() => {
        if (fixed) choose({ ...fixed, width: height, height: width });
        else responsive(height, width);
      }}><RotateLeftIcon /></Button>
      <div className="flex shrink-0 items-center gap-(--layout-xs) [&_input]:border [&_input]:border-field-edge [&_input:focus]:border-accent-edge [&_input]:text-center">
        {dimension('width', width)}
        <CloseIcon className="size-(--icon-action) shrink-0 text-dialog-hint" />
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
  );
}
