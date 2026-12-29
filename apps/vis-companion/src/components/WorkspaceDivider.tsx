import type { Box, Split } from '../lib/workspace';

export function WorkspaceDivider({ split, box, resize }: {
  split: Split; box: Box; resize: (ratio: number) => void;
}) {
  const { across, ratio } = split;
  const { x, y, w, h } = box;
  return <div role="separator" aria-label="Resize groups" tabIndex={0}
    aria-orientation={across ? 'vertical' : 'horizontal'} aria-valuenow={Math.round(100 * ratio)}
    aria-valuemin={10} aria-valuemax={90}
    style={across
      ? { left: x + w * ratio + '%', top: y + '%', height: h + '%' }
      : { top: y + h * ratio + '%', left: x + '%', width: w + '%' }}
    className={'absolute z-10 touch-none hover:bg-accent focus-visible:bg-accent ' + (across
      ? 'w-(--layout-xs) -translate-x-1/2 cursor-col-resize after:absolute after:inset-y-0 after:left-1/2 after:border-l after:border-edge-strong'
      : 'h-(--layout-xs) -translate-y-1/2 cursor-row-resize after:absolute after:inset-x-0 after:top-1/2 after:border-t after:border-edge-strong')}
    onDoubleClick={() => resize(0.5)}
    onKeyDown={event => {
      const delta = event.key === (across ? 'ArrowLeft' : 'ArrowUp') ? -1
        : event.key === (across ? 'ArrowRight' : 'ArrowDown') ? 1 : 0;
      if (!delta) return;
      event.preventDefault();
      resize(ratio + delta * 0.05);
    }}
    onPointerDown={event => event.currentTarget.setPointerCapture(event.pointerId)}
    onPointerMove={event => {
      if (!event.currentTarget.hasPointerCapture(event.pointerId)) return;
      const rect = event.currentTarget.parentElement!.getBoundingClientRect();
      resize(across ? ((event.clientX - rect.left) / rect.width * 100 - x) / w
        : ((event.clientY - rect.top) / rect.height * 100 - y) / h);
    }} />;
}
