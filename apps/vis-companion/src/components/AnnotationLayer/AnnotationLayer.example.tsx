import { useEffect, useRef, useState } from 'react';
import { Switch } from '@/components/Switch/Switch';
import { Example } from '@/design/Example';
import { PEN_COLORS, type Tool } from '@/lib/annotate';
import { AnnotationLayer, EditorSlider, HistoryButtons, ToolPicker, WidthSlider, type AnnotationSurface, type MarkStyle } from './AnnotationLayer';

export const group = 'Files and media';

const picture = 'data:image/svg+xml,' + encodeURIComponent(
  '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 640 360"><path fill="lightsteelblue" d="M0 0H640V360H0Z"/>' +
  '<circle cx="500" cy="90" r="40" fill="khaki"/><path fill="slategray" d="M0 360 200 130 340 290 430 200 640 360Z"/></svg>');
/** The first mark, as parts of the width and the height. */
const line = [[0.6, 0.45], [0.68, 0.4], [0.76, 0.45], [0.84, 0.4], [0.92, 0.45]] as const;

export default function AnnotationLayerExample() {
  const surface = useRef<AnnotationSurface>(null);
  const [active, setActive] = useState(true);
  const [tool, setTool] = useState<Tool>('pen');
  const [shapesOpen, setShapesOpen] = useState(false);
  const [canUndo, setCanUndo] = useState(false);
  const [canRedo, setCanRedo] = useState(false);
  const [marks, setMarks] = useState(0);
  const [size, setSize] = useState(1);
  const [fontSize, setFontSize] = useState(24);

  useEffect(() => {
    const sheet = surface.current;
    sheet?.fit(640, 360);
    const box = sheet?.canvas()?.getBoundingClientRect();
    if (!sheet || !box) return;
    const at = ([x, y]: typeof line[number]) => [box.left + x * box.width, box.top + y * box.height] as const;
    sheet.beginAt(...at(line[0]));
    for (const point of line.slice(1)) sheet.extendTo(...at(point));
    sheet.endStroke();
  }, []);

  function select(style: MarkStyle | null) {
    if (!style) return;
    if (style.fontSize) setFontSize(style.fontSize);
    else setSize(style.size);
  }
  return (
    <Example component="AnnotationLayer" summary="A clear sheet over a picture, with the tools to draw on it.">
      <div className="flex w-full max-w-2xl flex-col gap-(--layout-md)">
        <div className="flex flex-wrap items-center justify-between gap-(--layout-md)">
          <ToolPicker tool={tool} shapesOpen={shapesOpen} onShapes={() => setShapesOpen(!shapesOpen)}
            onTool={next => { surface.current?.deselect(); setTool(next); setShapesOpen(false); }} />
          <HistoryButtons canUndo={canUndo} canRedo={canRedo}
            onUndo={() => surface.current?.undo()} onRedo={() => surface.current?.redo()} />
        </div>
        <div className="flex flex-col items-center gap-(--layout-md) @md/preview:flex-row">
          <div className="relative aspect-video w-full min-w-0 overflow-hidden border border-edge">
            <img src={picture} alt="Mountains under the sun" draggable={false} className="absolute inset-0 size-full" />
            <AnnotationLayer ref={surface} className="absolute inset-0 size-full" active={active} tool={tool} size={size}
              color={PEN_COLORS[1].value} onSelectionChange={select} onStrokesChange={setMarks}
              onUndoChange={setCanUndo} onRedoChange={setCanRedo} />
          </div>
          <div className="flex h-40 shrink-0 gap-(--layout-md)">
            <WidthSlider size={size} onSize={(next, continuing) => {
              setSize(next);
              surface.current?.styleSelection({ size: next }, continuing);
            }} />
            <EditorSlider label="Font size" min={12} max={96} step={1} amount={fontSize} valueText={fontSize + 'px'}
              onChange={(next, continuing) => {
                setFontSize(next);
                surface.current?.styleSelection({ fontSize: next }, continuing);
              }} />
          </div>
        </div>
        <div className="flex items-center gap-(--layout-md) type-ui text-dialog-hint">
          <Switch className="switch-small" label="Drawing on" checked={active} onCheckedChange={setActive} />
          <span>Drawing on</span>
          <span role="status" className="ml-auto">{marks === 1 ? '1 mark' : marks + ' marks'}</span>
        </div>
      </div>
    </Example>
  );
}
