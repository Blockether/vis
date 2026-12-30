import { useRef, useState } from 'react';
import { Example } from '@/design/Example';
import { cropTransform, initialCrop } from '@/lib/crop';
import type { Rect } from '@/lib/zoom-pan';
import { CropFrame, CropTools } from './CropFrame';

export const group = 'Files and media';

const picture = `data:image/svg+xml,${encodeURIComponent(`<svg xmlns="http://www.w3.org/2000/svg" width="320" height="180">
  <rect width="320" height="180" fill="slategray"/><circle cx="250" cy="50" r="24" fill="gold"/>
  <path d="M0 180 90 70l60 60 60-50 110 100z" fill="darkslategray"/></svg>`)}`;
const start: Rect = { x: 0.1, y: 0.1, width: 0.8, height: 0.8 };

export default function CropFrameExample() {
  const [area, setArea] = useState(start);
  const [options, setOptions] = useState(initialCrop);
  const [note, setNote] = useState('Drag the frame or a corner.');
  const image = useRef<HTMLImageElement>(null);
  const { turns, flipped } = cropTransform(options);
  const reset = (text: string) => {
    setArea(start);
    setOptions(initialCrop);
    setNote(text);
  };
  return (
    <Example component="CropFrame" summary="A frame over a picture, with its ratio, flip and turn tools.">
      <div className="relative grid h-80 w-full place-items-center overflow-hidden border border-edge bg-panel-2 pb-(--layout-panel)">
        <div className="relative" style={{ rotate: `${-90 * turns}deg`, scale: flipped ? (turns % 2 ? '1 -1' : '-1 1') : undefined }}>
          <img ref={image} src={picture} alt="Hills under the sun" draggable={false} className="block w-64 select-none" />
          <CropFrame area={area} onChange={setArea} options={options} />
        </div>
        <CropTools options={options} change={setOptions} area={area} onChange={setArea} imageRef={image} busy={false}
          cancel={() => reset('Crop cancelled.')}
          apply={async () => setNote(`Cropped to ${Math.round(area.width * 100)}% by ${Math.round(area.height * 100)}%.`)} />
      </div>
      <span role="status" className="type-ui text-dialog-hint">{note}</span>
    </Example>
  );
}
