import { useState } from 'react';
import { Button } from '@/components/Button/Button';
import { Example, Row } from '@/design/Example';
import { ImageGallery } from './ImageGallery';
import { ExpandableImage, ImageViewer } from './ImageViewer';

export const group = 'Files and media';

const hills = (sky: string) => `data:image/svg+xml,${encodeURIComponent(`<svg xmlns="http://www.w3.org/2000/svg" width="640" height="400">
  <rect width="640" height="400" fill="${sky}"/><circle cx="500" cy="110" r="48" fill="gold"/>
  <path d="M0 400 180 160l120 120 120-100 220 220z" fill="darkslategray"/></svg>`)}`;
const pictures = [
  { name: 'Morning', src: hills('lightsteelblue') },
  { name: 'Noon', src: hills('steelblue') },
  { name: 'Evening', src: hills('rosybrown') },
];

const dataUrl = (blob: Blob) => new Promise<string>((resolve, reject) => {
  const reader = new FileReader();
  reader.onload = () => resolve(String(reader.result));
  reader.onerror = () => reject(new Error('Could not read the picture'));
  reader.readAsDataURL(blob);
});

export default function ImageViewerExample() {
  const [isOpen, setOpen] = useState(false);
  const [edited, setEdited] = useState(pictures[0].src);
  return (
    <Example component="ImageViewer" summary="A picture on the full screen: zoom, pan, share, and draw on it when it can be edited.">
      <Row label="gallery">
        <ImageGallery>
          {pictures.map(({ name, src }, at) => (
            <ExpandableImage key={name} src={src} alt={name} galleryAt={at} className="block h-20 w-auto border border-edge" />
          ))}
        </ImageGallery>
      </Row>
      <Row label="editable">
        <ExpandableImage src={edited} alt="Sketch" onApply={async blob => setEdited(await dataUrl(blob))}
          className="block h-20 w-auto border border-edge" />
        <Button disabled={edited === pictures[0].src} onClick={() => setEdited(pictures[0].src)}>Reset</Button>
      </Row>
      <Row label="with a name"><ExpandableImage src={pictures[1].src} alt="Noon" className="size-8 object-cover"><span className="type-ui">noon.svg</span></ExpandableImage></Row>
      <Row label="ImageViewer"><Button aria-haspopup="dialog" onClick={() => setOpen(true)}>Open the viewer</Button></Row>
      {isOpen && <ImageViewer src={pictures[2].src} name="Evening" within="app" onClose={() => setOpen(false)} />}
    </Example>
  );
}
