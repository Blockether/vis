import { useState } from 'react';
import { Button } from '@/components/Button/Button';
import { Example } from '@/design/Example';
import { AttachmentFileActions } from './AttachmentFileActions';

export const group = 'Files and media';

const drawing = `<svg xmlns="http://www.w3.org/2000/svg" width="320" height="120">
  <rect width="320" height="120" fill="slategray"/><path d="M20 100 90 40l50 40 60-60 100 80z" fill="goldenrod"/></svg>`;

const readNotes = async () => new Blob(['Release notes\n\n- Faster start\n- One new theme\n']);
const readPicture = async () => {
  const image = new Image();
  image.src = `data:image/svg+xml,${encodeURIComponent(drawing)}`;
  await image.decode();
  const canvas = Object.assign(document.createElement('canvas'), { width: 320, height: 120 });
  canvas.getContext('2d')?.drawImage(image, 0, 0);
  return new Promise<Blob>((resolve, reject) => canvas.toBlob(blob => blob ? resolve(blob) : reject(new Error('No picture'))));
};
const readNothing = async (): Promise<Blob> => { throw new Error('Gone'); };

const files = [
  { name: 'notes.txt', mediaType: 'text/plain', read: readNotes },
  { name: 'a-very-long-name-of-a-backup-from-the-last-week-of-the-year.zip', mediaType: 'application/zip', read: readNotes },
  { name: 'removed.json', mediaType: 'application/json', read: readNothing },
];
const row = 'space-y-(--layout-sm) p-(--layout-md)';

export default function AttachmentFileActionsExample() {
  const [open, setOpen] = useState(true);
  const [isListed, setListed] = useState(true);
  return (
    <Example component="AttachmentFileActions" summary="Preview and download one attached file. An archive has no preview, and removed.json fails.">
      <ul className="w-full divide-y divide-edge border border-edge type-ui text-dialog-hint">
        <li className={row}>
          <AttachmentFileActions name="hills.png" mediaType="image/png" read={readPicture} preview={{ open, toggle: () => setOpen(!open) }} />
        </li>
        {files.map(file => <li key={file.name} className={row}><AttachmentFileActions {...file} /></li>)}
        <li className={row}>
          {isListed
            ? <AttachmentFileActions name="own.zip" mediaType="application/zip" read={readNotes}>
              <Button variant="cancel" onClick={() => setListed(false)}>Withdraw</Button>
            </AttachmentFileActions>
            : <Button variant="outline" onClick={() => setListed(true)}>Bring own.zip back</Button>}
        </li>
      </ul>
    </Example>
  );
}
