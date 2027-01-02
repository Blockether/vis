import { Example } from '@/design/Example';
import { useVariants } from '@/design/useVariants';
import { storedZip } from '@/lib/zip-harness';
import { ZipArchive } from './ZipArchive';

export const group = 'Files and media';

const bytes = (text: string) => new TextEncoder().encode(text);
const bundle = storedZip([
  { name: 'docs/readme.md', data: bytes('# Export\n\nThis archive has the results of one run.\n') },
  { name: 'results/coverage.csv', data: bytes('file,lines\ncore.rs,92\nlist.rs,88\n') },
  { name: 'results/run.log', data: bytes('09:00 start\n09:02 done\n') },
  { name: 'results/a-long-folder-name/a-very-long-file-name-that-does-not-fit-on-one-line.bin', data: bytes('raw') },
]);
const empty = storedZip([]);
const broken = new Blob(['This text is not an archive at all.']);

const frame = 'w-full min-w-0 overflow-hidden border border-edge px-(--layout-md) sm:px-(--layout-lg)';

export default function ZipArchiveExample() {
  const mode = useVariants('Files', 'Empty', 'Invalid');
  const file = {
    Files: { blob: bundle, name: 'export.zip' },
    Empty: { blob: empty, name: 'empty.zip' },
    Invalid: { blob: broken, name: 'broken.zip' },
  }[mode.selected];
  return (
    <Example component="ZipArchive" summary="The files of a ZIP archive. Select one to read it, or save it alone." variants={mode}>
      <div className={frame + ' py-(--layout-md)'}>
        <ZipArchive key={mode.selected} blob={file.blob} name={file.name} />
      </div>
    </Example>
  );
}
