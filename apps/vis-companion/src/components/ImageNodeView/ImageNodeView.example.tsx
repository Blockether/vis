import { Example } from '@/design/Example';
import { useVariants } from '@/design/useVariants';
import type { ViewPicture } from '@/lib/wire.generated';
import { ImageNodeView } from './ImageNodeView';

export const group = 'Files and media';

const size = { media_type: 'image/png', width: 320, height: 180 } as const;
const before: ViewPicture = {
  ...size,
  data: 'iVBORw0KGgoAAAANSUhEUgAAAUAAAAC0AgMAAACYih2CAAAADFBMVEX19fC+w8jmqh5GUF/1VtxVAAAAnUlEQVR42u3YyxFAMBQF0DSRerRgo1+dsTQYn+H5hHMLOAvJu28idcFJwFeCbRoH6NoA5+BS6hQcIBBYHJibcYCBYHWgmFdPGfgHUH0BrQBgKGhSBnD6cTcCvAN0se0U4B4wH5y6cDCgHIDaBgi8vA+BZYAmBQi89HkLPF9fz4NeUsoBeLIcgJ8B/fsC2ilAIBAIBAKBQCAQCPws2ANyj7PQA2rONgAAAABJRU5ErkJggg==',
};
const after: ViewPicture = {
  ...size,
  data: 'iVBORw0KGgoAAAANSUhEUgAAAUAAAAC0AgMAAACYih2CAAAADFBMVEX19fC+w8jmqh5GUF/1VtxVAAAAqElEQVR42u3YwRHCIBAFUJqgiTRhC15sMlWkMz06ETVOWNTA+wW8Q2D/DknX4CTgX4JLWgfo2gBL8FXOKThAIPBwYL6sAwwETzuK+e0pA0cA1RfQCgCGgiblDj5+3I0AvwG62HYK8BMw75y6cDCgHIDaBghs3ofAY4AmBQhs+rwF1tfX70EvKeUArCwHYDegf19AOwUIBD7LNBcBAoFA4BigNQoEAvsCb0B7mhmc8sWyAAAAAElFTkSuQmCC',
};

const images = {
  Single: { id: 'one', alt: 'Settings page', ...after },
  Compare: { id: 'pair', alt: 'Settings page', ...after, before },
  'No preview': { id: 'facts', alt: 'Large scan', ...size, bytes: 4_200_000 },
  Broken: { id: 'broken', alt: 'Damaged picture', ...size, data: 'AAAA' },
};

export default function ImageNodeViewExample() {
  const mode = useVariants('Single', 'Compare', 'No preview', 'Broken');
  return (
    <Example component="ImageNodeView" summary="Open a picture or compare two versions. Try a missing or damaged preview." variants={mode}>
      <div className="w-full min-w-0">
        <ImageNodeView key={mode.selected} node={{ type: 'image', ...images[mode.selected] }} />
      </div>
    </Example>
  );
}
