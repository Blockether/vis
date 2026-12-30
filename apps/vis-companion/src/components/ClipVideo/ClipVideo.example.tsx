import { Example } from '@/design/Example';
import { CLIP } from '@/test-data/media-sample';
import { ClipVideo } from './ClipVideo';

export const group = 'Files and media';

export default function ClipVideoExample() {
  return (
    <Example component="ClipVideo" summary="A short video that plays in the page.">
      <ClipVideo src={CLIP} controls aria-label="A moving square" className="w-full max-w-sm" />
    </Example>
  );
}
