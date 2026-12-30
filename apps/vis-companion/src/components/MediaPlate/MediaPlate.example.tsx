import { ClipVideo } from '@/components/ClipVideo/ClipVideo';
import { ExpandableImage } from '@/components/ImageViewer/ImageViewer';
import { MediaShareButton } from '@/components/MediaShareButton/MediaShareButton';
import { Example, Row } from '@/design/Example';
import { mediaContentClass } from '@/lib/media-frame';
import { CLIP, PICTURES, PICTURE_SIZE } from '@/test-data/media-sample';
import { MediaPlate } from './MediaPlate';

export const group = 'Files and media';

export default function MediaPlateExample() {
  return (
    <Example component="MediaPlate" summary="A frame for one picture or clip, with its name, type and action.">
      <Row label="picture">
        <div className="w-full max-w-sm">
          <MediaPlate name="picture-1.svg" meta="SVG" size={PICTURE_SIZE}>
            <ExpandableImage src={PICTURES[0].src} alt={PICTURES[0].name} frameClassName="h-full w-full" className={mediaContentClass} />
          </MediaPlate>
        </div>
      </Row>
      <Row label="with an action">
        <div className="w-full max-w-sm">
          <MediaPlate name="clip.webm" meta="WEBM" action={<MediaShareButton name="clip.webm" load={async () => new Blob(['An example file'])} />}>
            <ClipVideo src={CLIP} controls aria-label="A moving square" className={mediaContentClass} />
          </MediaPlate>
        </div>
      </Row>
    </Example>
  );
}
