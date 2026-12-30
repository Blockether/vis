import { ExpandableImage } from '@/components/ImageViewer/ImageViewer';
import { Example } from '@/design/Example';
import { mediaTileContentClass } from '@/lib/media-frame';
import { PICTURES, PICTURE_SIZE } from '@/test-data/media-sample';
import { MediaCarousel, MediaTile } from './MediaCarousel';

export const group = 'Files and media';

export default function MediaCarouselExample() {
  return (
    <Example component="MediaCarousel" summary="Several pictures in one row that scrolls sideways.">
      <div className="w-full min-w-0">
        <MediaCarousel summary="5 images">
          {PICTURES.map(({ name, src }, at) => (
            <MediaTile key={name} size={PICTURE_SIZE}>
              <ExpandableImage src={src} alt={name} galleryAt={at} frameClassName="h-full w-full" className={mediaTileContentClass} />
            </MediaTile>
          ))}
        </MediaCarousel>
      </div>
    </Example>
  );
}
