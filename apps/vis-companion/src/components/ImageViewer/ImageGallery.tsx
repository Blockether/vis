import { useMemo, useState, type ReactNode } from 'react';
import { type GalleryPicture, type GalleryRegistrar, GalleryOpenedContext, RegistrarContext, PicturesContext } from '@/lib/gallery-state';

/**
 * The pictures under it are ONE gallery: opening any of them can walk to the
 * others without going back to the transcript.
 *
 * The group is discovered rather than declared because the bytes are not: a
 * produced artifact is a descriptor until its tile fetches an object URL, so
 * the list a viewer can step through only exists once the tiles are mounted.
 * Each picture carries the ORDINAL its call site laid it out with, so the order
 * is the reading order of the carousel and never the order in which slow bytes
 * happened to land.
 */
export function ImageGallery({ children }: { children: ReactNode }) {
  const [pictures, setPictures] = useState<ReadonlyMap<number, GalleryPicture>>(() => new Map());
  const [isOpened, setIsOpened] = useState(false);
  const registrar = useMemo<GalleryRegistrar>(
    () => ({
      register(at, picture) {
        setPictures((current) => {
          const seen = current.get(at);
          if (
            seen &&
            seen.src === picture.src &&
            seen.name === picture.name
          ) {
            return current;
          }
          const next = new Map(current);
          next.set(at, picture);
          return next;
        });
      },
      forget(at) {
        setPictures((current) => {
          if (!current.has(at)) return current;
          const next = new Map(current);
          next.delete(at);
          return next;
        });
      },
      open() {
        setIsOpened(true);
      },
    }),
    [],
  );

  return (
    <RegistrarContext.Provider value={registrar}>
      <GalleryOpenedContext.Provider value={isOpened}>
        <PicturesContext.Provider value={pictures}>{children}</PicturesContext.Provider>
      </GalleryOpenedContext.Provider>
    </RegistrarContext.Provider>
  );
}
