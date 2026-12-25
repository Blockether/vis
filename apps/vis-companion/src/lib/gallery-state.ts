import { createContext, useContext, useEffect, useMemo } from 'react';

/** One step of a gallery: the bytes to show and the name to title them with. */
export type GalleryPicture = { src: string; name: string };

/**
 * Registration and CONTENT are two contexts on purpose.
 *
 * A picture registers itself from an effect, which writes the registry's state;
 * if the registrar changed identity with that state, every registered picture
 * would unregister and register again on each write and the gallery would spin
 * forever. The registrar is therefore stable for the life of the gallery and
 * only the ordered content re-renders the readers.
 */
export type GalleryRegistrar = {
  register: (at: number, picture: GalleryPicture) => void;
  forget: (at: number) => void;
  /** A picture opened full screen, so the viewer needs all the others too. */
  open: () => void;
};

export const RegistrarContext = createContext<GalleryRegistrar | null>(null);
/** True once a picture of the gallery was opened: tiles then load without being seen. */
export const GalleryOpenedContext = createContext(false);
export const PicturesContext = createContext<ReadonlyMap<number, GalleryPicture> | null>(null);

/**
 * Join the gallery this picture is laid out in, and report where it stands in
 * it — `null` outside a gallery, and `null` for the only picture in one, since
 * a viewer with nowhere to step must not offer to step.
 */
export function useGalleryStep(
  at: number | undefined,
  picture: GalleryPicture,
  isOpen: boolean,
): { pictures: GalleryPicture[]; at: number } | null {
  const registrar = useContext(RegistrarContext);
  const registered = useContext(PicturesContext);
  const { src, name } = picture;

  useEffect(() => {
    if (!registrar || at === undefined || !src) return;
    registrar.register(at, { src, name });
    return () => registrar.forget(at);
  }, [registrar, at, src, name]);

  useEffect(() => {
    if (isOpen && at !== undefined) registrar?.open();
  }, [registrar, at, isOpen]);

  return useMemo(() => {
    if (!registered || at === undefined || registered.size < 2) return null;
    const ordered = [...registered.entries()].sort(([left], [right]) => left - right);
    const step = ordered.findIndex(([ordinal]) => ordinal === at);
    if (step < 0) return null;
    return { pictures: ordered.map(([, entry]) => entry), at: step };
  }, [registered, at]);
}
