import { useBrand, VIS_LOGO } from '../lib/brand';

/** The picture of the brand: the Vis mark, or the logo of a white label. */
export function BrandLogo({ className, alt = '', icon = false }: { className?: string; alt?: string; icon?: boolean }) {
  const { logo } = useBrand();
  const src = logo ?? (icon ? VIS_LOGO : '/assets/vis.svg');
  return <img src={src} alt={alt} className={className} aria-hidden={alt === '' ? true : undefined} />;
}
