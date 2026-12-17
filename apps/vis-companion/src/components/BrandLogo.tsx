import { useBrand } from '../lib/brand';

/** The picture of the brand: the Vis mark, or the logo of a white label. */
export function BrandLogo({ className, alt = '', icon = false }: { className?: string; alt?: string; icon?: boolean }) {
  const { logo } = useBrand();
  const src = logo ?? (icon ? '/assets/vis-icon.svg' : '/assets/vis.svg');
  return <img src={src} alt={alt} className={className} aria-hidden={alt === '' ? true : undefined} />;
}
