import { useBrand } from '../lib/brand';

/**
 * The picture of the brand: the Vis mark, or the logo of a white label.
 * The Vis wordmark is inline and takes the text color, so it follows the app theme.
 * An `<img>` SVG would follow the system color scheme and vanish on a light app theme.
 */
export function BrandLogo({ className, alt = '', icon = false }: { className?: string; alt?: string; icon?: boolean }) {
  const { logo } = useBrand();
  if (logo || icon) {
    const src = logo ?? '/assets/vis-icon.svg';
    return <img src={src} alt={alt} className={className} aria-hidden={alt === '' ? true : undefined} />;
  }
  return (
    <svg
      viewBox="0 -5 243 118"
      fill="currentColor"
      className={`text-dialog-foreground ${className ?? ''}`}
      role={alt ? 'img' : undefined}
      aria-label={alt || undefined}
      aria-hidden={alt === '' ? true : undefined}
      data-brand-wordmark=""
    >
      <path d="M0 0H34L39 16L9 26Z M23 66L52 56L59 78L84 0H118L78 110H39Z" />
      <circle cx="138" cy="10" r="15" />
      <path d="M123 29H153V110H123Z M242 37C230 28 217 25 203 25C179 25 165 36 165 53C165 83 213 76 213 87C213 95 189 94 174 82L161 101C173 110 188 113 203 113C229 113 243 102 243 85C243 54 195 61 195 50C195 43 215 44 230 54Z" />
      <path fill="var(--brand-yellow)" d="M11 32L41 22L50 50L21 60Z" />
    </svg>
  );
}
