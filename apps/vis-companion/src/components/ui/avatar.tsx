import { cn } from '@/lib/utils';

const SIZES = { small: 'size-6 type-control-caption', medium: 'size-9 type-control-detail', large: 'size-12 type-control-copy' };

export function Avatar({ name, size, className }: { name: string; size: keyof typeof SIZES; className?: string }) {
  const initials = name.trim().split(/\s+/u).slice(0, 2).map((part) => [...part][0] ?? '').join('').toUpperCase();
  return <span role="img" aria-label={name} data-slot="avatar" className={cn('inline-grid place-items-center rounded-full bg-hover face-app emphasis-heading', SIZES[size], className)}>{initials}</span>;
}
