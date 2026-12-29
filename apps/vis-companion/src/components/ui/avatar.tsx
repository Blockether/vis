import { cn } from '@/lib/utils';

const SIZES = {
  small: 'size-(--vis-avatar-small-size) type-control-caption',
  medium: 'size-(--vis-avatar-size) type-control-detail',
  large: 'size-(--vis-avatar-large-size) type-control-copy',
};

export function Avatar({ name, size, className }: { name: string; size: keyof typeof SIZES; className?: string }) {
  const initials = name.trim().split(/\s+/u).slice(0, 2).map((part) => [...part][0] ?? '').join('').toUpperCase();
  return <span role="img" aria-label={name} data-slot="avatar" className={cn('inline-grid place-items-center bg-hover face-app emphasis-heading', SIZES[size], className)}>{initials}</span>;
}
