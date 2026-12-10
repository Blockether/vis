import { cn } from '@/lib/utils';

const SIZES = { small: 'size-6 text-meta', medium: 'size-9 text-ui', large: 'size-12 text-body' };

export function Avatar({ name, size, className }: { name: string; size: keyof typeof SIZES; className?: string }) {
  const initials = name.trim().split(/\s+/u).slice(0, 2).map((part) => [...part][0] ?? '').join('').toUpperCase();
  return <span role="img" aria-label={name} data-slot="avatar" className={cn('inline-grid place-items-center rounded-full bg-hover font-mono font-semibold', SIZES[size], className)}>{initials}</span>;
}
