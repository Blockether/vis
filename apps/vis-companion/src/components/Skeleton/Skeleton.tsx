export function Skeleton({ lines, variant }: { lines: number; variant: 'text' | 'block' }) {
  const bar = 'animate-pulse bg-hover motion-reduce:animate-none';
  return (
    <div aria-hidden="true" data-slot="skeleton" className="space-y-(--layout-sm) py-(--layout-xs)">
      {variant === 'block' ? <div className={`${bar} h-20`} /> : Array.from({ length: lines }, (_, index) => (
        <div key={index} className={`${bar} h-3 ${index === lines - 1 ? 'w-2/3' : ''}`} />
      ))}
    </div>
  );
}
