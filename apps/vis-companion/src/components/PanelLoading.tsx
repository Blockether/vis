import { Skeleton } from './ui/skeleton';

export function PanelLoading({ label }: { label: string }) {
  return (
    <div role="status" className="p-(--layout-gutter)">
      <span className="sr-only">{label}</span>
      <Skeleton variant="text" lines={6} />
    </div>
  );
}
