import { type HTMLAttributes } from 'react';
import { cn } from '@/lib/utils';

export function SettingsItemList({ className, ...props }: HTMLAttributes<HTMLDivElement>) {
  return <div className={cn('min-w-0', className)} {...props} />;
}
