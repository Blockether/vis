import { Slot } from '@radix-ui/react-slot';
import { forwardRef, type HTMLAttributes } from 'react';
import { IsGroupedItem } from '@/components/Item/item-context';
import { cn } from '@/lib/utils';

/** Join the row borders. A class selector limits restyling when a turn mounts. */
export const ItemGroup = forwardRef<HTMLDivElement, HTMLAttributes<HTMLDivElement> & {
  asChild?: boolean;
}>(function ItemGroup({ asChild = false, className, ...props }, ref) {
  const Component = asChild ? Slot : 'div';
  return (
    <IsGroupedItem.Provider value>
      <Component
        ref={ref}
        data-slot="item-group"
        className={cn('isolate flex min-w-0 flex-col text-dialog-foreground [&>*:not(:first-child)]:-mt-(--layout-pixel)', className)}
        {...props}
      />
    </IsGroupedItem.Provider>
  );
});
ItemGroup.displayName = 'ItemGroup';
