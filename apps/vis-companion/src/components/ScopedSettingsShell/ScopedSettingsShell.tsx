import type { ReactNode } from 'react';
import { DialogContent, Dialog } from '@/components/Dialog/Dialog';
import { Text } from '@/components/Text/Text';
import { scopeTitle } from '@/components/ScopedSettingsShell/scope-title';
import type { SettingLevel } from '@/lib/wire.generated';

export function ScopedSettingsShell({ target, catalogLabel, onClose, children }: {
  target: SettingLevel;
  catalogLabel?: string;
  onClose: () => void;
  children: ReactNode;
}) {
  const { scope, label, target_id } = target;
  // The split keeps one height on a phone. Session settings need no repeated title.
  return (
    <Dialog variant="split" onOpenChange={onClose}>
      <DialogContent className="settings-view border-0 sm:border-0" title={`${scopeTitle(scope)} settings`}
        subtitle={scope === 'session' ? undefined : label ?? catalogLabel ?? target_id}
        onClose={onClose} manageFocus>
        {children}
      </DialogContent>
    </Dialog>
  );
}

export function ScopedSettingsLoading({ target, onClose }: {
  target: SettingLevel;
  onClose: () => void;
}) {
  return (
    <ScopedSettingsShell target={target} onClose={onClose}>
      <Text as="p" variant="description" role="status" className="px-(--layout-gutter) py-(--layout-lg) text-center">
        Loading settings…
      </Text>
    </ScopedSettingsShell>
  );
}
