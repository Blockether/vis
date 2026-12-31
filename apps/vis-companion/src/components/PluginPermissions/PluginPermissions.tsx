import { useId } from 'react';
import { Switch } from '@/components/Switch/Switch';
import { Text } from '@/components/Text/Text';
import type { PluginNetworkRule } from '@/lib/wire.generated';

type Props = {
  rules: PluginNetworkRule[];
  grants?: string[];
  pending?: string;
  disabled?: boolean;
  onChange?: (action: string, allowed: boolean) => void;
};

/** A package preview cannot grant access. The owner edits grants after installation. */
export function PluginPermissions({ rules, grants = [], pending, disabled, onChange }: Props) {
  const id = useId();
  // Keep keyboard focus while saving so Escape still reaches the dialog.
  const locked = disabled || !!pending;
  return <ul aria-label="Network requests" className="w-full min-w-0 divide-y divide-edge type-ui">
    {rules.map((rule, index) => {
      const description = id + '-' + index;
      return <li key={rule.action} className="flex items-center justify-between gap-(--layout-gap) py-(--layout-sm)">
        <div className="min-w-0 flex-1 wrap-anywhere">
          <Text variant="label">{rule.action}</Text>
          <div id={description}>
            <Text as="p" variant="meta" dir="ltr" className="select-text face-code">{rule.method} {rule.url}</Text>
            {rule.bearer && <Text variant="description" as="p">Gateway-managed token · Only the HTTP status is returned.</Text>}
          </div>
        </div>
        {onChange
          ? <Switch label={'Allow ' + rule.action} aria-describedby={description} checked={grants.includes(rule.action)}
              isBusy={pending === rule.action} aria-disabled={locked}
              onCheckedChange={value => { if (!locked) onChange(rule.action, value); }} />
          : <Text variant="meta">Off</Text>}
      </li>;
    })}
  </ul>;
}
