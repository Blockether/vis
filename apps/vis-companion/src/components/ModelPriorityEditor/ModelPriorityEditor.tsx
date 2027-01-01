import { profiles } from './priority-profiles';
import { SettingInfo } from '@/components/SettingInfo/SettingInfo';
import { Button } from '@/components/Button/Button';
import { Item } from '@/components/Item/Item';
import { Tabs } from '@/components/Tabs/Tabs';
import { Text } from '@/components/Text/Text';
import { MoveDownIcon, MoveUpIcon, PlusIcon, TrashIcon } from '@/components/Icons/Icons';
import { editableOrder, resolvePriority, sameChoice, type FleetModel, type ModelChoice, type ModelPresets } from '@/lib/model-priority';
import { formatPin } from '@/lib/provider-accounts';
import type { ModelsValue } from '@/lib/wire.generated';

const modes = [{ id: 'recommended', label: 'Recommended' }, { id: 'custom', label: 'Custom' }];
export function ModelPriorityEditor({ label, value, presets, available, labels, accounts, onChange, onAdd }: {
  label: string;
  value: ModelsValue;
  presets: ModelPresets;
  available: FleetModel[];
  labels: Record<string, string>;
  /** The label of each account by its id. An unknown account shows its id. */
  accounts: Record<string, string>;
  onChange: (value: ModelsValue) => void;
  onAdd: () => void;
}) {
  const models = resolvePriority(value, presets, available);
  const editing = value.mode === 'custom';
  const accountOf = ({ account }: ModelChoice) => account ? accounts[account] || account : null;
  const nameOf = (entry: ModelChoice) => formatPin({ ...entry, label: accountOf(entry) });
  const order = editableOrder(value, models);
  const update = (custom: ModelChoice[]) => onChange({ ...value, custom });
  function swap(a: ModelChoice, b: ModelChoice) {
    update(order.map((entry) => sameChoice(entry, a) ? b : sameChoice(entry, b) ? a : entry));
  }
  return (
    <Tabs label={label} choices={modes} selected={value.mode} className="space-y-0"
      bar={{ className: 'flex min-h-(--layout-row) items-stretch bg-panel-2' }}
      onSelect={(id) => onChange(id === 'custom'
        ? { ...value, mode: 'custom', custom: value.custom ?? models }
        : { ...value, mode: 'recommended' })}>
      {!editing ? (
        <div>
          {profiles.map(([id, label, hint]) => (
            <div key={id} className="flex min-h-(--layout-row) items-center px-(--layout-gutter) has-[[aria-pressed=true]]:bg-accent has-[[aria-pressed=true]]:text-accent-foreground has-[[aria-pressed=true]]:[&_button]:text-accent-foreground">
              <Button variant="plain" aria-pressed={value.preset === id} className="min-h-(--layout-row) flex-1 text-left type-settings-detail aria-pressed:text-accent-foreground aria-pressed:underline"
                onClick={() => onChange({ ...value, preset: id })}>
                {label}
              </Button>
              <SettingInfo label={label} hint={hint} />
            </div>
          ))}
        </div>
      ) : (
        <>
          <ol aria-label="Model priority">
            {models.map((entry, index) => (
              <li key={JSON.stringify([entry.provider, entry.model, entry.account])} className="flex items-center icon-row px-(--layout-gutter) py-(--layout-sm)">
                <Text variant="meta" className="w-5 text-center">{index + 1}</Text>
                <span className="grid min-w-0 flex-1">
                  <Text variant="option" className="break-all">{entry.model}</Text>
                  <Text variant="meta">{[labels[entry.provider] ?? entry.provider, accountOf(entry)].filter(Boolean).join(' · ')}</Text>
                </span>
                <Button size="icon" variant="plain" aria-label={`Move ${nameOf(entry)} up`}
                  disabled={index === 0} onClick={() => swap(entry, models[index - 1])}>
                  <MoveUpIcon className="size-(--icon-action)" />
                </Button>
                <Button size="icon" variant="plain" aria-label={`Move ${nameOf(entry)} down`}
                  disabled={index === models.length - 1} onClick={() => swap(entry, models[index + 1])}>
                  <MoveDownIcon className="size-(--icon-action)" />
                </Button>
                <Button size="icon" variant="remove" aria-label={`Remove ${nameOf(entry)}`}
                  onClick={() => update(order.filter((item) => !sameChoice(item, entry)))}>
                  <TrashIcon className="size-(--icon-action)" />
                </Button>
              </li>
            ))}
          </ol>
          {!models.length && <Text as="p" variant="description" className="px-(--layout-gutter) py-(--layout-lg)">No models available in this list.</Text>}
          <Item className="gap-(--layout-gap)" onClick={onAdd}>
            <PlusIcon className="size-(--icon-row)" /> Add model
          </Item>
        </>
      )}
    </Tabs>
  );
}
