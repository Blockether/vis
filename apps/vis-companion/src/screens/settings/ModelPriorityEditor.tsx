import { SettingInfo } from '@/components/ui/setting-info';
import { Button } from '@/components/ui/button';
import { Item } from '@/components/ui/item';
import { Tabs } from '@/components/ui/tabs';
import { Text } from '@/components/ui/text';
import { MoveDownIcon, MoveUpIcon, PlusIcon, TrashIcon } from '@/components/icons';
import { resolvePriority, type ModelChoice, type ModelPresets, type ModelPriority } from '@/lib/model-priority';

const modes = [{ id: 'recommended', label: 'Recommended' }, { id: 'custom', label: 'Custom' }];
export const profiles = [
  ['quality', 'Max quality', 'Strongest models first'],
  ['balanced', 'Balanced', 'Balance quality and cost'],
  ['cost', 'Cost effective', 'Lowest cost first'],
] as const;

export function ModelPriorityEditor({ label, value, presets, available, labels, onChange, onAdd }: {
  label: string;
  value: ModelPriority;
  presets: ModelPresets;
  available: ModelChoice[];
  labels: Record<string, string>;
  onChange: (value: ModelPriority) => void;
  onAdd: () => void;
}) {
  const models = resolvePriority(value, presets, available);
  const editing = value.mode === 'custom';
  const update = (custom: ModelChoice[]) => onChange({ ...value, custom });
  function move(index: number, step: number) {
    const next = [...models];
    [next[index], next[index + step]] = [next[index + step], next[index]];
    update(next);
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
            <div key={id} className="flex min-h-(--layout-row) items-center px-(--layout-gutter) has-[[aria-pressed=true]]:bg-accent has-[[aria-pressed=true]]:text-accent-foreground">
              <Button variant="plain" aria-pressed={value.preset === id} className="min-h-(--layout-row) flex-1 text-left type-settings-detail aria-pressed:text-accent-ink aria-pressed:underline"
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
            {models.map(({ provider, model }, index) => (
              <li key={JSON.stringify([provider, model])} className="flex items-center gap-(--layout-gap) px-(--layout-gutter) py-(--layout-sm)">
                <Text variant="meta" className="w-5 text-center">{index + 1}</Text>
                <span className="grid min-w-0 flex-1">
                  <Text variant="option" className="break-all">{model}</Text>
                  <Text variant="meta">{labels[provider] ?? provider}</Text>
                </span>
                <Button size="icon" variant="ghost" aria-label={`Move ${provider}/${model} up`}
                  disabled={index === 0} onClick={() => move(index, -1)}>
                  <MoveUpIcon className="size-4" />
                </Button>
                <Button size="icon" variant="ghost" aria-label={`Move ${provider}/${model} down`}
                  disabled={index === models.length - 1} onClick={() => move(index, 1)}>
                  <MoveDownIcon className="size-4" />
                </Button>
                <Button size="icon" variant="remove" aria-label={`Remove ${provider}/${model}`}
                  onClick={() => update(models.filter((_, at) => at !== index))}>
                  <TrashIcon className="size-4" />
                </Button>
              </li>
            ))}
          </ol>
          {!models.length && <Text as="p" variant="description" className="px-(--layout-gutter) py-(--layout-lg)">No models available in this list.</Text>}
          <Item className="gap-(--layout-gap)" onClick={onAdd}>
            <PlusIcon className="size-4" /> Add model
          </Item>
        </>
      )}
    </Tabs>
  );
}
