import { Button } from '@/components/ui/button';
import { Item } from '@/components/ui/item';
import { Tabs } from '@/components/ui/tabs';
import { Text } from '@/components/ui/text';
import { CheckIcon, MoveDownIcon, MoveUpIcon, PlusIcon, TrashIcon } from '@/components/icons';
import { resolvePriority, type ModelChoice, type ModelPresets, type ModelPriority } from '@/lib/model-priority';

const modes = [{ id: 'recommended', label: 'Recommended' }, { id: 'custom', label: 'Custom' }];
const profiles = [
  ['quality', 'Max quality', 'Strongest models first'],
  ['balanced', 'Balanced', 'Balance quality and cost'],
  ['cost', 'Cost effective', 'Lowest cost first'],
] as const;

export function ModelPriorityEditor({ value, presets, available, labels, onChange, onAdd }: {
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
    <Tabs label="Model selection" choices={modes} selected={value.mode} className="space-y-0"
      onSelect={(id) => onChange(id === 'custom'
        ? { ...value, mode: 'custom', custom: value.custom ?? models }
        : { ...value, mode: 'recommended' })}>
      {!editing ? (
        <div className="divide-y divide-edge">
          {profiles.map(([id, label, hint]) => (
            <Item key={id} selected={value.preset === id} aria-pressed={value.preset === id}
              onClick={() => onChange({ ...value, preset: id })}>
              <span className="grid flex-1 text-left">
                <Text variant="label">{label}</Text>
                <Text variant="description">{hint}</Text>
              </span>
              {value.preset === id && <CheckIcon className="size-4 text-accent-ink" />}
            </Item>
          ))}
        </div>
      ) : (
        <>
          <div className="border-y border-edge-strong bg-panel-2 px-4 py-3">
            <Text as="p" variant="label">Model priority</Text>
            <Text as="p" variant="description">Vis tries the first model with quota left.</Text>
          </div>
          <ol className="divide-y divide-edge" aria-label="Model priority">
            {models.map(({ provider, model }, index) => (
              <li key={JSON.stringify([provider, model])} className="flex items-center gap-2 px-3 py-2">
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
          {!models.length && <Text as="p" variant="description" className="p-4">No models available in this list.</Text>}
          <Item className="gap-2 border-t border-edge" onClick={onAdd}>
            <PlusIcon className="size-4" /> Add model
          </Item>
        </>
      )}
    </Tabs>
  );
}
