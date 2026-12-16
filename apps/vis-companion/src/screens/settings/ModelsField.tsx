import { useContext, useId, useState } from 'react';
import { ChevronIcon } from '@/components/icons';
import { CollapsibleContent } from '@/components/ui/collapsible';
import { Item } from '@/components/ui/item';
import { Text } from '@/components/ui/text';
import { isProviderAuthed, useProviderFleet } from '../../components/ProviderAuth';
import type { GatewayClient } from '../../lib/gateway';
import {
  availableChoices,
  parsePriority,
  resolvePriority,
  sameChoice,
  type ModelPriority,
  type ModelPresets,
} from '../../lib/model-priority';
import type { SettingValue, Toggle } from '../../lib/types';
import presetsJson from '../../../../../contract/engine/model-presets.json';
import { ProviderRouterDialog } from '../RouterScreen';
import { ModelPriorityEditor, profiles } from './ModelPriorityEditor';
import { SettingsPanel } from './SettingsLayout';
import { SettingMachine, SettingTag } from './SettingField';

/** The presets every gateway offers, from `contract/engine/model-presets.json`. */
const PRESETS: ModelPresets = presetsJson;

/**
 * A setting whose value is a model priority: either a preset that Vis runs, or
 * an ordered list of models it tries while the first one has quota left. A
 * locked row shows the same control and saves nothing.
 */
export function ModelsField({
  toggle,
  asPanel,
  busy,
  disabled = false,
  onSave,
}: {
  toggle: Toggle;
  asPanel: boolean;
  busy: boolean;
  /** Locked by a more specific scope: the value shows, but cannot change. */
  disabled?: boolean;
  onSave: (value: SettingValue) => Promise<boolean>;
}) {
  const machine = useContext(SettingMachine);
  const isLocked = busy || disabled || !machine;
  const [expanded, setExpanded] = useState(false);
  const body = useId();
  const value = parsePriority(toggle.value);
  const summary = value.mode === 'custom'
    ? `Custom · ${(value.custom ?? PRESETS[value.preset]).length}`
    : profiles.find(([id]) => id === value.preset)?.[1];
  const content = (
    <>
      {asPanel ? (
        <div className="space-y-2 px-3 py-3 sm:px-4">
          <Text as="p" variant="option" className="leading-relaxed">
            {toggle.id === 'subagent_models'
              ? 'Subagents handle tasks your agent delegates, such as reviewing code or checking tests. Give them a separate model order to keep routine work cheaper without changing the model you chat with.'
              : 'Your main agent answers your messages and coordinates the work in your session. Put your preferred model first and add alternatives so Vis can keep working when a provider reaches its limit.'}
          </Text>
          <Text as="p" variant="option" className="leading-relaxed">
            Choose Recommended to prioritize quality, cost, or a balance of both. Choose Custom to set the order yourself.
            Vis checks the list from top to bottom and favors models whose providers have quota left.
          </Text>
        </div>
      ) : toggle.description && (
        <Text as="p" variant="description" className="break-words px-3 sm:px-4">{toggle.description}</Text>
      )}
      {machine && (
        <PriorityEditor label={toggle.label} client={machine.client} value={value} isLocked={isLocked} onSave={onSave} />
      )}
    </>
  );
  if (asPanel) return <SettingsPanel title={toggle.label} isFoldable>{content}</SettingsPanel>;
  return (
    <div className="min-w-0">
      <Item aria-expanded={expanded} aria-controls={body} onClick={() => setExpanded(!expanded)}>
        <Text variant="label" className="min-w-0 flex-1 break-words">
          {toggle.label}<SettingTag />
        </Text>
        <Text variant="meta">{summary}</Text>
        <ChevronIcon open={expanded} className="size-3 shrink-0 text-dialog-hint" />
      </Item>
      <CollapsibleContent id={body} open={expanded}>
        {content}
      </CollapsibleContent>
    </div>
  );
}

/** The priority control of one machine, with the fleet its list can name. */
function PriorityEditor({
  label,
  client,
  value,
  isLocked,
  onSave,
}: {
  label: string;
  client: GatewayClient;
  value: ModelPriority;
  isLocked: boolean;
  onSave: (value: SettingValue) => Promise<boolean>;
}) {
  const { providers } = useProviderFleet(client);
  const [isOpen, setOpen] = useState(false);
  const fleet = providers ?? [];
  // A model a turn can reach belongs to a signed-in provider. Before the fleet
  // answers, every listed model stays, so a slow probe does not empty the list.
  const authed = fleet.filter(isProviderAuthed);
  const available = availableChoices(authed.length > 0 ? authed : fleet, {});
  const labels = Object.fromEntries(fleet.map((provider) => [provider.id, provider.label]));
  const models = resolvePriority(value, PRESETS, available);
  const save = (next: ModelPriority) =>
    isLocked ? Promise.resolve(false) : onSave(next as unknown as SettingValue);
  return (
    <div className="min-w-0">
      <ModelPriorityEditor
        label={label}
        value={value}
        presets={PRESETS}
        available={available}
        labels={labels}
        onChange={(next) => void save(next)}
        onAdd={() => {
          if (!isLocked) setOpen(true);
        }}
      />
      {isOpen && (
        <ProviderRouterDialog
          client={client}
          onChoose={async (pref) => {
            const picked = { provider: pref.provider ?? '', model: pref.model ?? '' };
            if (!picked.provider || !picked.model || models.some((entry) => sameChoice(entry, picked))) {
              return true;
            }
            return save({ mode: 'custom', preset: value.preset, custom: [...models, picked] });
          }}
          onClose={() => setOpen(false)}
        />
      )}
    </div>
  );
}
