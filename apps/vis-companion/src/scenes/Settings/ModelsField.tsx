import { SaveIndicator } from '@/components/SaveIndicator/SaveIndicator';
import { type SaveStatus } from '@/lib/ui/use-save-status';
import { SettingInfo } from '@/components/SettingInfo/SettingInfo';
import { useContext, useId, useState } from 'react';
import { AgentIcon, ChevronIcon, SubagentsIcon } from '@/components/Icons/Icons';
import { CollapsibleContent } from '@/components/Collapsible/Collapsible';
import { Item } from '@/components/Item/Item';
import { Text } from '@/components/Text/Text';
import { isProviderAuthed } from '@/components/ProviderAuth/provider-auth';
import { useProviderFleet } from '@/hooks/useProviderAuth';
import type { GatewayClient } from '@/lib/gateway';
import {
  availableChoices,
  editableOrder,
  parsePriority,
  resolvePriority,
  sameChoice,
  type ModelPresets,
} from '@/lib/model-priority';
import type { ModelsValue, Setting, SettingValue } from '@/lib/wire.generated';
import presetsJson from '../../../../../contract/engine/model-presets.json';
import { ProviderRouterDialog } from '@/scenes/Router/RouterScreen';
import { profiles } from '@/components/ModelPriorityEditor/priority-profiles';
import { ModelPriorityEditor } from '@/components/ModelPriorityEditor/ModelPriorityEditor';
import { SettingsDisclosure } from '@/components/SettingsSection/SettingsSection';
import { SettingMachine } from './setting-context';
import { SettingTag } from './SettingField';

/** The presets every gateway offers, from `contract/engine/model-presets.json`. */
const PRESETS: ModelPresets = presetsJson;

/**
 * A setting whose value is a model priority: either a preset that Vis runs, or
 * an ordered list of models it tries while the first one has quota left. A
 * locked row shows the same control and saves nothing.
 */
export function ModelsField({
  status,
  toggle,
  asPanel,
  busy,
  disabled = false,
  onSave,
}: {
  status?: SaveStatus;
  toggle: Setting;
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
      <div className="flex min-h-(--layout-row) items-center px-(--layout-gutter)">
        <Text variant="label">{asPanel ? 'Model priority' : toggle.label}</Text>
        <SaveIndicator label={toggle.label} status={status} />
        <SettingInfo label={toggle.label} hint={asPanel ? (
          <>
            {toggle.id === 'subagent_models'
              ? 'Subagents handle tasks your agent delegates. Give them a separate model order to control cost.'
              : 'Your main agent answers your messages and coordinates the work in your session.'}
            {' Choose Recommended to balance quality and cost, or Custom to set the order. Vis uses the first model with quota left.'}
          </>
        ) : toggle.description} />
      </div>
      {machine && (
        <PriorityEditor label={toggle.label} client={machine.client} value={value} isLocked={isLocked} onSave={onSave} />
      )}
    </>
  );
  if (asPanel) {
    const Icon = toggle.id === 'subagent_models' ? SubagentsIcon : AgentIcon;
    return (
      <div>
        <SettingsDisclosure icon={<Icon className="size-(--icon-row)" />} label={toggle.label}
          value={value.mode === 'custom' ? summary ?? 'Custom' : `Recommended · ${summary}`}
          isOpen={expanded} aria-controls={body} onClick={() => setExpanded(!expanded)} />
        <CollapsibleContent id={body} open={expanded} className="settings-expanded pl-(--layout-indent)">{content}</CollapsibleContent>
      </div>
    );
  }
  return (
    <div className="min-w-0">
      <Item aria-expanded={expanded} aria-controls={body} onClick={() => setExpanded(!expanded)}>
        <Text variant="label" className="min-w-0 flex-1 break-words">
          {toggle.label}<SettingTag />
        </Text>
        <Text variant="setting-value">{summary}</Text>
        <ChevronIcon open={expanded} className="size-(--icon-row) shrink-0 text-dialog-hint" />
      </Item>
      <CollapsibleContent id={body} open={expanded} className="settings-expanded">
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
  value: ModelsValue;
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
  const accounts = Object.fromEntries(fleet.flatMap((provider) => (provider.accounts ?? []).map((row) => [row.account, row.label])));
  const order = editableOrder(value, resolvePriority(value, PRESETS, available));
  const save = (next: ModelsValue) =>
    isLocked ? Promise.resolve(false) : onSave({ ...next });
  return (
    <div className="min-w-0">
      <ModelPriorityEditor
        label={label}
        value={value}
        presets={PRESETS}
        available={available}
        labels={labels}
        accounts={accounts}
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
            if (!picked.provider || !picked.model || order.some((entry) => sameChoice(entry, picked))) {
              return true;
            }
            return save({ mode: 'custom', preset: value.preset, custom: [...order, picked] });
          }}
          onClose={() => setOpen(false)}
        />
      )}
    </div>
  );
}
