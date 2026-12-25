import { lazy, Suspense, useContext, useEffect, useState } from 'react';
import { Button } from '@/components/ui/button';
import { MinusIcon, PlusIcon } from '../../components/icons';
import type { AutomationsClient, AutomationsForm } from '../AutomationsScreen';
import { SettingsBandsOpen } from './settings-layout-context';
import { SettingsPanel } from './SettingsLayout';

const AutomationsBoard = lazy(async () => ({
  default: (await import('../AutomationsScreen')).AutomationsBoard,
}));

/**
 * AUTOMATIONS ARE A MACHINE SETTING. They run on one machine, with its models and
 * folders, so they stand under that machine's row in Settings, not in the app bar.
 * A machine that does not answer the automations request (an older or unavailable
 * gateway) shows no band. The band paints the machine's last answer at once and
 * then asks again. It opens closed, so the other settings stay near.
 */
export function AutomationsPanel({
  client,
  gatewayUrl,
}: {
  client: AutomationsClient;
  /** The address this app uses for the machine; it completes the webhook path. */
  gatewayUrl?: string;
}) {
  const bandsOpen = useContext(SettingsBandsOpen);
  const [isAvailable, setIsAvailable] = useState(() => client.isAutomationsAvailable() === true);
  const [isOpen, setIsOpen] = useState(bandsOpen);
  // The band owns the form, so its header + opens it like the + of the other bands.
  const [form, setForm] = useState<AutomationsForm>(null);
  const isCreating = form?.id === null;
  useEffect(() => {
    const controller = new AbortController();
    client
      .automations(controller.signal)
      .then((list) => {
        if (!controller.signal.aborted) setIsAvailable(Array.isArray(list?.automations));
      })
      .catch(() => {
        // A refusal is remembered as false; a lost network keeps the last answer.
        if (!controller.signal.aborted) setIsAvailable(client.isAutomationsAvailable() === true);
      });
    return () => controller.abort();
  }, [client]);
  if (!isAvailable) return null;
  const createLabel = isCreating ? 'Close the new automation' : 'New automation';
  return (
    <SettingsPanel
      title="Automations"
      disclosure={{
        isOpen,
        onToggle: () => setIsOpen((open) => !open),
        label: `${isOpen ? 'Hide' : 'Show'} automations`,
      }}
      action={
        <Button
          size="icon"
          variant="ghost"
          aria-label={createLabel}
          title={createLabel}
          aria-expanded={isCreating}
          onClick={() => setForm(isCreating ? null : { id: null })}
        >
          {isCreating ? <MinusIcon className="size-(--vis-icon-action)" /> : <PlusIcon className="size-(--vis-icon-action)" />}
        </Button>
      }
    >
      <Suspense fallback={null}>
        <AutomationsBoard
          client={client}
          gatewayUrl={gatewayUrl}
          form={form}
          onForm={setForm}
        />
      </Suspense>
    </SettingsPanel>
  );
}
