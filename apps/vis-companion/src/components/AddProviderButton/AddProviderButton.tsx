import { useEffect } from 'react';
import { Button } from '@/components/Button/Button';
import { Text } from '@/components/Text/Text';
import { ChevronIcon, PlusIcon } from '@/components/Icons/Icons';
import { type ProviderAuth } from '@/lib/provider-auth';

/**
 * Add a provider TO THE GATEWAY'S MACHINE, from the panel's own band.
 *
 * A provider is not a client setting: the daemon writes it into its own config
 * next to its own credentials, so this picker only offers what that machine
 * reported as missing, and the add is finished by the very same flow panel a
 * sign-in uses.
 *
 * THE VERB OPENS A BAND, NEVER A SECOND DIALOG. The list used to be a sheet over
 * the settings dialog — a dialog standing on the dialog it was opened from,
 * reported over its own screenshot — and before that a bordered panel standing
 * permanently open under the provider list, so the accounts the panel was opened
 * FOR ended below a form for an account that does not exist yet. A disclosure is
 * neither: nothing of it paints until this verb is pressed, what paints then is
 * one more band of the Providers panel, and the same verb closes it again.
 *
 * A machine with every provider already configured has no button at all — the
 * panel asks the gateway BEFORE it paints, and renders nothing until the answer
 * is a non-empty list.
 */
export function AddProviderButton({
  auth,
  isOpen,
  onToggle,
}: {
  auth: ProviderAuth;
  /** Whether the picker band is open; the panel holding both owns that state. */
  isOpen: boolean;
  onToggle: () => void;
}) {
  const { presets, loadPresets, pending } = auth;

  // Only the daemon knows what is still addable, so ask on mount — and again
  // whenever a removal puts a preset back in play (`presets` drops to `null`).
  // A failed probe answers `[]`, which is why this can never loop.
  useEffect(() => {
    if (presets === null && pending !== 'presets') void loadPresets();
  }, [presets, pending, loadPresets]);

  if (presets === null) return null;

  return (
    <Button
      variant="plain"
      className="flex min-h-(--layout-row) w-full items-center gap-(--layout-gap) px-(--layout-gutter) text-left hover:text-accent-ink"
      aria-label={isOpen ? 'Hide the providers this machine can add' : 'Add a provider'}
      aria-expanded={isOpen}
      onClick={onToggle}
    >
      <PlusIcon className="size-(--icon-row) text-dialog-hint" />
      <Text variant="label">More providers</Text>
      <Text variant="setting-value" className="ml-auto">{presets.length} available</Text>
      <ChevronIcon open={isOpen} className="size-(--icon-row) text-dialog-hint" />
    </Button>
  );
}
