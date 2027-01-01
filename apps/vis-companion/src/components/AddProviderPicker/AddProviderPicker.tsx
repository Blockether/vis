import { Select } from '@/components/Select/Select';
import { FormLabel } from '@/components/FormLabel/FormLabel';
import { ChevronIcon, PlusIcon } from '@/components/Icons/Icons';
import { useEffect, useState, type ReactNode } from 'react';
import type { ProviderAdd, ProviderPreset } from '@/lib/wire.generated';
import { ProviderMark } from '@/components/ProviderMark/ProviderMark';
import { Button } from '@/components/Button/Button';
import { Input } from '@/components/Input/Input';
import { SearchInput } from '@/components/SearchInput/SearchInput';
import { Item } from '@/components/Item/Item';
import { Text } from '@/components/Text/Text';
import { type ProviderAuth, presetHint } from '@/lib/provider-auth';
import { providerField } from '@/components/AddProviderPicker/provider-field';

export function AddProviderBand({ auth }: { auth: ProviderAuth }) {
  const [isOpen, setOpen] = useState(false);
  const { presets, loadPresets, pending } = auth;
  useEffect(() => {
    if (presets === null && pending !== 'presets') void loadPresets();
  }, [presets, pending, loadPresets]);
  if (presets === null) return null;
  return (
    <>
      <Button
        variant="plain"
        className="flex min-h-(--layout-row) w-full items-center gap-(--layout-gap) px-(--layout-gutter) text-left hover:text-accent-ink"
        aria-label={isOpen ? 'Hide the providers this machine can add' : 'Add a provider'}
        aria-expanded={isOpen}
        onClick={() => setOpen(open => !open)}
      >
        <PlusIcon className="size-(--icon-row) text-dialog-hint" />
        <Text variant="label">More providers</Text>
        <Text variant="setting-value" className="ml-auto">{presets.length} available</Text>
        <ChevronIcon open={isOpen} className="size-(--icon-row) text-dialog-hint" />
      </Button>
      {isOpen && <AddProviderPicker auth={auth} onClose={() => setOpen(false)} />}
    </>
  );
}

export function AddProviderPicker({ auth, onClose }: { auth: ProviderAuth; onClose: () => void }) {
  const { presets, pending } = auth;
  const [chosen, setChosen] = useState<ProviderPreset | null>(null);
  const [query, setQuery] = useState('');
  if (presets === null) return null;
  if (chosen) return <ProviderEndpoint auth={auth} chosen={chosen} onBack={() => setChosen(null)} onClose={onClose} />;

  return (
    <ProviderFields>
      <div className="min-w-0">
        <SearchInput aria-label="Search providers" placeholder="Search providers" value={query}
          onChange={event => setQuery(event.target.value)} onClear={() => setQuery('')} />
        <Item onClick={() => {
          setChosen({ id: '', label: 'custom provider', models: [], is_local: false, auth_kind: 'api-key', base_url: 'http://localhost:1234/v1' });
        }}>Custom provider</Item>
        {presets.filter(row => `${row.label} ${row.id}`.toLowerCase().includes(query.trim().toLowerCase())).map((preset) => {
          const adding = pending === `add:${preset.id}`;
          return (
            <Item
              key={preset.id}
              className="min-h-(--layout-row) gap-(--layout-gap) py-0"
              disabled={adding}
              onClick={() => {
                if (preset.is_local || preset.id === 'cloudflare-ai-gateway') {
                  setChosen(preset);
                  return;
                }
                void (async () => {
                  await auth.addProvider(preset);
                  onClose();
                })();
              }}
            >
              <ProviderMark provider={preset} />
              {/* The whole row is the press; a long provider name can wrap beside its hint. */}
              <span className="flex min-w-0 flex-1 items-baseline gap-(--layout-md)">
                <Text variant="label" className="min-w-0 flex-1 [overflow-wrap:anywhere]" title={preset.label}>
                  {preset.label}
                </Text>
                <Text variant="setting-value" className="shrink-0">
                  {adding ? 'Adding…' : presetHint(preset)}
                </Text>
              </span>
            </Item>
          );
        })}
      </div>
    </ProviderFields>
  );
}

function ProviderFields({ children }: { children: ReactNode }) {
  return <div className="settings-expanded pl-(--layout-indent)">{children}</div>;
}

function validEndpoint(chosen: ProviderPreset, url: string, id: string, models: string[], auth: ProviderAuth) {
  if (chosen.is_local) return true;
  if (!/^https?:\/\/[^\s]+$/.test(url.trim())) return false;
  if (chosen.id === 'cloudflare-ai-gateway') {
    return /^https:\/\/gateway\.ai\.cloudflare\.com\/v1\/[\w-]+\/[\w-]+\/compat\/?$/.test(url.trim());
  }
  const taken = [...(auth.presets ?? []), ...(auth.providers ?? [])];
  return /^[a-z][a-z0-9-]{0,63}$/.test(id) && models.length > 0 && !taken.some(row => row.id === id);
}

/** An API format that a provider without a preset can have. */
type ApiStyle = NonNullable<ProviderAdd['api_style']>;

function ProviderEndpoint({auth, chosen, onBack, onClose}: {
  auth: ProviderAuth;
  chosen: ProviderPreset;
  onBack: () => void;
  onClose: () => void;
}) {
  const [baseUrl, setBaseUrl] = useState('');

  const [id, setId] = useState('');
  const [models, setModels] = useState('');
  const [style, setStyle] = useState<ApiStyle>('openai-compatible-chat');
  const { pending } = auth;

  const custom = chosen.id === '';
  const cloudflare = chosen.id === 'cloudflare-ai-gateway';
  const modelIds = [...new Set(models.split(/[,\s]+/).filter(Boolean))];
  const busy = pending === `add:${custom ? id : chosen.id}`;
  const invalid = !validEndpoint(chosen, baseUrl, id, modelIds, auth);

  return (
    <ProviderFields>
      <div className="space-y-(--layout-md) pl-(--layout-gutter) pr-(--layout-md) pb-(--layout-md)">
        <div className="space-y-(--layout-sm)">
          {custom && <>
            <FormLabel label="Provider ID">
              <Input inputClassName={providerField} placeholder="my-provider" value={id} autoCapitalize="off" onChange={event => setId(event.target.value)} />
            </FormLabel>
            <FormLabel label="API format">
              <Select className={`${providerField} enabled:hover:bg-ink aria-expanded:border-accent-ink`} aria-label="API format" value={style} onValueChange={(value) => setStyle(value as ApiStyle)} options={[
                {value: 'openai-compatible-chat', label: 'OpenAI Chat Completions'},
                {value: 'openai-compatible-responses', label: 'OpenAI Responses'},
                {value: 'anthropic', label: 'Anthropic Messages'},
              ]} />
            </FormLabel>
            <FormLabel label="Model IDs, separated by commas">
              <Input inputClassName={providerField} placeholder="org/model, another-model" value={models} autoCapitalize="off" onChange={event => setModels(event.target.value)} />
            </FormLabel>
          </>}
          <FormLabel label={custom ? 'Base URL' : cloudflare ? 'Cloudflare gateway URL' : `Where ${chosen.label} listens on that machine`}>
            <Input
              inputClassName={providerField}
              id="add-provider-base-url"
              value={baseUrl}
              inputMode="url"
              autoCapitalize="off"
              autoCorrect="off"
              spellCheck={false}
              placeholder={chosen.base_url}
              onChange={(event) => setBaseUrl(event.target.value)}
            />
          </FormLabel>
          <Text as="p" variant="description" className="break-words">
            {custom ? 'Use a unique lowercase ID with letters, digits and hyphens. Include the API prefix, such as /v1. Connect with your API key after adding.'
              : cloudflare ? 'Replace {account} and {gateway} with your IDs. Use a gateway with unified billing.'
              : `Leave it blank for ${chosen.base_url}. The gateway resolves this address.`}
          </Text>
        </div>
        <div className="flex flex-wrap items-center justify-end gap-(--layout-gap)">
          <Button variant="outline" size="sm" disabled={busy} onClick={onBack}>
            Back
          </Button>
          <Button
            size="sm"
            disabled={busy || invalid}
            onClick={() => {
              void (async () => {
                if (custom) {
                  const config = { api_style: style, models: modelIds };
                  await auth.addProvider({ id, label: id, auth_kind: chosen.auth_kind }, baseUrl.trim(), config);
                } else {
                  await auth.addProvider(chosen, baseUrl.trim() || undefined);
                }
                setBaseUrl('');
                onClose();
              })();
            }}
          >
            {busy ? 'Adding…' : `Add ${chosen.label}`}
          </Button>
        </div>
      </div>
    </ProviderFields>
  );
}
