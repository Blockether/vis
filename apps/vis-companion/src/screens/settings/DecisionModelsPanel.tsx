import { useEffect, useId, useRef, useState } from 'react';

import { Alert } from '@/components/ui/alert';
import { Button } from '@/components/ui/button';
import { CollapsibleContent } from '@/components/ui/collapsible';
import { Text } from '@/components/ui/text';
import type { GatewayClient } from '../../lib/gateway';
import type { DecisionModel } from '../../lib/types';
import { SettingsPanel } from './SettingsLayout';
import { SettingsChoiceDisclosure, SettingsItemList } from './SettingsSection';

const RESIDENCY_POLL_MS = 5_000;

export function matchesEngineModel(model: string, search: string) {
  const words = (value: string) => value.toLowerCase().replace(/[-_]+/g, ' ').trim();
  const needle = words(search);
  return !search || (Boolean(needle) && words(model).includes(needle));
}

function residencyLabel(model: DecisionModel) {
  if (model.residency === 'ready') return 'Loaded';
  if (model.residency === 'loading') return 'Loading…';
  return model.installed ? 'Installed · not loaded' : 'Not installed';
}

type ModelActivity = { kind: 'load' | 'test' } | { error: string } | { choice: string };

export function DecisionModelsPanel({ client, search }: {
  client: Pick<GatewayClient, 'decisionModels' | 'loadDecisionModel' | 'testDecisionModel'>;
  search: string;
}) {
  const [models, setModels] = useState<DecisionModel[] | null>(null);
  const [catalogError, setCatalogError] = useState<string | null>(null);
  const [refresh, setRefresh] = useState(0);
  const [activity, setActivity] = useState<Record<string, ModelActivity>>({});
  const modelWrite = useRef(0);
  const listId = useId();
  const [openModels, setOpenModels] = useState<Set<string>>(() => new Set());

  function toggleModel(modelRef: string) {
    setOpenModels((current) => {
      const next = new Set(current);
      if (next.has(modelRef)) next.delete(modelRef);
      else next.add(modelRef);
      return next;
    });
  }

  useEffect(() => {
    const controller = new AbortController();
    let timer: number | undefined;
    async function read() {
      const version = modelWrite.current;
      try {
        const answer = await client.decisionModels(controller.signal);
        if (controller.signal.aborted) return;
        if (!Array.isArray(answer?.models)) throw new Error('Invalid decision model catalog.');
        // A list request started before a load finished must not overwrite its result.
        if (modelWrite.current === version) setModels(answer.models);
        setCatalogError(null);
        timer = window.setTimeout(() => void read(), RESIDENCY_POLL_MS);
      } catch (cause) {
        if (!controller.signal.aborted) setCatalogError((cause as Error).message);
      }
    }
    void read();
    return () => { controller.abort(); window.clearTimeout(timer); };
  }, [client, refresh]);

  function updateActivity(ref: string, status: ModelActivity | null) {
    setActivity((current) => {
      if (status) return { ...current, [ref]: status };
      const next = { ...current };
      delete next[ref];
      return next;
    });
  }

  async function load(modelRef: string) {
    updateActivity(modelRef, { kind: 'load' });
    try {
      const row = await client.loadDecisionModel(modelRef);
      modelWrite.current += 1;
      setModels((current) => current?.map((model) => model.model_ref === modelRef ? row : model) ?? [row]);
      updateActivity(modelRef, null);
    } catch (cause) {
      updateActivity(modelRef, { error: (cause as Error).message });
    }
  }

  async function test(modelRef: string) {
    updateActivity(modelRef, { kind: 'test' });
    try {
      const answer = await client.testDecisionModel(modelRef);
      const intent = answer.answers.intent;
      if (!intent || typeof intent !== 'object' || !('choice' in intent) || typeof intent.choice !== 'string') {
        throw new Error('System One did not return an intent choice.');
      }
      updateActivity(modelRef, { choice: intent.choice });
    } catch (cause) {
      updateActivity(modelRef, { error: (cause as Error).message });
    }
  }

  const matches = models?.filter((model) => matchesEngineModel(model.model_ref, search));
  if (search && matches?.length === 0 && !catalogError) return null;

  return (
    <SettingsPanel title="Decision models" isFoldable>
      <SettingsItemList>
        {catalogError ? (
          <div className="space-y-2 px-3 py-2 sm:px-4">
            <Alert variant="destructive" role="alert">{catalogError}</Alert>
            <Button size="panel" variant="outline" onClick={() => {
              setCatalogError(null);
              setRefresh((current) => current + 1);
            }}>Retry</Button>
          </div>
        ) : !models ? (
          <Text as="p" role="status" variant="description" className="px-3 py-2 sm:px-4">Checking decision models…</Text>
        ) : matches?.length === 0 ? (
          <Text as="p" variant="description" className="px-3 py-2 sm:px-4">No decision models on this machine.</Text>
        ) : null}
        {matches?.map((model) => {
          const stage = activity[model.model_ref];
          const kind = stage && 'kind' in stage ? stage.kind : null;
          const busy = Boolean(kind) || model.residency === 'loading';
          const loadLabel = model.installed ? 'Load' : 'Download and load';
          const isOpen = openModels.has(model.model_ref);
          const detailId = `${listId}-${model.model_ref}`;
          const status = kind === 'load'
            ? (model.installed ? 'Loading…' : 'Downloading and loading…')
            : residencyLabel(model);
          return (
            <div key={model.model_ref} data-decision-model={model.model_ref} className="grid bg-input">
              <SettingsChoiceDisclosure
                title={model.model_ref}
                sub={status}
                isOpen={isOpen}
                controls={detailId}
                onToggle={() => toggleModel(model.model_ref)}
              />
              <CollapsibleContent open={isOpen} id={detailId} className="space-y-2 border-t border-edge-strong px-3 py-3 sm:px-4">
                <div className="flex flex-wrap gap-2">
                  {model.residency !== 'ready' && (
                    <Button aria-label={`${loadLabel} ${model.model_ref}`}
                      aria-busy={kind === 'load'} disabled={busy} onClick={() => void load(model.model_ref)}>
                      {loadLabel}
                    </Button>
                  )}
                  {model.installed && (
                    <Button size="panel" variant="outline" aria-label={`Test ${model.model_ref}`}
                      aria-busy={kind === 'test'} disabled={busy} onClick={() => void test(model.model_ref)}>
                      {kind === 'test' ? 'Testing…' : 'Test'}
                    </Button>
                  )}
                </div>
                {stage && 'error' in stage && <Alert variant="destructive" role="alert">{stage.error}</Alert>}
                {stage && 'choice' in stage && <Text as="p" role="status" variant="description">Test result: {stage.choice}</Text>}
              </CollapsibleContent>
            </div>
          );
        })}
      </SettingsItemList>
    </SettingsPanel>
  );
}
