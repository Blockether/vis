import { useEffect, useId, useRef, useState } from 'react';

import { Alert } from '@/components/ui/alert';
import { Button } from '@/components/ui/button';
import { CollapsibleContent } from '@/components/ui/collapsible';
import { ItemConfirm } from '@/components/ui/item';
import { Text } from '@/components/ui/text';
import type { GatewayClient } from '../../lib/gateway';
import type { DecisionModel } from '../../lib/types';
import { LicenceNotice } from './LicenceNotice';
import { matchesEngineModel } from './engine-model-search';
import { DecisionIcon } from '../../components/icons';
import { ModelDisclosure, SettingsItemList, SettingsChoiceDisclosure } from './SettingsSection';

const RESIDENCY_POLL_MS = 5_000;

function residencyLabel(model: DecisionModel) {
  if (model.residency === 'ready') return 'Loaded';
  if (model.residency === 'loading') return 'Loading…';
  return model.installed ? 'Installed · not loaded' : 'Not installed';
}

type ModelActivity = { kind: 'load' | 'test' } | { confirmLicense: true } | { error: string } | { choice: string };

export function DecisionModelsPanel({ defaultOpen = false, client, search }: {
  defaultOpen?: boolean;
  client: Pick<GatewayClient, 'decisionModels' | 'loadDecisionModel' | 'testDecisionModel'>;
  search: string;
}) {
  const [models, setModels] = useState<DecisionModel[] | null>(null);
  const [catalogError, setCatalogError] = useState<string | null>(null);
  const [expanded, setExpanded] = useState(defaultOpen);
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
    let cancelled = false;
    async function read() {
      const version = modelWrite.current;
      let answer;
      try {
        answer = await client.decisionModels(controller.signal);
      } catch (cause) {
        if (cancelled) return;
        setCatalogError((cause as Error).message);
        return;
      }
      if (cancelled) return;
      if (!Array.isArray(answer?.models)) {
        setCatalogError('Invalid decision model catalog.');
        return;
      }
      // A list request started before a load finished must not overwrite its result.
      if (modelWrite.current === version) setModels(answer.models);
      setCatalogError(null);
      if (expanded) timer = window.setTimeout(() => void read(), RESIDENCY_POLL_MS);
    }
    void read();
    return () => {
      cancelled = true;
      controller.abort();
      window.clearTimeout(timer);
    };
  }, [client, refresh, expanded]);

  function updateActivity(ref: string, status: ModelActivity | null) {
    setActivity((current) => {
      if (status) return { ...current, [ref]: status };
      const next = { ...current };
      delete next[ref];
      return next;
    });
  }

  async function load(modelRef: string, acceptLicense?: true) {
    updateActivity(modelRef, { kind: 'load' });
    let row: DecisionModel;
    try {
      if (acceptLicense) row = await client.loadDecisionModel(modelRef, true);
      else row = await client.loadDecisionModel(modelRef);
    } catch (cause) {
      updateActivity(modelRef, { error: (cause as Error).message });
      return;
    }
    modelWrite.current += 1;
    setModels((current) => current?.map((model) => model.model_ref === modelRef ? row : model) ?? [row]);
    updateActivity(modelRef, null);
  }

  async function test(modelRef: string) {
    updateActivity(modelRef, { kind: 'test' });
    let intent: unknown;
    try {
      const answer = await client.testDecisionModel(modelRef);
      intent = answer.answers.intent;
    } catch (cause) {
      updateActivity(modelRef, { error: (cause as Error).message });
      return;
    }
    if (!intent || typeof intent !== 'object' || !('choice' in intent) || typeof intent.choice !== 'string') {
      updateActivity(modelRef, { error: 'System One did not return an intent choice.' });
      return;
    }
    updateActivity(modelRef, { choice: intent.choice });
  }

  const matches = models?.filter((model) => matchesEngineModel(model.model_ref, search));

  return (
    <>
      <ModelDisclosure icon={<DecisionIcon className="size-4" />} label="Decision"
        count={matches?.length} failed={Boolean(catalogError)}
        isOpen={expanded} onClick={() => setExpanded(!expanded)} />
      {expanded && (
        <SettingsItemList className="pl-[26px]">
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
            const hasLicense = Boolean(model.license || model.license_url || model.notice);
            const needsConsent = !model.installed && model.model_ref !== 'd3-edge' && hasLicense;
            const isConfirming = needsConsent && stage && 'confirmLicense' in stage;
            const question = `Accept ${model.license ?? 'these terms'} and download ${model.model_ref}?`;
            const isOpen = openModels.has(model.model_ref);
            const detailId = `${listId}-${model.model_ref}`;
            const status = kind === 'load'
              ? (model.installed ? 'Loading…' : 'Downloading and loading…')
              : residencyLabel(model);
            return (
              <div key={model.model_ref} data-decision-model={model.model_ref} className="grid">
                <SettingsChoiceDisclosure
                  title={model.model_ref}
                  sub={status}
                  isOpen={isOpen}
                  controls={detailId}
                  onToggle={() => {
                    if (isOpen && isConfirming) updateActivity(model.model_ref, null);
                    toggleModel(model.model_ref);
                  }}
                />
                <CollapsibleContent open={isOpen} id={detailId} className="space-y-2 px-3 py-3 sm:px-4">
                  {hasLicense && (
                    <LicenceNotice notice={model.notice} licence={model.license} licenceUrl={model.license_url} />
                  )}
                  {model.residency !== 'ready' && isConfirming && (
                    <ItemConfirm
                      question={question}
                      cost={question}
                      keepLabel="Cancel"
                      confirmLabel="Accept and download"
                      confirmOnEnter={false}
                      isBusy={busy}
                      onKeep={() => updateActivity(model.model_ref, null)}
                      onConfirm={() => void load(model.model_ref, true)}
                    />
                  )}
                  <div className="flex flex-wrap gap-2 empty:hidden">
                    {model.residency !== 'ready' && !isConfirming && (
                      <Button aria-label={`${loadLabel} ${model.model_ref}`}
                        aria-busy={kind === 'load'} disabled={busy} onClick={() => {
                          if (needsConsent) updateActivity(model.model_ref, { confirmLicense: true });
                          else void load(model.model_ref);
                        }}>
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
      )}
    </>
  );
}
