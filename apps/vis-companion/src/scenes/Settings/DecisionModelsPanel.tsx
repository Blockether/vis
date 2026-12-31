import { useEffect, useRef, useState } from 'react';

import { Alert } from '@/components/Alert/Alert';
import { Button } from '@/components/Button/Button';
import { SettingInfo } from '@/components/SettingInfo/SettingInfo';
import { ItemConfirm } from '@/components/Item/Item';
import { Text } from '@/components/Text/Text';
import type { GatewayClient } from '@/lib/gateway';
import type { DecisionModel } from '@/lib/wire.generated';
import { LicenceNotice } from '@/components/LicenceNotice/LicenceNotice';
import { matchesEngineModel } from './engine-model-search';
import { DecisionIcon, DownloadIcon, LoadingIcon, PlayIcon, TestModelIcon } from '@/components/Icons/Icons';
import { SettingsDisclosure } from '@/components/SettingsDisclosure/SettingsDisclosure';
import { modelCount } from './model-count';
import { SettingsItemList } from '@/components/SettingsItemList/SettingsItemList';

const RESIDENCY_POLL_MS = 5_000;

function residencyLabel(model: DecisionModel) {
  if (model.residency === 'ready') return 'Loaded';
  if (model.residency === 'loading') return 'Loading…';
  return model.installed ? 'Installed · not loaded' : null;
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
      <SettingsDisclosure icon={<DecisionIcon className="size-(--icon-row)" />} label="Decision"
        value={modelCount(matches?.length, Boolean(catalogError))}
        isOpen={expanded} onClick={() => setExpanded(!expanded)} />
      {expanded && (
        <SettingsItemList className="settings-expanded pl-(--layout-indent)">
          {catalogError ? (
            <div className="space-y-(--layout-sm) px-(--layout-gutter) py-(--layout-sm)">
              <Alert variant="destructive" role="alert">{catalogError}</Alert>
              <Button size="panel" variant="outline" onClick={() => {
                setCatalogError(null);
                setRefresh((current) => current + 1);
              }}>Retry</Button>
            </div>
          ) : !models ? (
            <Text as="p" role="status" variant="description" className="px-(--layout-gutter) py-(--layout-sm)">Checking decision models…</Text>
          ) : matches?.length === 0 ? (
            <Text as="p" variant="description" className="px-(--layout-gutter) py-(--layout-sm)">No decision models on this machine.</Text>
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
            const status = kind === 'test' ? 'Testing…' : kind === 'load' && !model.installed
              ? 'Downloading…' : kind === 'load' ? 'Loading…' : residencyLabel(model);
            const licence = hasLicense && (
              <LicenceNotice notice={model.notice} licence={model.license} licenceUrl={model.license_url} />
            );
            return (
              <div key={model.model_ref} data-decision-model={model.model_ref} className="px-(--layout-gutter)">
                <div className="flex min-h-(--layout-row) items-center">
                  <Text variant="label" ink={model.installed ? 'default' : 'hint'} className="break-all">
                    {model.model_ref}
                  </Text>
                  {hasLicense && !isConfirming && <SettingInfo label={model.model_ref} hint={licence} />}
                  <Text variant="setting-value" aria-live="polite" className="ml-auto pl-(--layout-sm) text-right">{status}</Text>
                  <div className="flex shrink-0 icon-row">
                    {model.residency !== 'ready' && !isConfirming && (
                      <Button variant="ghost" size="icon"
                        aria-label={`${loadLabel} ${model.model_ref}`} title={loadLabel}
                        aria-busy={kind === 'load'} disabled={busy} onClick={() => {
                          if (needsConsent) updateActivity(model.model_ref, { confirmLicense: true });
                          else void load(model.model_ref);
                        }}>
                        {kind === 'load' || model.residency === 'loading' ? <LoadingIcon className="size-(--icon-action)" />
                          : model.installed ? <PlayIcon className="size-(--icon-action)" /> : <DownloadIcon className="size-(--icon-action)" />}
                      </Button>
                    )}
                    {model.installed && (
                      <Button variant="ghost" size="icon"
                        aria-label={`Test ${model.model_ref}`} title="Test"
                        aria-busy={kind === 'test'} disabled={busy} onClick={() => void test(model.model_ref)}>
                        {kind === 'test' ? <LoadingIcon className="size-(--icon-action)" /> : <TestModelIcon className="size-(--icon-action)" />}
                      </Button>
                    )}
                  </div>
                </div>
                {isConfirming && licence}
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
                {stage && 'error' in stage && <Alert variant="destructive" role="alert">{stage.error}</Alert>}
                {stage && 'choice' in stage && <Text as="p" role="status" variant="description">Test result: {stage.choice}</Text>}
              </div>
            );
          })}
        </SettingsItemList>
      )}
    </>
  );
}
