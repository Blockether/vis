import { keyed } from '@/lib/keyed';
import { FormLabel } from '@/components/FormLabel/FormLabel';
import { useState } from 'react';
import type { AuthFlow } from '@/lib/types';
import type { RouterProvider } from '@/lib/wire.generated';
import { openExternalUrl } from '@/lib/desktop';
import { Alert } from '@/components/Alert/Alert';
import { Button } from '@/components/Button/Button';
import { Input } from '@/components/Input/Input';
import { Text } from '@/components/Text/Text';
import { type ProviderAuth } from '@/lib/provider-auth';
import { providerField } from '@/components/AddProviderPicker/provider-field';

/**
 * For an API-key flow, the ONE instruction line worth painting here: where the
 * key comes from. The daemon tells the terminal everything — the boilerplate
 * ("X requires a static API key.", which this card itself is the answer to) and
 * the shell steps (`export …`, `vis-agent providers auth …`) have no business
 * over a field that already asks for the API key, exactly the call
 * the TUI channel makes with `api-key-hint`. Device and PKCE instructions are
 * genuinely multi-step browser guidance and stay listed whole.
 */
function apiKeyHintLine(instructions: readonly string[] | null | undefined): string | null {
  const lines = (instructions ?? []).map((line) => line.trim()).filter(Boolean);
  return lines.find((line) => line.includes('http')) ?? null;
}

/** One instruction line, with each URL in it as a link that opens outside the app. */
function InstructionLine({ line }: { line: string }) {
  return (
    <Text variant="description" className="break-words">
      {keyed(line.split(/(https?:\/\/\S+)/), (part) => part).map(({ item: part, key }, i) =>
        i % 2 === 1 ? (
          <a
            key={key}
            href={part}
            target="_blank"
            rel="noopener noreferrer"
            className="break-all text-accent-ink underline"
            onClick={(event) => {
              event.preventDefault();
              openExternalUrl(part);
            }}
          >
            {part}
          </a>
        ) : (
          part
        ),
      )}
    </Text>
  );
}

/** Ask whether a sign-in with a known workspace id is the account `label` or a new one. */
function SameAccountPanel({ auth, label }: { auth: ProviderAuth; label: string }) {
  return (
    <div className="space-y-(--layout-md) border border-edge-strong bg-panel-2 p-(--layout-md)">
      <Text as="p" variant="label">
        Is this the same account as {label}?
      </Text>
      <Text as="p" variant="description">
        This sign-in has the same team workspace as {label}. Nothing is saved until you choose.
      </Text>
      <div className="flex flex-col gap-(--layout-gap) sm:flex-row">
        <Button className="flex-1" onClick={() => void auth.answerSameAccount('same')}>
          Same account
        </Button>
        <Button className="flex-1" onClick={() => void auth.answerSameAccount('new')}>
          A new account
        </Button>
        <Button
          variant="cancel"
          className="flex-1"
          onClick={() => void auth.answerSameAccount(null)}
        >
          Cancel
        </Button>
      </div>
    </div>
  );
}

function ProviderFlowPanel({ auth }: { auth: ProviderAuth }) {
  const [manual, setManual] = useState(false);
  const { flow } = auth;
  if (auth.sameAccount) return <SameAccountPanel auth={auth} label={auth.sameAccount.label} />;
  if (!flow) return null;
  const busy = auth.pending === 'auth:complete';
  const showManual = manual || !flow.callback_mode || flow.callback_mode === 'manual';
  // Only an api-key flow gets its daemon guidance pruned to the navigable line;
  // null means "nothing of it belongs here" rather than "no instructions".
  const apiKeyHint = flow.kind === 'api-key' ? apiKeyHintLine(flow.instructions) : null;

  return (
    <div className="space-y-(--layout-md) border border-edge-strong bg-panel-2 p-(--layout-md)">
      <Text as="p" variant="label">
        {flow.kind === 'api-key' || (flow.kind === 'pkce' && showManual)
          ? 'Finish sign-in'
          : 'Waiting for authorization…'}
      </Text>

      {flow.user_code && (
        <p className="select-all break-all border border-field-edge bg-input px-(--layout-md) py-(--layout-sm) text-center face-app type-display emphasis-strong spacing-display text-accent-ink">
          {flow.user_code}
        </p>
      )}

      {apiKeyHint !== null ? (
        <Text as="p" variant="description" className="break-words">
          {apiKeyHint}
        </Text>
      ) : flow.kind !== 'api-key' && flow.instructions?.length ? (
        <ol className="list-inside list-decimal space-y-(--layout-xs)">
          {flow.instructions.map((line) => (
            <li key={line}>
              <InstructionLine line={line} />
            </li>
          ))}
        </ol>
      ) : null}

      <BrowserSignIn {...{ flow, showManual, auth, setManual }} />

      {flow.kind === 'api-key' && (
        <ApiKeyFields {...{ auth, flow }} />
      )}

      <FlowActions {...{ flow, showManual, auth, busy }} />
    </div>
  );
}

/**
 * Everything the gateway has to SAY about one provider, painted inside that
 * provider's own card: its last verdict and the sign-in step it is in the
 * middle of.
 *
 * This is the whole point of scoping a `ProviderMessage`. A banner at the top
 * of the panel announced "Z.ai (Coding Plan): signed out." above a list where
 * that provider already carries its own red dot, and the API-key form for ONE
 * provider sat above EVERY provider's row — so the screen asked for a key
 * without saying whose. It sits outside the collapsible body on purpose: a
 * running sign-in must not be hideable, and a verdict must be readable without
 * expanding anything.
 */
export function ProviderNotice({
  auth,
  provider,
}: {
  auth: ProviderAuth;
  provider: RouterProvider;
}) {
  const err = auth.err?.providerId === provider.id ? auth.err : null;
  const note = auth.note?.providerId === provider.id ? auth.note : null;
  const isFlowing = auth.flow?.provider_id === provider.id;
  if (!err && !note && !isFlowing) return null;

  return (
    <div className="space-y-(--layout-sm) border-t border-edge-strong p-(--layout-md)">
      {err && <Alert variant="destructive">{err.text}</Alert>}
      {note && <Alert variant="success">{note.text}</Alert>}
      {isFlowing && <ProviderFlowPanel key={auth.flow?.flow_id} auth={auth} />}
    </div>
  );
}

function BrowserSignIn({ flow, showManual, auth, setManual }: {
  flow: AuthFlow;
  showManual: boolean;
  auth: ProviderAuth;
  setManual: React.Dispatch<React.SetStateAction<boolean>>;
}) {
  return (
    <>
      {(flow.url || (flow.kind === 'pkce' && !showManual)) && (
        <div className="flex flex-wrap gap-x-(--layout-md) gap-y-(--layout-gap)">
          {flow.url && (
            <Button variant="meta-picker" onClick={auth.openSignInPage}>
              Open sign-in page
            </Button>
          )}
          {flow.kind === 'pkce' && !showManual && (
            <Button variant="meta-picker" onClick={() => setManual(true)}>
              Enter redirect URL
            </Button>
          )}
        </div>
      )}
      {flow.kind === 'pkce' && showManual && (
        <div className="space-y-(--layout-sm)">
          <FormLabel label="Redirect URL">
            <Input
              id="provider-redirect-url"
              value={auth.redirectUrl}
              inputMode="url"
              autoCapitalize="off"
              autoCorrect="off"
              spellCheck={false}
              placeholder="https://…?code=…"
              onChange={(event) => auth.setRedirectUrl(event.target.value)}
            />
          </FormLabel>
        </div>
      )}
    </>
  );
}

function ApiKeyFields({ auth, flow }: {
  auth: ProviderAuth;
  flow: AuthFlow;
}) {
  return (
    <div className="space-y-(--layout-sm)">
      <FormLabel label="API key">
        <Input
          inputClassName={providerField}
          id="provider-api-key"
          type="password"
          value={auth.apiKey}
          autoCapitalize="off"
          autoCorrect="off"
          spellCheck={false}
          placeholder="sk-••••••••••••••••••••••••"
          onChange={(event) => auth.setApiKey(event.target.value)}
        />
      </FormLabel>
      {flow.fields?.map((field) => (
        <div key={field.id} className="space-y-(--layout-sm)">
          <FormLabel label={field.optional ? `${field.label} (optional)` : field.label}>
            <Input
              inputClassName={providerField}
              id={`provider-field-${field.id}`}
              type={field.secret ? 'password' : 'text'}
              value={auth.fieldValues[field.id] ?? ''}
              autoCapitalize="off"
              autoCorrect="off"
              spellCheck={false}
              onChange={(event) => auth.setFieldValue(field.id, event.target.value)}
            />
          </FormLabel>
        </div>
      ))}
      {flow.fields?.length && flow.instructions?.[1] ? (
        <Text as="p" variant="description" className="break-words">
          {flow.instructions[1]}
        </Text>
      ) : null}
    </div>
  );
}

function FlowActions({ flow, showManual, auth, busy }: {
  flow: AuthFlow;
  showManual: boolean;
  auth: ProviderAuth;
  busy: boolean;
}) {
  return (
    <div className="flex flex-wrap items-center justify-end gap-(--layout-gap)">
      <Button variant="cancel" size="sm" onClick={() => void auth.cancelFlow()}>
        Cancel
      </Button>
      {flow.kind === 'pkce' && showManual && (
        <Button
          size="sm"
          disabled={!auth.redirectUrl.trim() || busy}
          onClick={() => void auth.finishPkce()}
        >
          {busy ? 'Finishing…' : 'Finish sign-in'}
        </Button>
      )}
      {flow.kind === 'api-key' && (
        <Button
          size="sm"
          disabled={!auth.apiKey.trim() || busy}
          onClick={() => void auth.finishApiKey()}
        >
          {busy ? 'Saving…' : 'Save key'}
        </Button>
      )}
    </div>
  );
}
