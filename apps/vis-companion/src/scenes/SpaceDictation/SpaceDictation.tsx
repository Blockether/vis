import { useState, useSyncExternalStore } from 'react';
import { clientFor } from '@/lib/gateway';
import { readerAt, ROLE } from '@/lib/identity-transport';
import { DictateButton } from '@/components/DictateButton/DictateButton';
import { LocalSpaceDictation } from '@/components/LocalSpaceDictation/LocalSpaceDictation';

type SpaceDictationProps = {
  disabled: boolean;
  onText: (text: string) => void;
  onBusy: (busy: boolean) => void;
};

function identity() {
  const reader = readerAt(location.origin);
  const role = localStorage.getItem(ROLE);
  return reader && (role === 'owner' || role === 'member') ? `${role}:${reader}` : null;
}

function subscribe(refresh: () => void) {
  window.addEventListener('storage', refresh);
  return () => window.removeEventListener('storage', refresh);
}

export function SpaceDictation(props: SpaceDictationProps) {
  const login = useSyncExternalStore(subscribe, identity, () => null);
  if (!login) return null;
  const onText = (text: string) => {
    if (identity() === login) props.onText(text);
  };
  // Members may dictate only if their browser has a local language pack.
  return login.startsWith('owner:')
    ? <OwnerDictation key={login} {...props} onText={onText} />
    : <LocalSpaceDictation key={login} {...props} onText={onText} />;
}

function OwnerDictation({ disabled, onText, onBusy }: SpaceDictationProps) {
  const [error, setError] = useState('');
  return (
    <>
      <DictateButton
        client={clientFor({ url: location.origin })}
        sid={null}
        disabled={disabled}
        onBusy={busy => {
          if (busy) setError('');
          onBusy(busy);
        }}
        onText={text => {
          const words = text.trim();
          if (words) onText(words);
          else setError('No speech recognised.');
        }}
        onError={setError}
      />
      {!disabled && error && <span role="alert" className="min-w-0 break-words type-detail text-err-ink">{error}</span>}
    </>
  );
}
