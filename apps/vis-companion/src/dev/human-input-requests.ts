import { type HumanInputField, type HumanInputRequest } from '../lib/human-input';

function field(
  id: string,
  type: HumanInputField['type'],
  label: string,
  extra: Partial<HumanInputField> = {},
): HumanInputField {
  return { id, name: id, type, label, is_required: false, ...extra };
}

/** Place fields in a flex, with a section when they have a shared label. */
function fieldLayout(
  id: string,
  direction: 'row' | 'column',
  children: HumanInputField[],
  heading?: { label: string; description?: string },
): HumanInputField {
  const layout = field(id, 'flex', '', { direction, is_wrapping: true, children });
  return heading ? field(`${id}:section`, 'section', heading.label, { description: heading.description, children: [layout] }) : layout;
}

/**
 * One request per photographed state. The gallery reads the state names off
 * THIS map, so a state can never be declared without a request behind it —
 * that mistake produces two byte-identical PNGs and a reviewer who believes
 * they compared something.
 */
export const HUMAN_INPUT_REQUESTS: Record<string, HumanInputRequest> = {
  approve: {
    id: 'req-approve',
    title: 'Deploy to production?',
    description: 'The migration drops `sessions.legacy_id`. It cannot be undone.',
    source: 'deploy.sh',
    nodes: [
      field('env', 'select', 'Target', {
        is_required: true,
        default: 'staging',
        options: [
          { value: 'staging', label: 'staging' },
          { value: 'production', label: 'production' },
        ],
      }),
      field('confirm', 'checkbox', 'I have read the migration plan', {
        is_required: true,
      }),
      field('note', 'plaintext', 'Note for the changelog', {
        placeholder: 'optional',
        max_length: 72,
      }),
    ],
    submit_label: 'Deploy',
    cancel_label: 'Not now',
    is_cancellable: true,
    created_at: 0,
  },
  markdown: {
    id: 'req-markdown',
    title: 'Run this command?',
    description: '**Environment:** DEV01\n**Service:** glms-plcx-svc\n**Command:** :init-batch-report',
    nodes: [field('confirm', 'checkbox', 'Proceed with this command')],
    submit_label: 'Run',
    cancel_label: 'Cancel',
    is_cancellable: true,
    created_at: 0,
  },
  long: {
    id: 'req-long',
    title: 'Release checklist',
    description:
      'Eight answers before the tag is pushed. The list scrolls; the two buttons that end this pause do not.',
    source: 'release-vis',
    nodes: [
      field('version', 'plaintext', 'Version', {
        is_required: true,
        default: '1.14.0',
      }),
      field('channel', 'select', 'Channel', {
        is_required: true,
        default: 'stable',
        options: [
          { value: 'stable', label: 'stable' },
          { value: 'beta', label: 'beta' },
        ],
      }),
      field('stores', 'select', 'Ship to', {
        is_multiple: true,
        options: [
          { value: 'ios', label: 'TestFlight' },
          { value: 'android', label: 'Google Play' },
          { value: 'clojars', label: 'Clojars' },
        ],
        default: ['ios', 'android'],
      }),
      field('notes', 'multiline', 'Release notes', {
        is_required: true,
        placeholder: 'What changed, in the user’s words',
        default: 'Human input now answers in the app.',
      }),
      field('smoke', 'checkbox', 'Native image booted locally'),
      field('tag', 'checkbox', 'Working tree is clean'),
      field('otp', 'password', 'Store 2FA code', { is_required: true }),
      field('who', 'plaintext', 'On call after the release', {
        default: 'fierycod',
      }),
    ],
    submit_label: 'Cut the release',
    cancel_label: 'Abort',
    is_cancellable: true,
    created_at: 0,
  },
  uncancellable: {
    id: 'req-secret',
    title: 'Unlock the signing keychain',
    description: 'The run cannot continue without it, and it cannot be cancelled from here.',
    source: 'release:ios',
    nodes: [
      field('passphrase', 'password', 'Keychain passphrase', {
        is_required: true,
      }),
    ],
    submit_label: 'Unlock',
    cancel_label: 'Cancel',
    is_cancellable: false,
    created_at: 0,
  },
  rejected: {
    id: 'req-rejected',
    title: 'Deploy to production?',
    description: 'The migration drops `sessions.legacy_id`. It cannot be undone.',
    source: 'deploy.sh',
    nodes: [
      field('env', 'select', 'Target', {
        is_required: true,
        default: 'production',
        options: [
          { value: 'staging', label: 'staging' },
          { value: 'production', label: 'production' },
        ],
      }),
      field('ticket', 'plaintext', 'Change ticket', {
        is_required: true,
        default: 'OPS',
      }),
      field('confirm', 'checkbox', 'I have read the migration plan', {
        is_required: true,
      }),
    ],
    submit_label: 'Deploy',
    cancel_label: 'Not now',
    is_cancellable: true,
    created_at: 0,
  },
  minimal: {
    id: 'req-minimal',
    title: 'What should I name the branch?',
    nodes: [field('branch', 'plaintext', 'Branch', { is_required: true })],
    submit_label: 'Submit',
    cancel_label: 'Cancel',
    is_cancellable: true,
    created_at: 0,
  },
  slider: {
    id: 'req-slider',
    title: 'How much of the error budget may this rollout spend?',
    description: 'The rollout stops on its own once the budget is gone.',
    source: 'rollout.py',
    nodes: [
      field('risk', 'range', 'Error budget', {
        description: 'Percent of the monthly budget this rollout may burn',
        min: 0,
        max: 10,
        step: 0.5,
        default: 2.5,
      }),
      field('halt', 'checkbox', 'Halt on the first regression', { default: true }),
      field('token', 'password', 'Deploy token', { is_required: true }),
    ],
    submit_label: 'Roll out',
    cancel_label: 'Hold',
    is_cancellable: true,
    created_at: 0,
  },
  otp: {
    id: 'req-otp',
    title: 'Confirm the release with your one-time code',
    description: 'The signing key is behind two factors; the code rotates every 30 seconds.',
    source: 'release.sh',
    nodes: [
      field('code', 'otp', 'One-time code', {
        is_required: true,
        description: 'From the authenticator on your phone',
        min_length: 6,
        max_length: 6,
      }),
      field('notify', 'plaintext', 'Notify on failure', {
        placeholder: 'you@example.com',
      }),
    ],
    submit_label: 'Sign',
    cancel_label: 'Cancel',
    is_cancellable: true,
    created_at: 0,
  },
  grouped: {
    id: 'req-grouped',
    title: 'Where should the pool connect?',
    description: 'Fields that belong together sit together.',
    source: 'db-migrate.py',
    nodes: [
      fieldLayout(
        'group:host+port',
        'row',
        [
          field('host', 'plaintext', 'Host', { is_required: true, placeholder: 'db.internal' }),
          field('port', 'plaintext', 'Port', {
            placeholder: '5432',
          }),
        ],
        { label: 'Server', description: 'Where the pool dials out.' },
      ),
      fieldLayout(
        'group:user+pass',
        'row',
        [
          field('user', 'plaintext', 'User', { is_required: true }),
          field('pass', 'password', 'Password', { is_required: true }),
        ],
        { label: 'Sign in' },
      ),
      // A column INSIDE the form and a row inside it: the two directions nest.
      fieldLayout(
        'group:pool',
        'column',
        [
          fieldLayout('group:size+tls', 'row', [
            field('size', 'plaintext', 'Pool size', { placeholder: '8' }),
            field('idle', 'plaintext', 'Idle (s)', { placeholder: '30' }),
          ]),
          field('tls', 'checkbox', 'Require TLS', { default: true }),
        ],
        { label: 'Pool' },
      ),
      field('notes', 'multiline', 'Notes'),
    ],
    submit_label: 'Connect',
    cancel_label: 'Hold',
    is_cancellable: true,
    created_at: 0,
  },
};
