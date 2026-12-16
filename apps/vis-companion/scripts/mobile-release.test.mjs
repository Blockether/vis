import { readFileSync } from 'node:fs';
import { expect, it } from 'vitest';

it('ships both mobile builds after tag promotion, never on a dry run', () => {
  const workflow = readFileSync(
    new URL('../../../.github/workflows/release.yml', import.meta.url),
    'utf8',
  );
  const job = workflow.split(/^  [\w-]+:\s*$/m).find((part) =>
    part.includes('uses: ./.github/workflows/mobile-release.yml'),
  );
  expect(job).toBeDefined();
  expect(job).toContain('needs: promote');
  expect(job).toContain("!cancelled() && needs.promote.result == 'success'");
  expect(job).toContain("github.event_name == 'push'");
  expect(job).toContain('contents: write');
  expect(job).toContain('secrets: inherit');
  expect(job).toContain('require_complete: true');
});
