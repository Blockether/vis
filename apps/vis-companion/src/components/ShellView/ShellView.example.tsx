import { Example, Row } from '@/design/Example';
import { ShellView } from './ShellView';

export const group = 'Text';

const frame = 'w-full min-w-0 border border-edge bg-code px-(--layout-md) py-(--layout-sm)';

export default function ShellViewExample() {
  return (
    <Example component="ShellView" summary="A command and what it printed. Errors have their own ink.">
      <Row label="command">
        <div className={frame}>
          <ShellView command={['npm run build', '&& npm test']} output={[
            { stream: 'stdout', text: 'Built 214 modules in 3.1 s' },
            { stream: 'stderr', text: 'Test failed: the total is 41, not 42' },
          ]} omitted_lines={120} />
        </div>
      </Row>
      <Row label="own prompt">
        <div className={frame}>
          <ShellView prompt=">>>" command={['sum(range(10))']} output={[{ stream: 'stdout', text: '45' }]} />
        </div>
      </Row>
      <Row label="last two lines">
        <div className={frame}>
          <ShellView tail={2} outputLabel="Last lines" command={['npm install']} output={[
            { stream: 'stdout', text: 'Read the lock file\nFetched 311 packages\nLinked a very long path that is cut at the end of the row: packages/companion/node_modules' },
          ]} />
        </div>
      </Row>
    </Example>
  );
}
