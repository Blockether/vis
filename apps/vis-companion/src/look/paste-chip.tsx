import { useEffect } from 'react';
import { StepTrace } from '../components/ChatContent';
import { storySteps } from '../dev/story-steps';
const frame = () => new Promise<void>((resolve) => requestAnimationFrame(() => resolve()));

const PASTE = [
  'Problem: desktop app crashes on first launch',
  'Steps: download vis-agent desktop, open it',
  'Expected: gateway installs and starts',
  "Actual: blank window, log says 'port 7890 busy'",
  '',
  'Notes: the packed desktop app must install the Vis gateway and start it on Windows, Linux and macOS alike. Check it on the Windows machine in Azure, then shut that machine down so it stops costing money.',
].join('\n');
const AFTER =
  ' upewnij sie ze nowy vis-agent desktop pieknie koze uruchomic desktop, upewnij sie ze scisgnieta apka desktopowa potrafi tez zainstalowac vis gateway i go uruchomic zarowno na windowsie linuxie jak i macu';
const steps = storySteps([
  {
    position: 1,
    started_at: new Date(2026, 0, 5, 11, 45).getTime(),
    user_input: [
      {
        queued_turn_id: 'q1',
        request: `Zobacz to: ${PASTE}${AFTER}`,
        display_request: ['Zobacz to: ', '````vis-paste', '[Pasted #1: 6 lines, 377B]', PASTE, '````', AFTER].join('\n'),
      },
    ],
  },
]);

/** A paste folded into a chip in its sentence. States: closed, open. */
export function PasteChipScene({ state, ready }: { state: string; ready: () => void }) {
  useEffect(() => {
    void (async () => {
      await frame();
      if (state === 'open') document.querySelector<HTMLElement>('[data-paste] [data-slot="inline-button"]')?.click();
      await frame();
      await frame();
      ready();
    })();
  }, [ready, state]);
  return (
    <div className="mx-auto max-w-3xl p-(--layout-lg)">
      <StepTrace whole steps={steps} />
    </div>
  );
}
