import { useState } from 'react';
import { Select } from '@/components/Select/Select';
import { Toggle } from '@/components/Toggle/Toggle';
import { SCENES } from '@/dev/scenes/registry';

function Screen({ theme, scene }: { theme: string; scene: string }) {
  const { states } = SCENES[scene];
  const [state, setState] = useState(states[0]);
  const [open, setOpen] = useState(false);
  const [narrow, setNarrow] = useState(false);
  const url = '?' + new URLSearchParams({ scene, theme, state });
  return <details id={'screen-' + scene} data-example={scene} data-states={states.join(' ')}
    className="border-b border-edge py-(--layout-sm)" onToggle={event => setOpen(event.currentTarget.open)}>
    <summary className="cursor-pointer py-(--layout-md) type-title emphasis-heading hover:text-accent-ink">
      {scene} <span className="type-control-caption text-dialog-hint">({states.length})</span>
    </summary>
    {open && <>
      <div className="mb-(--layout-md) flex flex-wrap items-center gap-(--layout-md)">
        <div className="w-44 max-w-full">
          <Select aria-label={scene + ' state'} value={state} onValueChange={setState}
            options={states.map(value => ({ value, label: value }))} />
        </div>
        <Toggle pressed={narrow} onPressedChange={setNarrow}>Narrow</Toggle>
        <a className="ml-auto underline" target="_blank" rel="noreferrer" href={url}>Full screen</a>
      </div>
      <iframe title={scene + ' preview'} className="mx-auto h-[70dvh] w-full border border-edge" src={url}
        style={{ maxWidth: narrow ? 390 : undefined }} />
    </>}
  </details>;
}

export function Screens({ theme }: { theme: string }) {
  return <section data-group="Screens">
    <h2 className="mt-(--layout-action) type-head emphasis-heading">Screens</h2>
    <p className="my-(--layout-md) text-dialog-hint">Expand a screen to test its states. Each preview has its own viewport.</p>
    {Object.keys(SCENES).map(scene => <Screen key={scene} scene={scene} theme={theme} />)}
  </section>;
}
