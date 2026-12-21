import { ComposerEditor, type ComposerEditorElement } from '../components/ComposerEditor';
import { ComposerResponseControls } from '../components/ComposerResponseControls';
import { LiveVoiceIcon, MicIcon, SendIcon, StopIcon } from '../components/icons';
import { Plus } from 'lucide-react';
import { Button } from '../components/ui/button';
import { useEffect, useRef, useState } from 'react';
import { createRoot } from 'react-dom/client';
import { AgentDock } from '../components/AgentDock';
import { type ArrowMode, TeamArrows, TeamView } from '../components/team-view';
import { type LeaderLane, TurnAgents } from '../components/AgentTeam';
import { getAppearance, watchAppearance, watchThemePref } from '../lib/storage';
import { paintAppearance, paintStoredTheme, paintThemePref } from '../lib/theme';
import type { Subagent } from '../lib/types';
import '../index.css';

paintStoredTheme();
watchThemePref(paintThemePref);
watchAppearance(paintAppearance);
void getAppearance().then(paintAppearance);

const started = Date.now() - 378000;
const noop = () => {};
function PreviewComposer({ live }: { live: boolean }) {
  const ref = useRef<ComposerEditorElement>(null);
  return <div data-composer-card className="relative border border-edge bg-input">
    <div className="flex flex-col gap-(--layout-compact) px-(--layout-control) py-(--layout-compact) sm:gap-(--layout-gap) sm:px-(--layout-md) sm:py-(--layout-sm)">
      <div className="grid min-w-0">
        <ComposerEditor editorRef={ref} marks={[]} disabled={false}
          commands={{openPaste: noop, removePaste: noop, editAttachment: noop, removeAttachment: noop}}
          aria-label="Message Vis" placeholder={live ? 'Message Vis — queues next' : 'Message Vis or type / or @'}
          className="col-start-1 row-start-1 block max-h-[calc(4lh+1rem)] mouse:max-h-[calc(4lh+0.75rem)] min-h-8 w-full cursor-text overflow-y-auto overscroll-y-contain whitespace-pre-wrap break-words border-0 bg-transparent pr-(--layout-xs) pl-0 py-(--layout-sm) type-composer text-dialog-foreground outline-none empty:before:pointer-events-none empty:before:relative empty:before:-top-px mouse:empty:before:-top-[0.5px] empty:before:whitespace-nowrap empty:before:text-dialog-hint empty:before:content-[attr(data-placeholder)] aria-disabled:text-cancelled-foreground mouse:min-h-7 mouse:py-(--layout-compact)"
          onEdit={noop} onCaret={noop} onKeyDown={noop} onPaste={noop} onCopy={noop} onFocus={noop}/>
      </div>
      <div inert className="flex items-center gap-(--layout-lg) text-dialog-hint">
        <Plus className="size-4"/><MicIcon/><LiveVoiceIcon/>
        <div className="min-w-0 flex-1"/>
        <ComposerResponseControls controls={{model: {value:'claude-opus-5-5', title:'Claude Opus 5.5', choose: noop}}}/>
        {live && <Button variant="composer-stop" aria-label="Stop response"><StopIcon className="text-err"/></Button>}
        <Button variant="composer-send" aria-label="Send message" className="text-accent-ink"><SendIcon/></Button>
      </div>
    </div>
  </div>;
}
function exampleAgents(turn: string, live: boolean, issues: boolean) {
  return [
    'Biblioteka `vis-lang-python` przeniesiona do `crates/lang/`.',
    'Dodano `vis-lang-javascript`. Clippy i testy przeszły.',
    live ? 'Uruchamiam `npm test`, potem sprawdzę lint.' : 'Testy i lint przeszły.',
  ].map((text, i): Subagent => {
    const running = live && i === 2;
    const created = started + (i === 2 ? 363000 : 0);
    const duration = [322000, 360000, 57000][i];
    const detail = issues && i === 0 ? 'Kompilacja przerwana. Brakuje zależności quick-xml.' :
      issues && i === 1 ? 'Zadanie anulowane przed uruchomieniem testów.' : text;
    return {
      parent_id: 'leader', leader_id: 'leader', team_id: turn, session_id: turn + i,
      after: i === 2 ? (issues ? ['a1'] : ['a1', 'a2']) : [],
      id: 'a' + (i + 1), role: 'implement', task: detail, title: ['Integracja Pythona', 'Integracja JavaScriptu', 'Weryfikacja zmian'][i], created_at: created,
      iteration_budget: 40, iterations_used: 12, provider: 'p', model: 'm',
      ...(issues && i === 0 ? {status: 'completed', outcome: 'failed', result: detail, worked_ms: duration, finished_at: created + duration} :
        issues && i === 1 ? {status: 'cancelled', worked_ms: duration, finished_at: created + duration} :
        running ? {status: 'running', busy_started_at: created, note: text} :
        {status: 'completed', outcome: 'passed', result: text, worked_ms: duration, finished_at: created + duration}),
    } as Subagent;
  });
}
function exampleLeader(live: boolean, issues: boolean) {
  return { start: started - 317000, waits: [], ...(live ?
    {note: issues ? 'Czekam jeszcze na wynik weryfikacji.' : 'Czekam na wynik testów, żeby zbudować całość.'} :
    {end: started + 420000, note: issues ? 'Weryfikacja zakończona. Integracja pozostała niepełna.' : 'Python i JavaScript zintegrowane. Kompilacja zakończona.'}) };
}

function Example({ live, issues, waiting, five, comparison }: { comparison?: boolean; five: boolean; live: boolean; issues: boolean; waiting: boolean }) {
  const detailed = issues || waiting || five;
  const turn = live ? 'live' : 'done';
  const [selected, select] = useState('');
  const agents = exampleAgents(turn, live, issues);
  const leader: LeaderLane = exampleLeader(live, issues);
  if (waiting && live) {
    leader.note = 'Integruję oba moduły równolegle.';
    for (const [index, agent] of agents.entries()) {
      agent.status = index === 2 ? 'waiting' : 'running';
      agent.created_at = started + index * 12000;
      agent.busy_started_at = index === 2 ? undefined : agent.created_at;
      agent.note = ['Sprawdzam importy w `vis-lang-python`.', 'Podłączam moduł do hosta.'][index];
      agent.task = agent.note ?? 'Weryfikacja zmian';
      delete agent.finished_at;
      delete agent.worked_ms;
      delete agent.outcome;
      delete agent.result;
    }
  }
  if (five) {
    leader.note = live ? 'Pracuję równolegle nad integracjami i dokumentacją.' : 'Obie integracje przeszły testy. Pakiet jest gotowy.';
    const titles = ['Integracja Pythona', 'Integracja JavaScriptu', 'Testy integracyjne', 'Dokumentacja', 'Budowa pakietu'];
    const notes = ['Sprawdzam importy.', 'Podłączam moduł do hosta.', '', 'Aktualizuję przykłady.', ''];
    const starts = [0, 12000, 380000, 24000, 488000];
    const ends = [340000, 380000, 462000, 488000, 530000];
    const dependencies = [[], [], ['a1', 'a2'], [], ['a3', 'a4']];
    agents.splice(0, agents.length, ...titles.map((title, i): Subagent => ({
      ...agents[0], title, task: title, session_id: turn + i, id: 'a' + (i + 1), after: dependencies[i],
      created_at: started + i, resumed_at: live && !notes[i] ? undefined : started + starts[i], finished_at: live ? undefined : started + ends[i],
      status: live ? (dependencies[i].length ? 'waiting' : 'running') : 'completed',
      outcome: live ? undefined : 'passed', result: undefined, note: live ? notes[i] : undefined,
      busy_started_at: live && notes[i] ? started + starts[i] : undefined,
      worked_ms: live ? undefined : ends[i] - starts[i],
    })));
    leader.start = started;
    if (!live) { leader.end = started + 530000; leader.note = ''; }
  }
  const clock = {turn_id: turn, worked_ms: live ? 0 : five ? 530000 : 420000, busy_started_at: live ? started : undefined};
  const props = {agents, leader, onOpen: (sid: string) => select(selected === sid ? '' : sid)};
  return <div className="space-y-(--layout-sm)">
    <h2 className="face-app type-detail emphasis-strong">{detailed ? (live ? 'W trakcie · nad polem wiadomości' : 'Po zakończeniu · w transkrypcie') : live ? 'W trakcie' : 'Zakończony'}</h2>
    {!comparison && detailed && !live && <div className="space-y-(--layout-sm) pt-(--layout-sm)">
      <div className="text-dialog-hint">You</div>
      <p>Zintegruj Pythona i JavaScript, a potem sprawdź zmiany.</p>
      <div className="pt-(--layout-sm) text-dialog-hint">Vis</div>
    </div>}
    {live ? <AgentDock {...props} sid="leader" runningTurnId={turn} clocks={new Map([[turn, clock]])}/> :
      <TurnAgents {...props} clock={clock}/>}
    {selected && <div className="border-l border-edge-strong pl-(--layout-md) face-app type-detail text-dialog-hint">
      {agents.find(agent => agent.session_id === selected)?.task.replaceAll('`', '')}
    </div>}
    {five && !live && <p className="pb-(--layout-md)">Pakiet zawiera obie integracje i zaktualizowaną dokumentację. Testy integracyjne przeszły.</p>}
    {issues && !live && <p className="pb-(--layout-md)">Testy istniejącego kodu przeszły. Kompilację Pythona zatrzymał brak <code>quick-xml</code>, a zadanie JavaScriptu zostało anulowane.</p>}
    {waiting && !live && <p>Obie integracje gotowe. Testy i lint przeszły.</p>}
    {detailed && <PreviewComposer live={live}/>}
  </div>;
}
const options = [
  ['codex', 'Codex', 'Aktywność w rozmowie'],
  ['claude', 'Claude Code', 'Drzewo zadań'],
  ['mix', 'Miks', 'Lider i aktywne zadania'],
  ['progress', 'Postęp', 'Ilu agentów skończyło i nad czym pracuje każdy z nich?'],
  ['focus', 'Priorytety', 'Co jeszcze trwa? Wyniki ukończonych zadań rozwiniesz poniżej.'],
  ['time', 'Oś czasu', 'Które zadania biegły równolegle i jak długo trwały?'],
  ['original', 'Obecny', 'Punkt odniesienia z aplikacji Vis.'],
] as const;
function Preview() {
  const [index, setIndex] = useState(() => options.findIndex(([id]) => id === 'mix'));
  const [arrows, setArrows] = useState<ArrowMode>('horizontal');
  const [scenario, setScenario] = useState('five');
  const issues = scenario === 'issues';
  const [state, setState] = useState(0);
  useEffect(() => {
    document.querySelectorAll<HTMLButtonElement>('section button[aria-expanded=false]').forEach(button => button.click());
    const frame = requestAnimationFrame(() => {
      if (options[index]?.[0] === 'time') document.querySelectorAll<HTMLButtonElement>('button[aria-label=Timeline][aria-pressed=false]').forEach(button => button.click());
    });
    return () => cancelAnimationFrame(frame);
  }, [index, state, scenario]);
  return <main className="h-full overflow-auto face-app type-detail text-white">
    <div className="mx-auto max-w-5xl space-y-(--layout-xl) p-(--layout-lg)">
      <nav className="flex flex-wrap gap-x-(--layout-md) border-b border-edge-strong">
        {['Porównaj', ...options.map(option => option[1])].map((label,i) =>
          <Button variant="plain" nativeClick key={label} aria-pressed={i-1 === index} onClick={() => setIndex(i-1)}
            className={`cursor-pointer py-(--layout-sm) ${i-1 === index ? 'border-b-2 border-current emphasis-strong' : 'text-dialog-hint hover:text-white'}`}>{label}</Button>)}
      </nav>
      <div className="flex flex-wrap gap-(--layout-lg)">
        {['Oba stany','W trakcie','Po zakończeniu'].map((label,i) =>
          <Button variant="plain" nativeClick key={label} aria-pressed={state === i} onClick={() => setState(i)}
            className={state === i ? 'cursor-pointer emphasis-strong text-accent-ink' : 'cursor-pointer text-dialog-hint hover:text-white'}>{label}</Button>)}
      </div>
      <div key={index + '/' + state + '/' + scenario} className={index === -1 ? 'grid gap-(--layout-rail) lg:grid-cols-3' : ''}>
        {options.map(([view,label,hint],i) => (index === -1 ? i < 3 : i === index) &&
          <TeamView.Provider key={view} value={view}>
            <div className={view === 'mix' ? 'mx-auto w-full max-w-3xl min-w-0 space-y-(--layout-xxl)' : 'min-w-0 space-y-(--layout-lg)'}>
              <div className="flex flex-wrap items-baseline gap-x-(--layout-md)">
                <h1 className="emphasis-strong">{label}</h1>
                {view === 'mix' && index !== -1 ? <>
                  <Button variant="plain" nativeClick aria-pressed={scenario === 'five'} className="cursor-pointer text-dialog-hint aria-pressed:text-accent-ink" onClick={() => setScenario('five')}>5 agentów</Button>
                  <Button variant="plain" nativeClick aria-pressed={scenario === 'waiting'} className="cursor-pointer text-dialog-hint aria-pressed:text-accent-ink" onClick={() => setScenario('waiting')}>Dwa zadania → weryfikacja</Button>
                  <Button variant="plain" nativeClick aria-pressed={issues} className="cursor-pointer text-dialog-hint aria-pressed:text-accent-ink" onClick={() => setScenario('issues')}>Błąd i anulowanie</Button>
                  <Button variant="plain" nativeClick aria-pressed={scenario === 'success'} className="cursor-pointer text-dialog-hint aria-pressed:text-accent-ink" onClick={() => setScenario('success')}>Sukces</Button>
                </> : <span className="text-dialog-hint">{hint}</span>}
              </div>
              {view === 'mix' && <div className="flex flex-wrap gap-(--layout-md) text-dialog-hint">
                {([['horizontal', 'Mapa pozioma'], ['vertical', 'Mapa pionowa'], ['inline', 'Skróty'], ['requires', 'Czeka na'], ['flow', 'Odblokowuje'], ['fork', 'Rozgałęzienie']] as const).map(([id, title]) =>
                  <Button key={id} nativeClick variant="plain" aria-pressed={arrows === id}
                    className="cursor-pointer aria-pressed:text-accent-ink aria-pressed:underline" onClick={() => setArrows(id)}>{title}</Button>)}
              </div>}
              <TeamArrows.Provider value={arrows}>
              {state !== 2 && <Example five={view === 'mix' && scenario === 'five'} waiting={view === 'mix' && scenario === 'waiting' && index !== -1} live issues={view === 'mix' && issues && index !== -1}/>}
              {state !== 1 && <Example five={view === 'mix' && scenario === 'five'} waiting={view === 'mix' && scenario === 'waiting' && index !== -1} live={false} issues={view === 'mix' && issues && index !== -1}/>}
              </TeamArrows.Provider>
            </div>
          </TeamView.Provider>)}
      </div>
    </div>
  </main>;
}
const treatments = [
  ['A · Paski', '[&_[data-agent-row]>:first-child]:text-dialog-hint'],
  ['B · Numer agenta', ''],
  ['C · Tytuł', '[&_[data-agent-row]>:first-child]:text-dialog-hint [&_[data-agent-row]:has(.text-ok-ink)>.truncate]:text-ok-ink [&_[data-agent-row]:has(.text-accent-ink)>.truncate]:text-accent-ink [&_[data-agent-row]:has([title=waiting])>.truncate]:text-dialog-hint'],
] as const;

function TeamStyles() {
  const [style, choose] = useState(1);
  const [, treatment] = treatments[style];
  const [heading, setHeading] = useState('type-title');
  useEffect(() => {
    document.querySelectorAll<HTMLButtonElement>('[data-team-line] button[aria-expanded=false]').forEach(button => button.click());
  }, []);
  return <main className="h-full overflow-auto face-app type-trace-copy text-white">
    <div className="mx-auto max-w-3xl space-y-(--layout-lg) p-(--layout-lg)">
      <nav className="flex flex-wrap gap-(--layout-lg) border-b border-edge-strong type-detail">
        {treatments.map(([label], i) => <Button key={label} variant="plain" nativeClick aria-pressed={i === style}
          onClick={() => choose(i)} className={`cursor-pointer py-(--layout-sm) ${i === style ? 'border-b-2 border-current text-white' : 'text-dialog-hint'}`}>{label}</Button>)}
      </nav>
      <div className="flex flex-wrap items-center gap-(--layout-md) type-detail">
        <span className="emphasis-strong">You / Vis</span>
        {([['type-turn-meta', 'Małe'], ['type-trace-copy', 'Jak tekst'], ['type-title', 'Większe']] as const).map(([size, label]) =>
          <Button key={size} variant="plain" nativeClick aria-pressed={heading === size} onClick={() => setHeading(size)}
            className={heading === size ? 'cursor-pointer underline' : 'cursor-pointer text-dialog-hint'}>{label}</Button>)}
      </div>
      <TeamView.Provider value="mix"><TeamArrows.Provider value="horizontal">
        {[true, false].map(live => <div key={String(live)} className={`${treatment} space-y-(--layout-sm) [&_h2]:hidden`}>
          <h3 className="type-detail text-dialog-hint">{live ? 'W trakcie' : 'Po zakończeniu'}</h3>
          <div className="flex items-center justify-between"><span className={`${heading} emphasis-strong text-code-syntax-number`}>You</span><span className="type-turn-meta text-dialog-hint">10:24</span></div>
          <p>Zintegruj Pythona i JavaScript, a potem sprawdź zmiany.</p>
          <div className="flex items-center justify-between"><span className={`${heading} emphasis-strong text-vis-role`}>Vis</span><span className="type-turn-meta text-dialog-hint">10:25</span></div>
          <Example five live={live} issues={false} waiting={false} comparison />
        </div>)}
      </TeamArrows.Provider></TeamView.Provider>
    </div>
  </main>;
}

createRoot(document.getElementById('root')!).render(location.search === '?styles' ? <TeamStyles/> : <Preview/>);
