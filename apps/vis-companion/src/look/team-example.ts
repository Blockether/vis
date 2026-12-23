import type { LeaderLane } from '../components/agent-team';
import type { AgentsAgent } from '../lib/wire.generated';

export const started = Date.now() - 378000;

function exampleAgents(turn: string, live: boolean, issues: boolean) {
  return [
    'Biblioteka `vis-lang-python` przeniesiona do `crates/lang/`.',
    'Dodano `vis-lang-javascript`. Clippy i testy przeszły.',
    live ? 'Uruchamiam `npm test`, potem sprawdzę lint.' : 'Testy i lint przeszły.',
  ].map((text, i): AgentsAgent => {
    const running = live && i === 2;
    const created = started + (i === 2 ? 363000 : 0);
    const duration = [322000, 360000, 57000][i];
    const detail = issues && i === 0 ? 'Kompilacja przerwana. Brakuje zależności quick-xml.' :
      issues && i === 1 ? 'Zadanie anulowane przed uruchomieniem testów.' : text;
    return {
      parent_id: 'leader', leader_id: 'leader', team_id: turn, session_id: turn + i,
      after: i === 2 ? (issues ? ['a1'] : ['a1', 'a2']) : [],
      id: 'a' + (i + 1), role: 'implement', task: detail, title: ['Integracja Pythona', 'Integracja JavaScriptu', 'Weryfikacja zmian'][i], created_at: created,
      iterations_used: 12, provider: 'p', model: 'm',
      ...(issues && i === 0 ? {status: 'completed', outcome: 'failed', result: detail, worked_ms: duration, finished_at: created + duration} :
        issues && i === 1 ? {status: 'cancelled', worked_ms: duration, finished_at: created + duration} :
        running ? {status: 'running', busy_started_at: created, note: text} :
        {status: 'completed', outcome: 'passed', result: text, worked_ms: duration, finished_at: created + duration}),
    } as AgentsAgent;
  });
}

function exampleLeader(live: boolean, issues: boolean): LeaderLane {
  return { start: started - 317000, waits: [], ...(live ?
    {note: issues ? 'Czekam jeszcze na wynik weryfikacji.' : 'Czekam na wynik testów, żeby zbudować całość.'} :
    {end: started + 420000, note: issues ? 'Weryfikacja zakończona. Integracja pozostała niepełna.' : 'Python i JavaScript zintegrowane. Kompilacja zakończona.'}) };
}

/** Two tasks run, and the check waits for both. */
function showWaiting(agents: AgentsAgent[], leader: LeaderLane) {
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

/** A larger team, whose later tasks wait for the earlier ones. */
function showFive(agents: AgentsAgent[], leader: LeaderLane, turn: string, live: boolean) {
  leader.note = live ? 'Pracuję równolegle nad integracjami i dokumentacją.' : 'Obie integracje przeszły testy. Pakiet jest gotowy.';
  const titles = ['Integracja Pythona', 'Integracja JavaScriptu', 'Testy integracyjne', 'Dokumentacja', 'Budowa pakietu'];
  const notes = ['Sprawdzam importy.', 'Podłączam moduł do hosta.', '', 'Aktualizuję przykłady.', ''];
  const starts = [0, 12000, 380000, 24000, 488000];
  const ends = [340000, 380000, 462000, 488000, 530000];
  const dependencies = [[], [], ['a1', 'a2'], [], ['a3', 'a4']];
  agents.splice(0, agents.length, ...titles.map((title, i): AgentsAgent => ({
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

/** The rows and the leader of one preview scenario. */
export function exampleTeam({ live, issues, waiting, five }: { live: boolean; issues: boolean; waiting: boolean; five: boolean }) {
  const turn = live ? 'live' : 'done';
  const agents = exampleAgents(turn, live, issues);
  const leader = exampleLeader(live, issues);
  if (waiting && live) showWaiting(agents, leader);
  if (five) showFive(agents, leader, turn, live);
  return { turn, agents, leader };
}
