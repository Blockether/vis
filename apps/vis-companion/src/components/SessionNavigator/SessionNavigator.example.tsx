import { useState } from 'react';
import { Button } from '@/components/Button/Button';
import { ChevronIcon, NewSessionIcon } from '@/components/Icons/Icons';
import { Example, Row } from '@/design/Example';
import {
  HeaderActions, HeaderMeta, HeaderTally, HeaderTitle, MachineGap, MachineProjectsButton, MachineSwitcher, MachineTab,
  NewSessionRow, Pager, ProjectCrumb, ProjectsHeader, ProjectStatusCounts, SearchRow, SectionHeader,
} from './SessionNavigator';

export const group = 'Sessions';

const start = [{ name: 'companion', hasNews: true }, { name: 'gateway', hasNews: false }];
const machines = [{ name: 'tower', unread: 0 }, { name: 'mini', unread: 3 }];
const frame = 'w-full min-w-0 max-w-md border border-edge bg-panel';

export default function SessionNavigatorExample() {
  const [open, setOpen] = useState<readonly string[]>(['companion']);
  const [projects, setProjects] = useState(start);
  const [machine, setMachine] = useState('tower');
  const [title, setTitle] = useState('Work laptop');
  const [page, setPage] = useState(2);
  const [note, setNote] = useState<string | null>(null);
  const [status, setStatus] = useState('No session here.');
  const toggle = (name: string) => setOpen(open.includes(name) ? open.filter((item) => item !== name) : [...open, name]);
  const add = () => setProjects([...projects, { name: `project-${projects.length + 1}`, hasNews: false }]);
  return (
    <Example component="SessionNavigator" summary="The headings and controls around the session list.">
      <Row label="list">
        <div className={frame}>
          <SearchRow onPress={() => setStatus('The search opens.')} />
          <NewSessionRow where="companion" onPress={() => setStatus('A new session opens.')} />
          <ProjectsHeader onFoldAll={(isOpen) => setOpen(isOpen ? projects.map(({ name }) => name) : [])}>
            <MachineProjectsButton machine={machine} onPress={add} />
          </ProjectsHeader>
          {projects.map(({ name, hasNews }) => (
            <div key={name} data-project-root={name}>
              <SectionHeader>
                <ProjectCrumb name={name} hasNews={hasNews} disclosure={{
                  isOpen: open.includes(name), onToggle: () => toggle(name), label: `Sessions of ${name}`,
                }} />
                <HeaderActions align="center">
                  <Button size="icon" variant="ghost" aria-label={`New session in ${name}`} onClick={() => setStatus(`New session in ${name}.`)}>
                    <NewSessionIcon className="size-(--icon-action)" />
                  </Button>
                </HeaderActions>
              </SectionHeader>
              {open.includes(name) && <p className="px-(--layout-gutter) py-(--layout-sm) type-ui text-dialog-hint">{status}</p>}
            </div>
          ))}
          <MachineGap />
          <SectionHeader>
            <HeaderTitle mark={<ChevronIcon />} name={title} onRename={setTitle} renameLabel="Rename this machine" qualifier="127.0.0.1" />
          </SectionHeader>
        </div>
      </Row>
      <Row label="busy, disabled">
        <div className={frame}><NewSessionRow where={null} isBusy onPress={() => {}} /><NewSessionRow where={null} disabled onPress={() => {}} /></div>
      </Row>
      <Row label="machines">
        <MachineSwitcher>
          {machines.map(({ name, unread }) => (
            <MachineTab key={name} isOn={machine === name} unread={unread} onClick={() => setMachine(name)}>{name}</MachineTab>
          ))}
          <MachineTab isOn={false} isDown isNoteError note={note} label="Reconnect to laptop" onClick={() => setNote('Unable to connect')}>laptop</MachineTab>
        </MachineSwitcher>
      </Row>
      <Row label="counts">
        <span className="flex flex-wrap items-center gap-(--layout-gap) type-navigation-section">
          Recent<HeaderMeta><HeaderTally count={12} unit="session" /><ProjectStatusCounts isAfterTotal live={3} awaiting={1} /></HeaderMeta>
        </span>
      </Row>
      <Row label="pages"><Pager page={page} pageCount={12} onPage={setPage} label="example sessions" /></Row>
    </Example>
  );
}
