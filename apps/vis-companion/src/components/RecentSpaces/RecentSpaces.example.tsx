import { useState } from 'react';
import { Text } from '@/components/Text/Text';
import { Example, Row } from '@/design/Example';
import { RecentSpaces, SpaceShortcut, type SpaceEntry } from './RecentSpaces';

export const group = 'Spaces';

const start: SpaceEntry[] = [
  { id: 'report', name: 'Weekly report', kind: 'Shared', unread: true, activeAt: 30 },
  { id: 'notes', name: 'Notes', kind: 'Private', unread: false, activeAt: 20 },
  { id: 'release', name: 'Release plan for the desktop app and both phone apps', kind: 'Shared', unread: true, activeAt: 10 },
];

export default function RecentSpacesExample() {
  const [spaces, setSpaces] = useState(start);
  const [opened, setOpened] = useState<string>();
  // An opened space is read.
  function open(id: string) {
    setOpened(id);
    setSpaces(spaces.map((space) => space.id === id ? { ...space, unread: false } : space));
  }
  const name = spaces.find((space) => space.id === opened)?.name;
  return (
    <Example component="RecentSpaces" summary="The spaces with the newest activity, and a link from a session to its space.">
      <Row label="list"><div className="w-full min-w-0 max-w-sm"><RecentSpaces spaces={spaces} onOpen={open} /></div></Row>
      <Row label="one space"><div className="w-full min-w-0 max-w-sm"><RecentSpaces spaces={spaces.slice(1, 2)} onOpen={open} /></div></Row>
      <Row label="from a session"><SpaceShortcut space={spaces[0]} onOpen={open} /></Row>
      <Text variant="description" role="status">{name ? `Opened: ${name}` : 'No space is open.'}</Text>
    </Example>
  );
}
