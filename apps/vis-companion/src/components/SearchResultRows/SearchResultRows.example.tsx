import { useState } from 'react';
import { Example, Row } from '@/design/Example';
import { Marked, SearchHeading, SearchResultRow, SearchResultRows, type SearchResult } from './SearchResultRows';

export const group = 'Sessions';

const match = { rank: 1, inTitle: true, inRequest: false, inReply: true, inThinking: false, requestSnippet: null, hits: [] };
const results: SearchResult[] = [
  { key: 'a', sessionId: 'a', title: 'Fix the sticky header', project: 'companion',
    match: { ...match, sessionId: 'a', replySnippet: 'The header is now sticky, and the rows below it do not move when the list scrolls.' } },
  { key: 'b', sessionId: 'b', title: 'Header colors in the dark theme of the design system page', project: 'a-project-with-a-long-name',
    match: { ...match, sessionId: 'b', replySnippet: null } },
  { key: 'c', sessionId: 'c', title: 'Release notes', project: 'gateway',
    match: { ...match, sessionId: 'c', replySnippet: 'Added: the header shows the model of the next turn.' } },
];
const list = 'w-full min-w-0 max-w-md border border-edge bg-panel';

export default function SearchResultRowsExample() {
  const [active, setActive] = useState('a');
  const open = (result: SearchResult) => setActive(result.key);
  return (
    <Example component="SearchResultRows" summary="Found sessions and messages. The words of the query are bold.">
      <Row label="matches">
        <div className={list}>
          <SearchHeading label="Sessions" notes={['3', 'Searching mini…']} />
          <SearchResultRows results={results} needle="header" activeKey={active} onOpen={open} />
        </div>
      </Row>
      <Row label="recent">
        <div className={list}>
          <SearchHeading label="Recent" />
          <SearchResultRows results={results} needle="" activeKey={active} onOpen={open} />
        </div>
      </Row>
      <Row label="messages">
        <div className={list}>
          {(['You', 'Vis', 'Vis thinking'] as const).map((author) => (
            <SearchResultRow key={author} author={author} isActive={active === author} onPress={() => setActive(author)}
              title={<Marked needle="header" snippet text={`A message about the header from ${author}.`} />} />
          ))}
        </div>
      </Row>
    </Example>
  );
}
