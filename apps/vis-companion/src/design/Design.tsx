import { useLayoutEffect, useRef, useState } from 'react';
import { DesignLayout, type Entry } from './DesignLayout';
import { Foundations } from './Foundations';
import { sections } from './groups';

export function Design({ initial }: { initial: string }) {
  const [entries, setEntries] = useState<Entry[]>([]);
  const [current, setCurrent] = useState('');
  const main = useRef<HTMLElement>(null);

  useLayoutEffect(() => {
    const node = main.current!;
    const items = [...node.querySelectorAll<HTMLElement>('[data-example]')];
    setEntries(items.map(({ id, dataset, parentElement }) => ({
      id, label: dataset.example!, group: parentElement!.dataset.group!,
      keywords: [id, dataset.example, dataset.roles].join(' ').toLowerCase(),
    })));
    const track = () => {
      const start = node.getBoundingClientRect().top + 40;
      const item = items.find(item => item.getBoundingClientRect().bottom > start);
      if (item) setCurrent(item.id);
    };
    node.addEventListener('scroll', track);
    const reveal = () => {
      const item = items.find(item => '#' + item.id === location.hash);
      item?.scrollIntoView();
      track();
    };
    window.addEventListener('hashchange', reveal);
    reveal();
    document.body.dataset.designReady = 'true';
    return () => {
      node.removeEventListener('scroll', track);
      window.removeEventListener('hashchange', reveal);
    };
  }, []);

  return <DesignLayout section="design" title="Vis Design System" logo="/vis-logo.png" initial={initial} navigation="Design navigation"
    sections="Design sections" search="Find a component" entries={entries} current={current} main={main}>
    <section data-group="Foundations"><Foundations /></section>
    {sections.map(({ name, demos }) => <section key={name} data-group={name}>
      {demos.map(({ path, Demo }) => <Demo key={path} />)}
    </section>)}
  </DesignLayout>;
}
