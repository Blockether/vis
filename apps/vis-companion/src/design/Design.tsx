import { Suspense, useEffect, useRef, useState } from 'react';
import { Foundations } from './Foundations';
import { sections, variables } from './groups';

export function Design() {
  const container = useRef<HTMLDivElement>(null);
  const [shown, setShown] = useState(() => new Set([location.hash.slice(1)]));
  useEffect(() => {
    const node = container.current!;
    const observer = new IntersectionObserver(records => {
      const nearby = records.filter(record => record.isIntersecting);
      if (!nearby.length) return;
      const ids = nearby.map(({ target }) => {
        observer.unobserve(target);
        return target.getAttribute('data-design-item')!;
      });
      setShown(previous => new Set([...previous, ...ids]));
    }, { root: node.closest('main'), rootMargin: '600px 0px' });
    for (const slot of node.querySelectorAll('[data-design-item]')) observer.observe(slot);
    return () => observer.disconnect();
  }, []);
  return <div ref={container}>
    <section data-group="Foundations"><Foundations /></section>
    {sections.map(({ name, demos }) => <section key={name} data-group={name}>
      {demos.map(({ id, label, Demo }) => {
        const placeholder = <div id={id} aria-busy="true" className="min-h-64 border-b border-edge py-(--layout-xxl)">
          <h3 className="type-subhead emphasis-heading">{label}</h3>
        </div>;
        return <div key={id} data-design-item={id} data-label={label} data-roles={variables.get(label)?.join(' ')}>
          {shown.has(id) ? <Suspense fallback={placeholder}><Demo /></Suspense> : placeholder}
        </div>;
      })}
    </section>)}
  </div>;
}
