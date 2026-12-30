import { useState } from 'react';
import { Example, Row } from '@/design/Example';
import type { VisualControls, VisualEdit, VisualField } from '@/lib/visualization-settings';
import { VisualizationControls } from './VisualizationControls';

export const group = 'Canvas';

function startView(): VisualControls {
  const color = getComputedStyle(document.documentElement).getPropertyValue('--palette-link-fg').trim();
  return { active: 0, variants: ['Compact list', 'Table', 'Cards with pictures'], groups: [
    { id: 0, label: 'Rows', fields: [
      { id: 0, label: 'Show finished', type: 'toggle', value: true },
      { id: 1, label: 'Text size', type: 'range', value: 16, min: 12, max: 24, step: 1, unit: 'px' },
    ] },
    { id: 1, label: 'Look', fields: [
      { id: 0, label: 'Accent', type: 'color', value: color },
      { id: 1, label: 'Density', type: 'select', value: 'normal', options: [{ label: 'Normal', value: 'normal' }, { label: 'Tight', value: 'tight' }] },
    ] },
  ] };
}

function withValue(field: VisualField, value: VisualField['value']): VisualField {
  switch (field.type) {
    case 'toggle': return typeof value === 'boolean' ? { ...field, value } : field;
    case 'range': return typeof value === 'number' ? { ...field, value } : field;
    default: return typeof value === 'string' ? { ...field, value } : field;
  }
}

function change(view: VisualControls, edit: VisualEdit): VisualControls {
  if ('variant' in edit) return { ...view, active: edit.variant };
  return { ...view, groups: view.groups.map(group => {
    if (group.id !== edit.group) return group;
    if ('reset' in edit) return startView().groups[group.id];
    return { ...group, fields: group.fields.map(field => field.id === edit.field ? withValue(field, edit.value) : field) };
  }) };
}

const pick = { variant: 0, label: 'Title', path: 'section > h3', comment: 'Shorter' };

function Bar({ start, isPicking = false }: { start: VisualControls; isPicking?: boolean }) {
  const [view, setView] = useState(start);
  const [picking, setPicking] = useState(isPicking);
  const [isFull, setFull] = useState(false);
  const [status, setStatus] = useState('');
  return <>
    <div className="w-full">
      <VisualizationControls view={view} edit={edit => setView(held => change(held, edit))} prepare={() => setStatus('Added to the prompt')}
        expand={isFull ? undefined : () => setFull(true)} collapse={isFull ? () => setFull(false) : undefined}
        picking={picking} picks={picking ? [pick] : []} togglePicking={() => setPicking(!picking)} />
    </div>
    {status && <span role="status" className="type-ui text-dialog-hint">{status}</span>}
  </>;
}

export default function VisualizationControlsExample() {
  const [start] = useState(startView);
  return (
    <Example component="VisualizationControls" summary="The bar under a visualization: variants, settings, selection and full screen.">
      <Row label="settings"><Bar start={start} /></Row>
      <Row label="one group"><Bar start={{ ...start, groups: start.groups.slice(0, 1) }} /></Row>
      <Row label="selecting"><Bar start={{ ...start, groups: [] }} isPicking /></Row>
      <Row label="one variant"><Bar start={{ variants: [], active: 0, groups: [] }} /></Row>
    </Example>
  );
}
