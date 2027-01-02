import { useId, useState } from 'react';
import { CollapsibleContent } from '@/components/Collapsible';
import { ChevronIcon, FolderIcon } from '@/components/Icons';
import { Item } from '@/components/Item';
import { Example } from '@/design/Example';
import { ItemPreview } from '@/design/ItemPreview';
import { iconSize } from '@/lib/ui/classes';
import { ItemGroup } from './ItemGroup';

export const group = 'Controls';

const projects = ['Companion', 'Gateway', 'Contract'].map(label => ({ label, value: label }));
const choices = [
  { id: 'multiple', label: 'Checkbox' },
  { id: 'single', label: 'Radio' },
  { id: 'switch', label: 'Switch' },
];

export default function ItemGroupExample() {
  const id = useId();
  const [mode, setMode] = useState(choices[0].id);
  const [open, setOpen] = useState(true);
  const [project, setProject] = useState(projects[0].value);
  const [selected, setSelected] = useState([projects[0].value]);
  return (
    <Example component="ItemGroup" summary={'Use type="multiple" for checkboxes or type="single" for radio buttons. Set control="switch" for independent switches.'}
      variants={{ choices, selected: mode, onSelect: setMode }}>
      <ItemPreview>{settings => (
        <ItemGroup>
          <Item leading={<FolderIcon open={open} />} trailing={<ChevronIcon open={open} className={iconSize.row} />}
            aria-expanded={open} aria-controls={open ? id : undefined} onClick={() => setOpen(!open)}>
            <span className="emphasis-strong">Project</span>
            <span className="ml-auto truncate text-dialog-hint">{mode === 'single' ? project : selected.length + ' selected'}</span>
          </Item>
          <CollapsibleContent id={id} open={open}>
            {mode === 'single' ? (
              <ItemGroup {...settings} aria-label="Project" type="single" options={projects} value={project} onValueChange={setProject} />
            ) : (
              <ItemGroup {...settings} aria-label="Project" type="multiple" options={projects}
                control={mode === 'switch' ? 'switch' : 'checkbox'} value={selected} onValueChange={setSelected} />
            )}
          </CollapsibleContent>
        </ItemGroup>
      )}</ItemPreview>
    </Example>
  );
}
