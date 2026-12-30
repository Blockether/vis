import { useState } from 'react';
import { ThinkingLevelIcon } from '@/components/Icons/Icons';
import { Example } from '@/design/Example';
import { iconSize } from '@/lib/ui/classes';
import { LevelSlider } from './LevelSlider';

export const group = 'Controls';

const levels = ['low', 'medium', 'high', 'max'] as const;
const levelHints = new Map<string, string>([['low', 'Fast'], ['medium', 'Balanced'], ['high', 'Thorough'], ['max', 'Hard problems']]);
const levelChoices = [
  { id: 'hint', label: 'With icon' },
  { id: 'plain', label: 'Plain' },
  { id: 'fixed', label: 'Fixed' },
];

export default function LevelSliderExample() {
  const [level, setLevel] = useState('medium');
  const [selected, setSelected] = useState(levelChoices[0].id);
  return (
    <Example component="LevelSlider" summary="Choose a level. Wider tracks also show a hint."
      variants={{ choices: levelChoices, selected, onSelect: setSelected }}>
      <div className="w-full min-w-0 max-w-sm">
        {selected === 'fixed' ? <LevelSlider label="Fixed effort" levels={['standard']} value="standard" onPick={() => {}} /> :
          <LevelSlider label={selected === 'hint' ? 'Thinking' : 'Effort'} levels={levels} value={level} onPick={setLevel}
            icon={selected === 'hint' ? <ThinkingLevelIcon className={iconSize.row} /> : undefined}
            hint={selected === 'hint' ? next => levelHints.get(next) : undefined} />}
      </div>
    </Example>
  );
}
