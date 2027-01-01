import { useState } from 'react';
import { ThinkingLevelIcon } from '@/components/Icons';
import { Example } from '@/design/Example';
import { iconSize } from '@/lib/ui/classes';
import { LevelSlider } from './LevelSlider';

export const group = 'Controls';

const levels = ['low', 'medium', 'high', 'max'] as const;
const levelHints = new Map<string, string>([['low', 'Fast'], ['medium', 'Balanced'], ['high', 'Thorough'], ['max', 'Hard problems']]);

export default function LevelSliderExample() {
  const [level, setLevel] = useState('medium');
  return (
    <Example component="LevelSlider" summary="Choose a level. Wider tracks also show a hint.">
      <LevelSlider className="w-full max-w-sm" label="Thinking" levels={levels} value={level} onPick={setLevel}
        icon={<ThinkingLevelIcon className={iconSize.row} />} hint={next => levelHints.get(next)} />
    </Example>
  );
}
