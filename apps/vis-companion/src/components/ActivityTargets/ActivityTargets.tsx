import { Fragment } from 'react';
import { MARKDOWN_LOOK } from '@/lib/ui/markdown-look';

export function ActivityTargets({ names }: { names: string[] }) {
  return names.map((name, index) => (
    <Fragment key={name}>{index > 0 && ', '}<code className={MARKDOWN_LOOK.code}>{name}</code></Fragment>
  ));
}
