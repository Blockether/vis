import { type AgentStep } from './agent-path';
export type { AgentStep, AgentPath } from './agent-path';

/** One step of the path: the role word, then `·` and the name, like `IMPLEMENT · Fix parser`. */
export function PathStep({ step }: { step: AgentStep }) {
  return (
    <>
      {step.role && <span className={`casing-heading ${step.role.ink}`}>{step.role.text}</span>}
      {step.role && step.label && (
        <>
          {' '}
          <span className="text-dialog-hint">·</span>{' '}
        </>
      )}
      {step.label}
    </>
  );
}
