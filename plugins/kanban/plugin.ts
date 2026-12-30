import { definePlugin } from '../sdk/plugin.ts';
import { manifest, isAction, isBoard, isInvocation, isRequest } from './contract.ts';
import { initial, reduce } from './server.ts';
import { worker } from './worker.ts';

export const plugin = definePlugin({ manifest, initial, reduce, worker, isState: isBoard, isAction, isRequest, isInvocation });
export default plugin;
