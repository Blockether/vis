import { createContext } from 'react';
import type { GatewayClient } from './gateway';

export const DraftVoiceContext = createContext<{
  sid: string;
  client: Pick<GatewayClient, 'transcribeVoice'>;
} | null>(null);
