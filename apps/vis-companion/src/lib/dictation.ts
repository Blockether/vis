import { createContext, useContext, type Dispatch, type SetStateAction } from 'react';
import type { GatewayClient } from './gateway';
import type { SessionSubscriptionHub } from './subscriptions';

export type Dictation = {
  client: GatewayClient;
  subscriptions: SessionSubscriptionHub;
  sid: string;
  title: string;
  phase: 'Starting audio' | 'Recording audio' | 'Review recording' | 'Starting dictation' | 'Dictating' | 'Transcribing';
  finish: () => void;
};

export const DictationContext = createContext<Dictation | null>(null);
export const ReportDictation = createContext<Dispatch<SetStateAction<Dictation | null>> | null>(null);
export const useDictation = () => useContext(DictationContext);
export const useReportDictation = () => useContext(ReportDictation);
