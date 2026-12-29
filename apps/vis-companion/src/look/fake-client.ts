import type { GatewayClient } from '../lib/gateway';
import type { SessionSubscriptionHub } from '../lib/subscriptions';

/** A gateway that has only the answers of the scene. The types check each answer. */
export function fakeClient(answers: Partial<GatewayClient>): GatewayClient {
  return answers as GatewayClient;
}

/** A hub that has only the subscriptions of the scene. */
export function fakeHub(answers: Partial<SessionSubscriptionHub>): SessionSubscriptionHub {
  return answers as SessionSubscriptionHub;
}
