import gatewayAnswers from '../../../../packages/vis-contract/resources/vis-contract/fixtures/gateway-answers.json';
import { attachmentLimits, type AttachmentLimits } from './attachments';

const gatewayFixture = gatewayAnswers.answers['GET /v1/capabilities'];
export const attachmentFeature = gatewayFixture.features.attachments;
export const attachmentCapabilities = {
  ...gatewayFixture,
  features: {
    ...gatewayFixture.features,
    voice: { ...gatewayFixture.features.voice, enabled: false },
  },
};

export function testAttachmentLimits(overrides: Partial<AttachmentLimits> = {}): AttachmentLimits {
  const advertised = attachmentLimits(attachmentFeature);
  if (!advertised) throw new Error('The gateway fixture must advertise attachment limits');
  return { ...advertised, ...overrides };
}
