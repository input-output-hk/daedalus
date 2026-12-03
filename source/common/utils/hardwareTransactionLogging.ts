import type { Logger } from '../types/logging.types';
import { redactLogText } from './logging';

export const hardwareTransactionError = (error: unknown) => {
  const value = error as { name?: unknown; code?: unknown; message?: unknown };
  let message = 'No error message';
  if (typeof value?.message === 'string') message = value.message;
  else if (typeof error === 'string') message = error;
  return {
    errorName: typeof value?.name === 'string' ? value.name : undefined,
    errorCode:
      typeof value?.code === 'string' || typeof value?.code === 'number'
        ? value.code
        : undefined,
    errorMessage: redactLogText(message),
  };
};

export const traceHardwareTransaction = (
  logger: Logger,
  stage: string,
  details: Record<string, unknown>
): void => {
  const message = `[HW-TX] ${stage}`;
  console.info(message, details);
  logger.info(message, details);
};
