import TrezorConnect from '@trezor/connect';
import { logger } from '../utils/logging';
import { manifest } from './manifest';

export const initTrezorConnect = async () => {
  try {
    await TrezorConnect.init({
      popup: false, // render your own UI
      // Use Node/libusb directly; the SDK otherwise defaults to Trezor Bridge.
      transports: ['NodeUsbTransport'],
      debug: process.env.DEBUG_TREZOR === 'true',
      manifest,
    });
    logger.info('[TREZOR-CONNECT] Called TrezorConnect.init()');
  } catch (error) {
    logger.info('[TREZOR-CONNECT] Failed to call TrezorConnect.init()');
  }
};

export const reinitTrezorConnect = async (beforeInit?: () => void) => {
  try {
    logger.info('[TREZOR-CONNECT] Called TrezorConnect.dispose()');
    await TrezorConnect.dispose();
  } catch (error) {
    // ignore any TrezorConnect instance disposal errors
    logger.info('[TREZOR-CONNECT] Failed to call TrezorConnect.dispose()');
  }

  // dispose() removes SDK listeners. Restore them before USB discovery starts.
  beforeInit?.();
  return initTrezorConnect();
};
