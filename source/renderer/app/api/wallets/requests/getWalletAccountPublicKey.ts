import type { RequestConfig } from '../../common/types';
import { request } from '../../utils/request';

// Read the existing account key, including for wallets without a root private
// key. POST /keys/{index} derives a new account key and requires a passphrase.
export const getWalletAccountPublicKey = (
  config: RequestConfig,
  walletId: string
): Promise<string> =>
  request(
    {
      ...config,
      method: 'GET',
      path: `/v2/wallets/${encodeURIComponent(walletId)}/keys`,
    },
    { format: 'extended' }
  );
