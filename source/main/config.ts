import path from 'path';
import { app, dialog } from 'electron';
import { environment } from './environment';
import {
  checkIsDojo,
  getBuildLabel,
} from '../common/utils/environmentCheckers';
import {
  resolveWatchdogLaunch,
  shouldRelaunchViaWatchdog,
  spawnWatchdog,
} from './utils/directLaunch';
import { parseNetworkMagic } from './utils/chainStorageValidate';
import { DappLaunchPolicy } from './dapp/DappLaunchPolicy';
import {
  parseDojoNetwork,
  parseFaucetUrl,
  parseNewsUrl,
  readDappRuntimeConfig,
} from './utils/config';

const {
  isTest,
  isProduction,
  isBlankScreenFixActive,
  current,
  build,
  network,
  version,
} = environment;

// Make sure Daedalus is started with required configuration (injected by watchdog)
const isStartedByLauncher = !!process.env.DAEDALUS_CLUSTER;
const isWindows = process.platform === 'win32';

// A packaged build started directly (for example from a Windows install
// directory after the shortcut was deleted) hands over to the watchdog instead
// of showing an error. An already running instance takes precedence: it is
// focused through the single-instance lock and nothing is spawned.
const relaunchViaWatchdog = (): boolean => {
  try {
    if (!app.requestSingleInstanceLock()) {
      app.quit();
      return true;
    }
    const launch = resolveWatchdogLaunch({
      platform: process.platform,
      startPaths: [process.execPath, app.getAppPath()],
    });
    if (!launch) {
      app.releaseSingleInstanceLock();
      return false;
    }
    // Free the lock so that the Electron started by the watchdog can take it
    app.releaseSingleInstanceLock();
    if (!spawnWatchdog(launch)) return false;
    app.exit(0);
    return true;
  } catch (e) {
    return false;
  }
};

const isHandedOver =
  !isStartedByLauncher &&
  shouldRelaunchViaWatchdog({ isProduction, env: process.env }) &&
  relaunchViaWatchdog();

if (!isStartedByLauncher && !isHandedOver) {
  const dialogTitle = 'Daedalus improperly started!';
  let dialogMessage;

  if (isProduction) {
    dialogMessage = isWindows
      ? 'Daedalus could not be started this way. Please start Daedalus using the icon in the Windows start menu or the Daedalus icon on your desktop. If the shortcuts are missing, reinstall Daedalus to recreate them.'
      : 'Daedalus was launched without needed configuration. Please start Daedalus using the shortcut provided by the installer, or reinstall Daedalus to recreate it.';
  } else {
    dialogMessage =
      'Daedalus should be started using nix-shell. Find more details here: https://github.com/input-output-hk/daedalus/blob/develop/README.md';
  }

  try {
    // app may not be available at this moment so we need to use try-catch
    dialog.showErrorBox(dialogTitle, dialogMessage);
    app.exit(1);
  } catch (e) {
    throw new Error(`${dialogTitle}\n\n${dialogMessage}\n`);
  }
}

type WindowOptionsType = {
  show: boolean;
  width: number;
  height: number;
  webPreferences: {
    nodeIntegration: boolean;
    webviewTag: boolean;
    enableRemoteModule: boolean;
    preload: string;
  };
  icon?: string;
};
export const DEFAULT_WINDOW_WIDTH = 1150;
export const DEFAULT_WINDOW_HEIGHT = 870;
export const MIN_WINDOW_CONTENT_WIDTH = 905;
export const MIN_WINDOW_CONTENT_HEIGHT = 564;
export const windowOptions: WindowOptionsType = {
  show: false,
  width: DEFAULT_WINDOW_WIDTH,
  height: DEFAULT_WINDOW_HEIGHT,
  webPreferences: {
    nodeIntegration: isTest,
    webviewTag: false,
    enableRemoteModule: isTest,
    preload: path.join(__dirname, './preload.js'),
    // @ts-ignore ts-migrate(2322) FIXME: Type '{ nodeIntegration: boolean; webviewTag: fals... Remove this comment to see the full error message
    additionalArguments: isBlankScreenFixActive ? ['--safe-mode'] : [],
  },
  useContentSize: true,
};
export const cluster = process.env.DAEDALUS_CLUSTER ?? '';
export const stateDir = process.env.DAEDALUS_STATE_DIR ?? '';
// The cluster's network magic, read by the watchdog from the node's genesis
export const networkMagic = parseNetworkMagic(
  process.env.DAEDALUS_NETWORK_MAGIC
);
export const logsPrefix = process.env.DAEDALUS_LOGS_DIR ?? '';
export const legacyStateDir = process.env.DAEDALUS_LEGACY_STATE_DIR ?? '';
export const isFlight = process.env.DAEDALUS_IS_FLIGHT === 'true';
// Set by the Dojo entry alone; an absent variable means a build that is not Dojo.
export const isDojo = checkIsDojo(process.env.DAEDALUS_IS_DOJO);
// The network a Dojo build runs, from its entry.
export const dojoNetwork = isDojo
  ? parseDojoNetwork(
      process.env.DAEDALUS_DOJO_NETWORK_NAME,
      process.env.DAEDALUS_DOJO_NETWORK_MAGIC,
      process.env.DAEDALUS_DOJO_RESPIN
    )
  : undefined;
export const smashUrl = process.env.DAEDALUS_SMASH_URL;
// The network's faucet, from its entry; only an https URL is offered.
export const faucetUrl = parseFaucetUrl(process.env.DAEDALUS_FAUCET_URL);
// The newsfeed and its hash, when the network's entry names a host for them.
export const newsUrl = parseNewsUrl(process.env.DAEDALUS_NEWS_URL);
export const newsHashUrl = parseNewsUrl(process.env.DAEDALUS_NEWS_HASH_URL);
export const updateMode = (process.env.DAEDALUS_UPDATE_MODE ??
  'system-package-disabled') as 'installer-managed' | 'system-package-disabled';
export const updateRunnerBin = process.env.DAEDALUS_UPDATE_RUNNER ?? '';
export const dappRuntimeConfig = readDappRuntimeConfig(
  process.env.DAEDALUS_CONFIG_FILE
);
export const dappLaunchPolicy = new DappLaunchPolicy(
  dappRuntimeConfig.dappBrowserPolicy
);
export const appLogsFolderPath = logsPrefix;
export const pubLogsFolderPath = path.join(appLogsFolderPath, 'pub');
export const stateDirectoryPath = stateDir;
export const buildLabel = getBuildLabel(
  build,
  network,
  current,
  isFlight,
  version
);
// Logging config
export const ALLOWED_LOGS = [
  'Daedalus.json',
  'System-info.json',
  'Daedalus-versions.json',
  'State-snapshot.json',
  'DRep-state-snapshot.json',
  'Wallet-migration-report.json',
  'cardano-wallet.log',
  'node.log',
  'watchdog.log',
];
export const ALLOWED_NODE_LOGS = new RegExp(/^node\.log\.[1-3]$/);
export const ALLOWED_WALLET_LOGS = new RegExp(/^cardano-wallet\.log\.[1-3]$/);
export const ALLOWED_WATCHDOG_LOGS = new RegExp(/^watchdog\.log\.[1-3]$/);
export const ALLOWED_LAUNCHER_LOGS = new RegExp(/(launcher-)(\d{14}$)/);
export const MAX_LAUNCHER_LOGS_ALLOWED = 3;
export const DISK_SPACE_REQUIRED = 4 * 1073741274; // 4 GB | unit: bytes

export const DISK_SPACE_REQUIRED_MARGIN_PERCENTAGE = 10; // 10% of the available disk space

export const DISK_SPACE_CHECK_DONT_BOTHER_ME_INTERVAL = Number.MAX_SAFE_INTEGER; // Maximum interval

export const DISK_SPACE_CHECK_LONG_INTERVAL = 10 * 60 * 1000; // 10 minutes | unit: milliseconds

export const DISK_SPACE_CHECK_MEDIUM_INTERVAL = 60 * 1000; // 1 minute | unit: milliseconds

export const DISK_SPACE_CHECK_SHORT_INTERVAL = isTest ? 2000 : 10 * 1000; // 10 seconds | unit: milliseconds

export const DISK_SPACE_RECOMMENDED_PERCENTAGE = 15; // 15% of the total disk space

export const DISK_SPACE_CHECK_TIMEOUT = 9 * 1000; // Timeout for checking disks pace

// Used if token metadata server URL is not defined in launcher config
export const FALLBACK_TOKEN_METADATA_SERVER_URL =
  'https://metadata.world.dev.cardano.org';
// Nominal threshold is 8 GB but some 8 GB machines report ~7.75 GB, so use 7 GB.
export const MINIMUM_AMOUNT_OF_RAM_FOR_RTS_FLAGS = 7 * 1024 * 1024 * 1024;

// Used by mock-token-metadata-server
// “localhost” breaks under new electron, which prefers ::1 (IPv6)
export const MOCK_TOKEN_METADATA_SERVER_URL = 'http://127.0.0.1';
export const MOCK_TOKEN_METADATA_SERVER_PORT =
  process.env.MOCK_TOKEN_METADATA_SERVER_PORT || 0;
export const RTS_FLAGS = ['-c'];
