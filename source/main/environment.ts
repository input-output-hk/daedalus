import os from 'os';
import { execFileSync } from 'child_process';
import { get, includes, uniq } from 'lodash';
import packageJson from '../../package.json';
import type { Environment } from '../common/types/environment.types';
import { DEVELOPMENT, OS_NAMES } from '../common/types/environment.types';
import {
  evaluateNetwork,
  checkIsAlonzoPurple,
  checkIsVasilDev,
  checkIsPreprod,
  checkIsPreview,
  checkIsDojo,
  checkIsShelleyQA,
  checkIsDev,
  checkIsTest,
  checkIsProduction,
  checkIsMainnet,
  checkIsStaging,
  checkIsTestnet,
  checkIsDevelopment,
  checkIsMacOS,
  checkIsWindows,
  checkIsLinux,
} from '../common/utils/environmentCheckers';

const version = `${packageJson.version}`;
// Nominal threshold is 8 GB but some 8 GB machines report ~7.75 GB, so use 7 GB.
// TODO figure out better place for it - can't import from config.js as it would be a circular dep
// https://input-output.atlassian.net/browse/DDW-928
export const RECOMMENDED_RAM_IN_BYTES = 7 * 1024 * 1024 * 1024;

/* ==================================================================
=                           Evaluations                             =
================================================================== */
// environment variables
const CURRENT_NODE_ENV = process.env.NODE_ENV || DEVELOPMENT;
const NETWORK = evaluateNetwork(
  process.env.DAEDALUS_NETWORK_NAME || process.env.NETWORK
);
const isDev = checkIsDev(CURRENT_NODE_ENV);
const isTest = checkIsTest(CURRENT_NODE_ENV);
const isProduction = checkIsProduction(CURRENT_NODE_ENV);
const isMainnet = checkIsMainnet(NETWORK);
const isStaging = checkIsStaging(NETWORK);
const isTestnet = checkIsTestnet(NETWORK);
const isAlonzoPurple = checkIsAlonzoPurple(NETWORK);
const isVasilDev = checkIsVasilDev(NETWORK);
const isPreprod = checkIsPreprod(NETWORK);
const isPreview = checkIsPreview(NETWORK);
const isDojo = checkIsDojo(process.env.DAEDALUS_IS_DOJO);
const isShelleyQA = checkIsShelleyQA(NETWORK);
const isDevelopment = checkIsDevelopment(NETWORK);
// A Dojo build reports nothing to the analytics service.
const analyticsFeatureEnabled = !isDojo;
const keepLocalClusterRunning = process.env.KEEP_LOCAL_CLUSTER_RUNNING;
const CARDANO_WALLET_VERSION = process.env.CARDANO_WALLET_VERSION || 'dev';
const CARDANO_NODE_VERSION = process.env.CARDANO_NODE_VERSION || 'dev';
const mainProcessID = get(process, 'ppid', '-');
const rendererProcessID = process.pid;
const PLATFORM = os.platform();
const PLATFORM_VERSION = os.release();
const OS = OS_NAMES[PLATFORM] || PLATFORM;
const cpu = os.cpus();
const ram = os.totalmem();
const hasMetHardwareRequirements = ram >= RECOMMENDED_RAM_IN_BYTES;
const isBlankScreenFixActive = includes(process.argv.slice(1), '--safe-mode');
const BUILD = process.env.BUILD_REV_SHORT || 'dev';
const BUILD_NUMBER = uniq([CARDANO_WALLET_VERSION, BUILD]).join('.');
const INSTALLER_VERSION = uniq([CARDANO_WALLET_VERSION, BUILD]).join('.');
const isMacOS = checkIsMacOS(PLATFORM);
const isWindows = checkIsWindows(PLATFORM);
const isLinux = checkIsLinux(PLATFORM);
// Detect Apple Silicon hardware — true even when running the x86_64 build under Rosetta 2.
// sysctl hw.optional.arm64 returns "1" on ARM hardware, regardless of process architecture.
const isAppleSilicon = (() => {
  if (!isMacOS) return false;
  try {
    return (
      execFileSync('sysctl', ['-n', 'hw.optional.arm64'], {
        encoding: 'utf8',
        timeout: 1000,
      }).trim() === '1'
    );
  } catch {
    return false;
  }
})();

/* ==================================================================
=                       Compose environment                         =
================================================================== */
// @ts-ignore ts-migrate(2322) FIXME: Type '{ network: string; apiVersion: string; nodeV... Remove this comment to see the full error message
export const environment: Environment = Object.assign(
  {},
  {
    network: NETWORK,
    apiVersion: CARDANO_WALLET_VERSION,
    nodeVersion: CARDANO_NODE_VERSION,
    current: CURRENT_NODE_ENV,
    isDev,
    isTest,
    isProduction,
    isMainnet,
    isStaging,
    isTestnet,
    isAlonzoPurple,
    isVasilDev,
    isPreprod,
    isPreview,
    isDojo,
    isShelleyQA,
    isDevelopment,
    build: BUILD,
    buildNumber: BUILD_NUMBER,
    platform: PLATFORM,
    platformVersion: PLATFORM_VERSION,
    mainProcessID,
    rendererProcessID,
    os: OS,
    cpu,
    ram,
    installerVersion: INSTALLER_VERSION,
    version,
    isWindows,
    isMacOS,
    isLinux,
    isAppleSilicon,
    isBlankScreenFixActive,
    keepLocalClusterRunning,
    hasMetHardwareRequirements,
    analyticsFeatureEnabled,
    catalystApiUrlOverride: process.env.CATALYST_API_URL_OVERRIDE,
    votingVisibleOverride: process.env.VOTING_VISIBLE_OVERRIDE === 'true',
  },
  process.env
);
