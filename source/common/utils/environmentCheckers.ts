import { upperFirst } from 'lodash';
import {
  ALONZO_PURPLE,
  VASIL_DEV,
  PREPROD,
  PREVIEW,
  SHELLEY_QA,
  DEVELOPMENT,
  LINUX,
  MAC_OS,
  MAINNET,
  MAINNET_FLIGHT,
  PRODUCTION,
  STAGING,
  TEST,
  TESTNET,
  WINDOWS,
  networkPrettyNames,
} from '../types/environment.types';

/* ==================================================================
=                    Static checks and generators                   =
================================================================== */
export const evaluateNetwork = (network: string | null | undefined) => {
  let currentNetwork = network || DEVELOPMENT;

  if (network === MAINNET_FLIGHT) {
    currentNetwork = MAINNET;
  }

  if (network === 'alonzo-purple') {
    currentNetwork = ALONZO_PURPLE;
  }

  if (network === 'vasil-dev') {
    currentNetwork = VASIL_DEV;
  }

  if (network === 'pre-prod') {
    currentNetwork = PREPROD;
  }

  if (network === 'preview') {
    currentNetwork = PREVIEW;
  }

  return currentNetwork;
};
export const getBuildLabel = (
  build: string,
  network: string,
  currentNodeEnv: string,
  isFlight: boolean,
  version: string
) => {
  const networkLabel = isFlight ? 'Flight' : networkPrettyNames[network];
  let buildLabel = `Daedalus ${networkLabel} (${version}#${build})`;
  if (!checkIsProduction(currentNodeEnv))
    buildLabel += ` ${upperFirst(currentNodeEnv)}`;
  return buildLabel;
};
export const checkIsDev = (currentNodeEnv: string) =>
  currentNodeEnv === DEVELOPMENT;
export const checkIsTest = (currentNodeEnv: string) => currentNodeEnv === TEST;
export const checkIsProduction = (currentNodeEnv: string) =>
  currentNodeEnv === PRODUCTION;
export const checkIsMainnet = (network: string) => network === MAINNET;
export const checkIsTestnet = (network: string) => network === TESTNET;
export const checkIsAlonzoPurple = (network: string) =>
  network === ALONZO_PURPLE;
export const checkIsVasilDev = (network: string) => network === VASIL_DEV;
export const checkIsPreprod = (network: string) => network === PREPROD;
export const checkIsPreview = (network: string) => network === PREVIEW;
// A Dojo build is the one whose entry sets the product flag, whatever network
// the entry points at.
export const checkIsDojo = (flag?: string) => flag === 'true';
export const checkIsShelleyQA = (network: string) => network === SHELLEY_QA;
export const checkIsStaging = (network: string) => network === STAGING;
export const checkIsDevelopment = (network: string) => network === DEVELOPMENT;
export const checkIsMacOS = (platform: string) => platform === MAC_OS;
export const checkIsWindows = (platform: string) => platform === WINDOWS;
export const checkIsLinux = (platform: string) => platform === LINUX;
