import os from 'os';
import path from 'path';
import net from 'net';
import { app, dialog, BrowserWindow, screen } from 'electron';
import type { Event } from 'electron';
import EventEmitter from 'events';
import { WalletSettingsStateEnum } from '../common/ipc/api';
import { requestElectronStore } from './ipc/electronStoreConversation';
import { logger } from './utils/logging';
import {
  setupLogging,
  logSystemInfo,
  logStateSnapshot,
  generateWalletMigrationReport,
} from './utils/setupLogging';
import { handleDiskSpace } from './utils/handleDiskSpace';
import { createMainWindow } from './windows/main';
import { activateWindow } from './windows/activateWindow';
import { installChromeExtensions } from './utils/installChromeExtensions';
import { environment } from './environment';
import mainErrorHandler from './utils/mainErrorHandler';
import {
  dappRuntimeConfig,
  pubLogsFolderPath,
  RTS_FLAGS,
  stateDirectoryPath,
} from './config';
import { backendLifecycle } from './BackendLifecycle';
import { safeExitWithCode } from './utils/safeExitWithCode';
import { stopNodeMetricsSampling } from './ipc/nodeMetricsChannel';
import { showInstallerLaunchFailure } from './utils/showInstallerLaunchFailure';
import { buildAppMenus } from './utils/buildAppMenus';
import { getLocale } from './utils/getLocale';
import { detectSystemLocale } from './utils/detectSystemLocale';
import { rebuildApplicationMenu } from './ipc/rebuild-application-menu';
import { getStateDirectoryPathChannel } from './ipc/getStateDirectoryPathChannel';
import { getDesktopDirectoryPathChannel } from './ipc/getDesktopDirectoryPathChannel';
import { getSystemLocaleChannel } from './ipc/getSystemLocaleChannel';
import type {
  GenerateWalletMigrationReportRendererRequest,
  SetStateSnapshotLogMainResponse,
} from '../common/ipc/api';
import { logUsedVersion } from './utils/logUsedVersion';
import { setStateSnapshotLogChannel } from './ipc/set-log-state-snapshot';
import { generateWalletMigrationReportChannel } from './ipc/generateWalletMigrationReportChannel';
import { pauseActiveDownloads } from './ipc/downloadManagerChannel';
import {
  restoreSavedWindowBounds,
  saveWindowBoundsOnSizeAndPositionChange,
} from './windows/windowBounds';
import { getRtsFlagsSettings } from './utils/rtsFlagsSettings';
import { toggleRTSFlagsModeChannel } from './ipc/toggleRTSFlagsModeChannel';
import { containsRTSFlags } from './utils/containsRTSFlags';
import { parseDeviceScaleFactor } from './utils/parseDeviceScaleFactor';
import { registerShellIpc } from './ipc/registerShellIpc';
import { installGlobalPopupPolicy } from './windows/navigationPolicy';
import { startDappSandboxAvailabilityCheck } from './sandbox/dappSandboxAvailability';
import { installDappTransportRestrictions } from './dapp/DappSessionPolicy';
import { closeDappBrowser } from './ipc/dappBrowser';
/* eslint-disable consistent-return */
// Global references to windows to prevent them from being garbage collected
let mainWindow: BrowserWindow;
const {
  isDev,
  isTest,
  isBlankScreenFixActive,
  network,
  os: osName,
  version: daedalusVersion,
  nodeVersion: cardanoNodeVersion,
  apiVersion: cardanoWalletVersion,
  keepLocalClusterRunning,
} = environment;

if (isBlankScreenFixActive) {
  // Run "console.log(JSON.stringify(daedalus.stores.app.gpuStatus, null, 2))"
  // in DevTools JavaScript console to see if the flag is active
  app.disableHardwareAcceleration();
}
if (dappRuntimeConfig.cip30Enabled)
  installDappTransportRestrictions(app.commandLine);

// Chromium sizes windows in device-independent pixels, so the minimum content
// size set in `createMainWindow` is multiplied by the device scale factor that
// Chromium detects. On a HiDPI display that can make the window too large to
// fit the screen at all. This has to be applied before the app is ready, like
// `disableHardwareAcceleration` above.
const deviceScaleFactor = parseDeviceScaleFactor(
  process.env.DAEDALUS_DEVICE_SCALE_FACTOR
);

if (deviceScaleFactor !== null) {
  app.commandLine.appendSwitch(
    'force-device-scale-factor',
    String(deviceScaleFactor)
  );
}

// Increase maximum event listeners to avoid IPC channel stalling
// (1/2) this line increases the limit for the main process
EventEmitter.defaultMaxListeners = 100; // Default: 10

installGlobalPopupPolicy(app);
registerShellIpc();

const safeExit = async () => {
  await closeDappBrowser();
  pauseActiveDownloads();
  stopNodeMetricsSampling();

  const exitCode =
    (mainWindow as any).daedalusExitCode !== undefined
      ? (mainWindow as any).daedalusExitCode
      : 0;

  // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
  logger.info(`Daedalus:safeExit: exiting Daedalus with code ${exitCode}`, {
    code: exitCode,
  });
  return safeExitWithCode(exitCode);
};

const handleWindowClose = (event?: Event | null) => {
  // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
  logger.info('mainWindow received <close> event. Safe exiting Daedalus now.');
  // Prevent immediate close — let before-quit handle the watchdog shutdown first.
  event?.preventDefault();
  app.quit();
};

const onAppReady = async () => {
  setupLogging();
  await logUsedVersion(
    environment.version,
    path.join(pubLogsFolderPath, 'Daedalus-versions.json')
  );
  const cpu = os.cpus();
  const platformVersion = os.release();
  const ram = JSON.stringify(os.totalmem(), null, 2);
  const startTime = new Date().toISOString();
  // first checks for Japanese locale, otherwise returns english
  const systemLocale = detectSystemLocale();
  const userLocale = getLocale(network);
  const systemInfo = logSystemInfo({
    cardanoNodeVersion,
    cardanoWalletVersion,
    cpu,
    daedalusVersion,
    isBlankScreenFixActive,
    network,
    osName,
    platformVersion,
    ram,
    startTime,
  });
  process.env.PATH = [
    process.env.DAEDALUS_INSTALL_DIRECTORY,
    process.env.PATH,
  ].join(path.delimiter);
  // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
  logger.info(`Daedalus is starting at ${startTime}`, {
    startTime,
  });
  // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
  logger.info('Updating System-info.json file', { ...systemInfo.data });
  // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
  logger.info(`Current working directory is: ${process.cwd()}`, {
    cwd: process.cwd(),
  });
  // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
  logger.info('System and user locale', {
    systemLocale,
    userLocale,
  });
  // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
  logger.info('GPU hardware acceleration', {
    disabled: app.commandLine.hasSwitch('disable-gpu'),
  });
  await installChromeExtensions(isDev);
  // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
  logger.info('Setting up Main Window...');
  mainWindow = createMainWindow(
    // @ts-ignore ts-migrate(2345) FIXME: Argument of type 'unknown' is not assignable to pa... Remove this comment to see the full error message
    userLocale,
    // @ts-ignore ts-migrate(2345) FIXME: Argument of type 'Electron.Screen' is not assignab... Remove this comment to see the full error message
    () => restoreSavedWindowBounds(screen, requestElectronStore)
  );
  saveWindowBoundsOnSizeAndPositionChange(mainWindow, requestElectronStore);
  if (dappRuntimeConfig.cip30Enabled) {
    startDappSandboxAvailabilityCheck({
      isDevelopment: isDev,
      cluster: dappRuntimeConfig.dappSandboxPackageCluster,
    }).then((result) => {
      logger.info('dApp sandbox availability check completed', {
        status: result.status,
        reason: result.status === 'unavailable' ? result.reason : undefined,
      });
    });
  }
  let rtsEnabled = containsRTSFlags(getRtsFlagsSettings(network) || []);
  // @ts-ignore ts-migrate(2345) FIXME: Argument of type 'unknown' is not assignable to pa... Remove this comment to see the full error message
  buildAppMenus(mainWindow, userLocale, {
    isNavigationEnabled: false,
    walletSettingsState: WalletSettingsStateEnum.hidden,
    rtsEnabled,
  });
  rebuildApplicationMenu.onReceive(
    ({ walletSettingsState, isNavigationEnabled }) =>
      new Promise((resolve) => {
        const locale = getLocale(network);
        // @ts-ignore ts-migrate(2345) FIXME: Argument of type 'unknown' is not assignable to pa... Remove this comment to see the full error message
        buildAppMenus(mainWindow, locale, {
          isNavigationEnabled,
          walletSettingsState,
          rtsEnabled,
        });
        // @ts-ignore ts-migrate(2339) FIXME: Property 'updateTitle' does not exist on type 'Bro... Remove this comment to see the full error message
        mainWindow.updateTitle(locale);
        // @ts-ignore ts-migrate(2794) FIXME: Expected 1 arguments, but got 0. Did you forget to... Remove this comment to see the full error message
        resolve();
      })
  );
  setStateSnapshotLogChannel.onReceive(
    (data: SetStateSnapshotLogMainResponse) => {
      return Promise.resolve(logStateSnapshot(data));
    }
  );
  generateWalletMigrationReportChannel.onReceive(
    (data: GenerateWalletMigrationReportRendererRequest) => {
      return Promise.resolve(generateWalletMigrationReport(data));
    }
  );
  getStateDirectoryPathChannel.onRequest(() =>
    Promise.resolve(stateDirectoryPath)
  );
  getDesktopDirectoryPathChannel.onRequest(() =>
    Promise.resolve(app.getPath('desktop'))
  );
  getSystemLocaleChannel.onRequest(() => Promise.resolve(systemLocale));
  toggleRTSFlagsModeChannel.onReceive(() => {
    rtsEnabled = !rtsEnabled;
    const flagsToSet = rtsEnabled ? RTS_FLAGS : [];
    // Wrap bare RTS flags (e.g. ['-c']) in the +RTS/-RTS delimiters that
    // cardano-node expects when extra args follow its own argument list.
    const nodeExtraArgs =
      flagsToSet.length > 0 ? ['+RTS', ...flagsToSet, '-RTS'] : [];
    backendLifecycle.sendMithrilCommand({
      cmd: 'set_node_extra_args',
      args: nodeExtraArgs,
    });
    // Rebuild menus so the checkmark reflects the new state immediately.
    // @ts-ignore ts-migrate(2345) FIXME: Argument of type 'unknown' is not assignable to pa... Remove this comment to see the full error message
    buildAppMenus(mainWindow, getLocale(network), {
      isNavigationEnabled: true,
      walletSettingsState: WalletSettingsStateEnum.hidden,
      rtsEnabled,
    });
    return Promise.resolve();
  });
  const handleCheckDiskSpace = handleDiskSpace();

  const onMainError = (error: string) => {
    if (error.indexOf('ENOSPC') > -1) {
      handleCheckDiskSpace();
      return false;
    }
  };

  mainErrorHandler(onMainError);
  await handleCheckDiskSpace();

  // Start watchdog IPC — watchdog is our parent process; node/wallet are its
  // children. Binary paths, args, and TLS config live in daedalus-config.json
  // (generated at Nix build time). We just wire up stdin/stdout.
  const defaultChainPath = path.join(stateDirectoryPath, 'chain');
  const customChainPath =
    (requestElectronStore({
      type: 'get',
      key: 'CUSTOM-CHAIN-PATH',
    }) as string | undefined) ?? null;
  backendLifecycle.setChainPaths(defaultChainPath, customChainPath);
  // Sync rtsEnabled from watchdog_started so the menu checkmark is correct
  // even after electron-store migration deletes the old key.
  backendLifecycle.onEvent((event) => {
    if ((event.event as string) === 'watchdog_started') {
      const args = (event.node_extra_args as string[]) ?? [];
      rtsEnabled = args.includes('+RTS');
      // @ts-ignore ts-migrate(2345) FIXME: Argument of type 'unknown' is not assignable to parameter of type 'string'.
      buildAppMenus(mainWindow, getLocale(network), {
        isNavigationEnabled: true,
        walletSettingsState: WalletSettingsStateEnum.hidden,
        rtsEnabled,
      });
    }
  });
  // A second launch of Daedalus for this cluster asks the watchdog to bring
  // this window forward instead of starting another backend.
  backendLifecycle.onEvent((event) => {
    if ((event.event as string) === 'activate_window') {
      activateWindow(mainWindow);
    }
  });
  backendLifecycle.start();

  mainWindow.on('close', handleWindowClose);
  // The watchdog stopped on its own (not because Daedalus asked it to quit):
  // there is no backend left to show, so close the app as well.
  backendLifecycle.onEvent((event) => {
    if (
      (event.event as string) === 'stopped' &&
      !backendLifecycle.isStopping()
    ) {
      logger.info('Watchdog stopped without a quit request; quitting Daedalus');
      app.quit();
    }
  });
  // Wait for controlled cardano-node shutdown before quitting the app. The
  // window stays open, showing the shutdown status, until the watchdog reports
  // that the backend has stopped. A second quit request (closing the window
  // again, the menu, an update) joins the stop already in progress.
  app.on('before-quit', async (event) => {
    event.preventDefault(); // prevent Daedalus from quitting immediately
    if (backendLifecycle.isStopping()) {
      logger.info('app received <before-quit> event while already stopping');
      return;
    }
    // @ts-ignore ts-migrate(2554) FIXME: Expected 2 arguments, but got 1.
    logger.info('app received <before-quit> event. Safe exiting Daedalus now.');
    await backendLifecycle.stop();

    // An update installer was requested and the watchdog could not start it.
    // Say so before closing rather than disappearing.
    const install = backendLifecycle.getInstallOutcome();
    if (install && !install.result.launched) {
      logger.error('Update installer was not started', {
        path: install.path,
        reason: install.result.message,
      });
      showInstallerLaunchFailure(
        mainWindow,
        String(getLocale(network)),
        install.path,
        install.result.message ?? ''
      );
    }

    await safeExit();
  });
};

// Make sure this is the only Daedalus instance running per cluster before doing anything else
const isSingleInstance = app.requestSingleInstanceLock();

if (!isSingleInstance) {
  app.quit();
} else {
  app.on('second-instance', () => {
    activateWindow(mainWindow);
  });
  app.on('ready', onAppReady);
}
