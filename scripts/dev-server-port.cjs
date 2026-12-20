// The port of the renderer's development server. DAEDALUS_DEV_PORT sets it;
// unset or empty, it stays 8080, the port the main process loads in
// development. The main process reads the same variable in
// source/main/windows/navigationPolicy.ts, and its spec checks that the two
// parsers agree. Run directly, this script waits until the development server
// answers on that port, so `yarn dev` starts the main process after it.
const DEFAULT_DEV_SERVER_PORT = 8080;
const MIN_DEV_SERVER_PORT = 1024;
const MAX_DEV_SERVER_PORT = 65535;

const parseDevServerPort = (value) => {
  if (value === undefined || value === '') return DEFAULT_DEV_SERVER_PORT;
  const port = /^[0-9]+$/.test(value) ? Number(value) : NaN;
  if (
    !Number.isInteger(port) ||
    port < MIN_DEV_SERVER_PORT ||
    port > MAX_DEV_SERVER_PORT
  ) {
    throw new Error(
      `DAEDALUS_DEV_PORT must be an integer from ${MIN_DEV_SERVER_PORT} to ${MAX_DEV_SERVER_PORT}, not "${value}"`
    );
  }
  return port;
};

if (require.main === module) {
  let port;
  try {
    port = parseDevServerPort(process.env.DAEDALUS_DEV_PORT);
  } catch (error) {
    console.error(error.message);
    process.exit(1);
  }
  // Loaded here so that requiring this module for the parser alone does not
  // load wait-on.
  const waitOn = require('wait-on');
  waitOn({ resources: [`http://localhost:${port}`] }).catch((error) => {
    console.error(
      `Waiting for the development server failed: ${error.message}`
    );
    process.exit(1);
  });
}

module.exports = { DEFAULT_DEV_SERVER_PORT, parseDevServerPort };
