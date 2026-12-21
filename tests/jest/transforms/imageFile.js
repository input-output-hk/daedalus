const path = require('path');

// An imported image becomes its file name, as a stand-in for the URL that
// webpack gives the app.
module.exports = {
  process: (source, filename) =>
    `module.exports = ${JSON.stringify(path.basename(filename))};`,
};
