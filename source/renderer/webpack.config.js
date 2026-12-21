const path = require('path');
const webpack = require('webpack');
const MiniCssExtractPlugin = require('mini-css-extract-plugin');
const HtmlWebpackPlugin = require('html-webpack-plugin');
const ReactRefreshWebpackPlugin = require('@pmmmwh/react-refresh-webpack-plugin');
const { parseDevServerPort } = require('../../scripts/dev-server-port.cjs');

const isDevelopment = process.env.NODE_ENV === 'development';
// DAEDALUS_DEV_PORT applies to development only: a production build keeps the
// default in its Content-Security-Policy. When the variable is set, the dev
// server takes exactly that port and fails if it is held; unset, it keeps its
// own choice of port.
const devServerPortSetting = isDevelopment
  ? process.env.DAEDALUS_DEV_PORT
  : undefined;
const devServerPort = parseDevServerPort(devServerPortSetting);
const explicitDevServerPort = devServerPortSetting ? devServerPort : undefined;

module.exports = {
  entry: {
    index: './source/renderer/index.ts',
  },
  output: {
    path: path.join(process.cwd(), 'dist/renderer'),
    assetModuleFilename: 'assets/[hash][ext][query]',
  },
  mode: isDevelopment ? 'development' : 'production',
  target: 'web',
  externals: {
    crypto: 'commonjs crypto',
  },
  devtool: isDevelopment ? 'eval-source-map' : 'source-map',
  optimization: {
    minimize: false,
  },
  devServer: {
    ...(explicitDevServerPort ? { port: explicitDevServerPort } : {}),
    hot: true,
    static: {
      directory: path.join(__dirname, '../../dist'),
    },
    client: {
      overlay: true,
      progress: true,
    },
  },
  module: {
    rules: [
      {
        test: /\.tsx?$/,
        include: /source/,
        exclude: /source\/main/,
        loader: 'swc-loader',
        options: {
          jsc: {
            parser: {
              syntax: 'typescript',
              tsx: true,
              decorators: true,
            },
            transform: {
              legacyDecorator: true, // MobX 5 requires legacy experimental decorators (SWC 1.3+ default changed)
              // MobX 5 requires class fields to use assignment (this.prop = val), not Object.defineProperty,
              // so that MobX's prototype setter intercepts the initial value. Without this, MobX initializes
              // observables to `undefined` (ignores the class field initializer value).
              useDefineForClassFields: false,
              react: {
                refresh: false, // Disabled: React Refresh has Electron compatibility issues
              },
            },
            target: 'es2019',
            loose: false,
          },
        },
      },
      {
        test: /\.scss/,
        use: [
          isDevelopment ? 'style-loader' : MiniCssExtractPlugin.loader,
          {
            loader: 'css-loader',
            options: {
              modules: {
                localIdentName: '[name]_[local]',
              },
              sourceMap: true,
              importLoaders: true,
            },
          },
          {
            loader: 'sass-loader',
            options: {
              sourceMap: true,
              implementation: require.resolve('sass'),
            },
          },
        ],
      },
      {
        test: /\.css/,
        use: [
          MiniCssExtractPlugin.loader,
          { loader: 'css-loader', options: { sourceMap: true } },
        ],
      },
      {
        test: /\.inline\.svg$/,
        use: 'svg-inline-loader',
      },
      {
        test: /\.(woff2?|eot|ttf|otf|png|jpe?g|gif|svg)(\?.*)?$/,
        exclude: /\.inline\.svg$/,
        type: 'asset/resource',
      },
      {
        test: /\.md$/,
        use: ['html-loader', 'markdown-loader?gfm=false'],
      },
    ],
  },
  resolve: {
    symlinks: true, // for native libraries
    extensions: ['.ts', '.tsx', '.js', '.json'],
    alias: {
      react: require.resolve('react'), // else, it's added a few times to index.js 🙄
    },
    fallback: {
      process: require.resolve('process/browser'),
      querystring: require.resolve('querystring-es3'),
      path: require.resolve('path-browserify'),
      crypto: require.resolve('crypto-browserify'),
      stream: require.resolve('stream-browserify'),
      http: require.resolve('stream-http'),
      https: require.resolve('https-browserify'),
      url: require.resolve('url'),
      buffer: require.resolve('buffer/'), // https://www.npmjs.com/package/buffer#usage
    },
  },
  experiments: {
    syncWebAssembly: true,
  },
  plugins: [
    new webpack.ProvidePlugin({
      process: 'process/browser',
      Buffer: ['buffer', 'Buffer'],
    }),
    new webpack.DefinePlugin(
      Object.assign(
        {},
        process.env.NODE_ENV === 'production'
          ? {
              // Only bake in NODE_ENV value for production builds.
              'process.env.NODE_ENV': '"production"',
            }
          : {}
      )
    ),
    new webpack.EnvironmentPlugin({
      CARDANO_WALLET_VERSION: 'dev',
      CARDANO_NODE_VERSION: 'dev',
      NETWORK: 'development',
      BUILD_REV: '0000000000000000000000000000000000000000',
      BUILD_REV_SHORT: 'dev',
      BUILD_COUNTER: '0',
      NEWS_URL: 'https://newsfeed.daedalus.io',
      NEWS_HASH_URL: 'https://newsfeed.daedaluswallet.io',
    }),
    new HtmlWebpackPlugin({
      template: 'source/renderer/index.ejs',
      templateParameters: { devServerPort },
      inject: 'body',
      scriptLoading: 'blocking',
    }),
    new MiniCssExtractPlugin({
      filename: 'styles.css',
    }),
    // @trezor/transport >=1.5 exports NodeUsbTransport and UdpTransport from its barrel.
    // The package.json browser field maps them to .ts source files that don't exist in
    // the published package, so webpack won't use them automatically. And since the barrel
    // uses relative imports (e.g. './transports/nodeusb'), resolve.alias won't intercept
    // them. NormalModuleReplacementPlugin matches by resolved file path via afterResolve:
    new webpack.NormalModuleReplacementPlugin(
      /@trezor[\\/]transport[\\/]lib[\\/]transports[\\/]nodeusb\.js$/,
      require.resolve('@trezor/transport/lib/transports/nodeusb.browser.js')
    ),
    new webpack.NormalModuleReplacementPlugin(
      /@trezor[\\/]transport[\\/]lib[\\/]transports[\\/]udp\.js$/,
      require.resolve('@trezor/transport/lib/transports/udp.browser.js')
    ),
    // Disabled: React Refresh has compatibility issues with Electron
    // isDevelopment && new ReactRefreshWebpackPlugin(),
  ].filter(Boolean),
};
