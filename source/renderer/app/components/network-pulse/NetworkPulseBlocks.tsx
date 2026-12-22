import React, { Component } from 'react';
import { defineMessages, FormattedMessage } from 'react-intl';
import classNames from 'classnames';
import type { Intl } from '../../types/i18nTypes';
import { formattedNumber } from '../../utils/formatters';
import { PULSE_WINDOW_MS } from '../../utils/networkPulse';
import type {
  BlockBodyLimitSource,
  PulseBlock,
  PulseFigures,
  PulseTimeline,
} from '../../utils/networkPulse';
import NetworkPulseTimeline, { describeBlock } from './NetworkPulseTimeline';
import NetworkPulseInfo from './NetworkPulseInfo';
import { Measured, pulseIdPrefix } from './NetworkPulseMeasured';
import type { PulseDrawing } from './networkPulseDrawing';
import {
  formatAgo,
  formatDuration,
  formatSize,
  formatTransactions,
} from './networkPulseFormat';
import styles from './NetworkPulse.scss';

export const messages = defineMessages({
  heading: {
    id: 'networkPulse.blocks.heading',
    defaultMessage: '!!!Blocks',
    description: 'Heading of the blocks timeline on the network pulse page.',
  },
  about: {
    id: 'networkPulse.blocks.about',
    defaultMessage: '!!!About the blocks timeline',
    description:
      "Accessible name of the blocks timeline's info button and of its popover.",
  },
  aboutRanking: {
    id: 'networkPulse.blocks.aboutRanking',
    defaultMessage:
      '!!!Each mark above the line is a ranking block this node added to its chain, placed when it arrived. A solid mark is a block with transactions applied; a pale, open mark is an empty block.',
    description:
      'First paragraph of the blocks timeline popover, when no empty block of known size is in view.',
  },
  aboutRankingEmptySize: {
    id: 'networkPulse.blocks.aboutRankingEmptySize',
    defaultMessage:
      '!!!Each mark above the line is a ranking block this node added to its chain, placed when it arrived. A solid mark is a block with transactions applied; a pale, open mark is an empty block, which measures {size}.',
    description:
      'First paragraph of the blocks timeline popover. {size} is the size of an empty block in view, such as "865 bytes".',
  },
  aboutCertifying: {
    id: 'networkPulse.blocks.aboutCertifying',
    defaultMessage:
      '!!!A short solid mark with another mark below it is a ranking block that certified an endorser block.',
    description: 'Second paragraph of the blocks timeline popover.',
  },
  aboutNotKnown: {
    id: 'networkPulse.blocks.aboutNotKnown',
    defaultMessage:
      '!!!A hatched mark is a block whose contents are not known, for example because it arrived with another.',
    description:
      'Third paragraph of the blocks timeline popover, shown only in the themes other than Dojo, which hatch these blocks.',
  },
  aboutHeight: {
    id: 'networkPulse.blocks.aboutHeight',
    defaultMessage:
      "!!!Every block stands at least a third of the way up, so a small one is easy to see. Above that, height follows the square root of the block's size: a block four times larger rises twice as far.",
    description:
      'Paragraph of the blocks timeline popover on how high its marks stand.',
  },
  aboutLimit: {
    id: 'networkPulse.blocks.aboutLimit',
    defaultMessage:
      '!!!The dashed line is the largest block body this network allows, {size}.',
    description:
      'Ends the paragraph on height in the blocks timeline popover, when the limit is the one the wallet reports for the network now. {size} is a size such as "90.1 kB".',
  },
  aboutLimitGenesis: {
    id: 'networkPulse.blocks.aboutLimitGenesis',
    defaultMessage:
      "!!!The dashed line is the largest block body this network's genesis allows, {size}.",
    description:
      'Ends the paragraph on height in the blocks timeline popover, when the limit is the one in the network\'s genesis. {size} is a size such as "90.1 kB".',
  },
  aboutWash: {
    id: 'networkPulse.blocks.aboutWash',
    defaultMessage:
      '!!!The pale wash behind the strokes only marks where they are; its size measures nothing.',
    description:
      'Last paragraph of the blocks timeline popover, shown only in the Dojo themes, whose timeline has a wash behind brush strokes.',
  },
  count: {
    id: 'networkPulse.blocks.count',
    defaultMessage:
      '!!!{count, plural, one {{value} block} other {{value} blocks}}',
    description:
      'Caption of the blocks timeline: how many blocks are in view. {value} is the number formatted for display.',
  },
  countWithGap: {
    id: 'networkPulse.blocks.countWithGap',
    defaultMessage:
      '!!!{count, plural, one {{value} block} other {{value} blocks}}, one every {duration}',
    description:
      'Caption of the blocks timeline: how many blocks are in view, and the average time between them, such as "19 s".',
  },
  countSinceReadings: {
    id: 'networkPulse.blocks.countSinceReadings',
    defaultMessage:
      '!!!{count, plural, one {{value} block} other {{value} blocks}} since readings began {ago}',
    description:
      'Caption of the blocks timeline while the readings cover less than the timeline: how many blocks arrived since. {ago} is how long ago, such as "24 s ago".',
  },
  rankingBlocks: {
    id: 'networkPulse.blocks.rankingBlocks',
    defaultMessage: '!!!Ranking blocks',
    description: 'Name of the upper register of the blocks timeline.',
  },
  legendWithTransactions: {
    id: 'networkPulse.blocks.legendWithTransactions',
    defaultMessage: '!!!with transactions',
    description:
      'Legend of the solid ranking block mark: a block with transactions applied.',
  },
  legendEmpty: {
    id: 'networkPulse.blocks.legendEmpty',
    defaultMessage: '!!!empty',
    description:
      'Legend of the pale ranking block mark: a block that applied no transactions.',
  },
  legendNotKnown: {
    id: 'networkPulse.blocks.legendNotKnown',
    defaultMessage: '!!!not known',
    description:
      'Legend of the hatched ranking block mark, in the themes other than Dojo: a block whose contents are not known, for example because it arrived with another.',
  },
  endorserBlocks: {
    id: 'networkPulse.blocks.endorserBlocks',
    defaultMessage: '!!!Endorser blocks',
    description: 'Name of the lower register of the blocks timeline.',
  },
  aboutEndorser: {
    id: 'networkPulse.blocks.aboutEndorser',
    defaultMessage: '!!!About endorser blocks',
    description:
      "Accessible name of the endorser blocks register's info button and of its popover.",
  },
  aboutEndorserCarry: {
    id: 'networkPulse.blocks.aboutEndorserCarry',
    defaultMessage:
      "!!!Endorser blocks are meant to carry the bulk of a Leios network's transactions. A ranking block that certifies one carries the certificate and no transactions of its own; the endorser block's transactions are applied with it.",
    description: 'First paragraph of the endorser blocks popover.',
  },
  aboutEndorserStroke: {
    id: 'networkPulse.blocks.aboutEndorserStroke',
    defaultMessage:
      '!!!Each mark below the line is one certified endorser block, hung from the ranking block that certified it. Its length follows the square root of the bytes applied with that endorser block, scaled to the largest in view.',
    description: 'Second paragraph of the endorser blocks popover.',
  },
  legendCertified: {
    id: 'networkPulse.blocks.legendCertified',
    defaultMessage: '!!!certified',
    description:
      'Legend of the mark below the line: an endorser block a ranking block certified.',
  },
  largest: {
    id: 'networkPulse.blocks.largest',
    defaultMessage: '!!!largest {size}',
    description:
      'Under the endorser legend: the most transaction data applied with one certified endorser block in view, such as "2.68 MB".',
  },
  held: {
    id: 'networkPulse.blocks.held',
    defaultMessage: '!!!Endorser blocks held',
    description:
      'Label of the number of endorser blocks the node holds in its stores.',
  },
  heldValue: {
    id: 'networkPulse.blocks.heldValue',
    defaultMessage: '!!!{volatile} volatile, {immutable} immutable',
    description:
      'Value beside the label "Endorser blocks held": the endorser blocks the node holds in its volatile and immutable stores. {volatile} and {immutable} are numbers, shown in bold.',
  },
  aboutHeld: {
    id: 'networkPulse.blocks.aboutHeld',
    defaultMessage: '!!!About endorser blocks held',
    description:
      'Accessible name of the info button beside "Endorser blocks held" and of its popover.',
  },
  aboutHeldStores: {
    id: 'networkPulse.blocks.aboutHeldStores',
    defaultMessage:
      '!!!Endorser blocks this node holds: recent ones in its volatile store, older ones in its immutable store.',
    description: 'First paragraph of the endorser blocks held popover.',
  },
  aboutHeldFetch: {
    id: 'networkPulse.blocks.aboutHeldFetch',
    defaultMessage:
      '!!!The node fetches only the endorser block data it needs, leaving out transactions it already holds.',
    description: 'Second paragraph of the endorser blocks held popover.',
  },
  fetched: {
    id: 'networkPulse.blocks.fetched',
    defaultMessage: '!!!Fetched since the node started',
    description:
      'Label in the endorser blocks held popover, followed by the size of the endorser block data the node has fetched since it started, such as "1.24 GB".',
  },
  latestBlock: {
    id: 'networkPulse.blocks.latestBlock',
    defaultMessage: '!!!Latest block',
    description:
      'Label of the latest ranking block in view, under the timeline.',
  },
  latestBlockHidden: {
    id: 'networkPulse.blocks.latestBlockHidden',
    defaultMessage: '!!!, ranking block',
    description:
      'Read by a screen reader straight after the visible label "Latest block" under the timeline, so it is heard as "Latest block, ranking block" before the block\'s description. It begins with a comma because it continues that label.',
  },
  none: {
    id: 'networkPulse.blocks.none',
    defaultMessage: '!!!None in view',
    description: 'In place of the latest block when no block is in view.',
  },
  summary: {
    id: 'networkPulse.blocks.summary',
    defaultMessage: '!!!Blocks timeline, last {minutes} minutes.',
    description:
      'Start of the accessible name of the blocks timeline. {minutes} is a number such as "5". It is a fixed number above one, so "minutes" needs no singular form.',
  },
  summaryBlocks: {
    id: 'networkPulse.blocks.summaryBlocks',
    defaultMessage:
      '!!!{count, plural, one {{value} ranking block} other {{value} ranking blocks}}.',
    description:
      'In the accessible name of the blocks timeline: how many ranking blocks are in view, when none is described further.',
  },
  summaryBlocksKinds: {
    id: 'networkPulse.blocks.summaryBlocksKinds',
    defaultMessage:
      '!!!{count, plural, one {{value} ranking block} other {{value} ranking blocks}}: {kinds}.',
    description:
      'In the accessible name of the blocks timeline: how many ranking blocks are in view, and how many of each kind, such as "7 with transactions of their own, 9 certifying an endorser block".',
  },
  summaryOwn: {
    id: 'networkPulse.blocks.summaryOwn',
    defaultMessage: '!!!{value} with transactions of their own',
    description:
      'In the accessible name of the blocks timeline: ranking blocks with transactions of their own.',
  },
  summaryCertifying: {
    id: 'networkPulse.blocks.summaryCertifying',
    defaultMessage: '!!!{value} certifying an endorser block',
    description:
      'In the accessible name of the blocks timeline: ranking blocks that certified an endorser block.',
  },
  summaryEmpty: {
    id: 'networkPulse.blocks.summaryEmpty',
    defaultMessage: '!!!{value} empty',
    description:
      'In the accessible name of the blocks timeline: ranking blocks that applied no transactions.',
  },
  summaryTogether: {
    id: 'networkPulse.blocks.summaryTogether',
    defaultMessage: '!!!{value} arriving with another block',
    description:
      'In the accessible name of the blocks timeline: ranking blocks that arrived with another between two readings.',
  },
  summaryCertified: {
    id: 'networkPulse.blocks.summaryCertified',
    defaultMessage:
      '!!!{count, plural, one {{value} endorser block certified, {transactions} and {size} applied with it.} other {{value} endorser blocks certified, {transactions} and {size} applied with them.}}',
    description:
      'In the accessible name of the blocks timeline: the endorser blocks certified in view, and the transactions and bytes applied with them, such as "1,922 transactions" and "2.59 MB".',
  },
  summaryNoneCertified: {
    id: 'networkPulse.blocks.summaryNoneCertified',
    defaultMessage: '!!!No endorser blocks certified.',
    description:
      'In the accessible name of the blocks timeline, when no endorser block was certified in view.',
  },
  summaryKeys: {
    id: 'networkPulse.blocks.summaryKeys',
    defaultMessage:
      '!!!Use the left and right arrow keys to step through the blocks.',
    description: 'End of the accessible name of the blocks timeline.',
  },
  tableCaption: {
    id: 'networkPulse.blocks.tableCaption',
    defaultMessage: '!!!Ranking blocks in the last {minutes} minutes',
    description:
      'Caption of the table of ranking blocks a screen reader reads in place of the timeline. {minutes} is a number such as "5". It is a fixed number above one, so "minutes" needs no singular form.',
  },
  tableBlock: {
    id: 'networkPulse.blocks.tableBlock',
    defaultMessage: '!!!Block',
    description: 'Column of the hidden table of ranking blocks: its number.',
  },
  tableArrived: {
    id: 'networkPulse.blocks.tableArrived',
    defaultMessage: '!!!Arrived',
    description:
      'Column of the hidden table of ranking blocks: how long ago it arrived.',
  },
  tableSize: {
    id: 'networkPulse.blocks.tableSize',
    defaultMessage: '!!!Size',
    description: 'Column of the hidden table of ranking blocks: its size.',
  },
  tableTransactions: {
    id: 'networkPulse.blocks.tableTransactions',
    defaultMessage: '!!!Transactions',
    description:
      'Column of the hidden table of ranking blocks: the transactions applied with it.',
  },
  tableNone: {
    id: 'networkPulse.blocks.tableNone',
    defaultMessage: '!!!none',
    description:
      'Transactions of an empty block, in the hidden table of ranking blocks.',
  },
  tableFromEndorser: {
    id: 'networkPulse.blocks.tableFromEndorser',
    defaultMessage: '!!!{value}, from a certified endorser block',
    description:
      'Transactions applied with a certifying block, in the hidden table of ranking blocks. {value} is a number.',
  },
  tableNotKnown: {
    id: 'networkPulse.blocks.tableNotKnown',
    defaultMessage: '!!!not known',
    description:
      'In the Transactions column of the hidden table of ranking blocks: what the block applied cannot be worked out, because it arrived with other blocks between two readings or the node reports no transaction counters. "not reported" is used instead for a size the node did not give.',
  },
  tableNotReported: {
    id: 'networkPulse.blocks.tableNotReported',
    defaultMessage: '!!!not reported',
    description:
      'In the Size column of the hidden table of ranking blocks: the node did not give this block\'s size. "not known" is used instead for transactions that cannot be worked out.',
  },
});

// The legend's place in the gutter beside each register.
const GUTTER = {
  ranking: 14,
  withTransactions: 40,
  empty: 66,
  notKnown: 92,
  endorser: 128,
  certified: 154,
  largest: 180,
};

type Props = {
  intl: Intl;
  drawing: PulseDrawing;
  timeline: PulseTimeline;
  latestReadingAt: number;
  readingsSince: number | null;
  blockBodyLimit: number | null;
  blockBodyLimitSource: BlockBodyLimitSource;
  figures: PulseFigures;
  now: number;
};

// The Blocks tile: the timeline with its legend, and the latest block and
// the node's endorser block stores beneath it.
export default class NetworkPulseBlocks extends Component<Props> {
  _id = pulseIdPrefix();

  _legendGlyph(glyph: React.ReactNode) {
    return (
      <svg
        width="16"
        height="22"
        viewBox="0 0 16 22"
        className={styles.glyph}
        aria-hidden="true"
        focusable="false"
      >
        {glyph}
      </svg>
    );
  }

  _caption(): string {
    const { intl, timeline, readingsSince, now } = this.props;
    const count = timeline.blocks.length;
    const value = formattedNumber(count);
    if (readingsSince != null)
      return intl.formatMessage(messages.countSinceReadings, {
        count,
        value,
        ago: formatAgo(intl, now - readingsSince),
      });
    if (timeline.meanGapMs != null)
      return intl.formatMessage(messages.countWithGap, {
        count,
        value,
        duration: formatDuration(intl, timeline.meanGapMs / 1000),
      });
    return intl.formatMessage(messages.count, { count, value });
  }

  _summary(): string {
    const { intl, timeline } = this.props;
    const { blocks, certificates } = timeline;
    const count = (kind: PulseBlock['kind']) =>
      blocks.filter((block) => block.kind === kind).length;
    const kinds = [
      [count('own'), messages.summaryOwn],
      [count('certifying'), messages.summaryCertifying],
      [count('empty'), messages.summaryEmpty],
      [count('unknown'), messages.summaryTogether],
    ]
      .filter(([n]) => n > 0)
      .map(([n, message]) =>
        intl.formatMessage(message as typeof messages.summaryOwn, {
          value: formattedNumber(n as number),
        })
      );
    const blockCount = {
      count: blocks.length,
      value: formattedNumber(blocks.length),
    };
    const transactions = certificates.reduce(
      (sum, { transactions: n }) => sum + n,
      0
    );
    const bytes = certificates.reduce((sum, { bytes: n }) => sum + n, 0);
    return [
      intl.formatMessage(messages.summary, {
        minutes: formattedNumber(PULSE_WINDOW_MS / 60000),
      }),
      kinds.length
        ? intl.formatMessage(messages.summaryBlocksKinds, {
            ...blockCount,
            kinds: kinds.join(', '),
          })
        : intl.formatMessage(messages.summaryBlocks, blockCount),
      certificates.length
        ? intl.formatMessage(messages.summaryCertified, {
            count: certificates.length,
            value: formattedNumber(certificates.length),
            transactions: formatTransactions(intl, transactions),
            size: formatSize(intl, bytes),
          })
        : intl.formatMessage(messages.summaryNoneCertified),
      intl.formatMessage(messages.summaryKeys),
    ].join(' ');
  }

  _table() {
    const { intl, timeline, now } = this.props;
    const transactions = (block: PulseBlock) => {
      if (block.kind === 'empty') return intl.formatMessage(messages.tableNone);
      if (block.transactions == null || block.kind === 'unknown')
        return intl.formatMessage(messages.tableNotKnown);
      const value = formattedNumber(block.transactions);
      return block.kind === 'certifying'
        ? intl.formatMessage(messages.tableFromEndorser, { value })
        : value;
    };
    return (
      <table className={styles.srOnly}>
        <caption>
          {intl.formatMessage(messages.tableCaption, {
            minutes: formattedNumber(PULSE_WINDOW_MS / 60000),
          })}
        </caption>
        <thead>
          <tr>
            <th>{intl.formatMessage(messages.tableBlock)}</th>
            <th>{intl.formatMessage(messages.tableArrived)}</th>
            <th>{intl.formatMessage(messages.tableSize)}</th>
            <th>{intl.formatMessage(messages.tableTransactions)}</th>
          </tr>
        </thead>
        <tbody>
          {timeline.blocks.map((block) => (
            <tr key={block.blockNum}>
              <td>{formattedNumber(block.blockNum)}</td>
              <td>{formatAgo(intl, now - block.at)}</td>
              <td>
                {block.bytes != null
                  ? formatSize(intl, block.bytes)
                  : intl.formatMessage(messages.tableNotReported)}
              </td>
              <td>{transactions(block)}</td>
            </tr>
          ))}
        </tbody>
      </table>
    );
  }

  _footer() {
    const { intl, timeline, figures } = this.props;
    const {
      volatileEndorserBlocks,
      immutableEndorserBlocks,
      endorserDataFetched,
    } = figures;
    const latest = timeline.blocks[timeline.blocks.length - 1];
    return (
      <div className={styles.footer}>
        {volatileEndorserBlocks != null && immutableEndorserBlocks != null && (
          <div className={styles.keyValue}>
            <div className={styles.key}>
              {intl.formatMessage(messages.held)}
              <NetworkPulseInfo label={intl.formatMessage(messages.aboutHeld)}>
                <p>{intl.formatMessage(messages.aboutHeldStores)}</p>
                <p>{intl.formatMessage(messages.aboutHeldFetch)}</p>
                {endorserDataFetched != null && (
                  <p className={styles.popoverKeyValue}>
                    <span>{intl.formatMessage(messages.fetched)}</span>
                    <b>{formatSize(intl, endorserDataFetched)}</b>
                  </p>
                )}
              </NetworkPulseInfo>
            </div>
            <div className={styles.value}>
              <FormattedMessage
                {...messages.heldValue}
                values={{
                  volatile: <b>{formattedNumber(volatileEndorserBlocks)}</b>,
                  immutable: <b>{formattedNumber(immutableEndorserBlocks)}</b>,
                }}
              />
            </div>
          </div>
        )}
        <div className={styles.keyValue}>
          <div className={styles.key}>
            {intl.formatMessage(messages.latestBlock)}
            <span className={styles.srOnly}>
              {intl.formatMessage(messages.latestBlockHidden)}
            </span>
          </div>
          <div className={classNames(styles.value, styles.valueStrong)}>
            {latest
              ? describeBlock(intl, latest)
              : intl.formatMessage(messages.none)}
          </div>
        </div>
      </div>
    );
  }

  render() {
    const {
      intl,
      drawing,
      timeline,
      latestReadingAt,
      readingsSince,
      blockBodyLimit,
      blockBodyLimitSource,
      now,
    } = this.props;
    const { LegendGlyph, HatchedGlyph } = drawing;
    const emptyBlock = timeline.blocks.find(
      ({ kind, bytes }) => kind === 'empty' && bytes != null
    );
    const largest = timeline.certificates.length
      ? Math.max(...timeline.certificates.map(({ bytes }) => bytes))
      : null;
    const label = (top: number) => ({ top: `${top}px` });
    return (
      <section className={styles.sheet} aria-labelledby={`${this._id}heading`}>
        <div className={styles.sheetHead}>
          <div className={styles.headingWrap}>
            <h2 id={`${this._id}heading`}>
              {intl.formatMessage(messages.heading)}
            </h2>
            <NetworkPulseInfo label={intl.formatMessage(messages.about)}>
              <p>
                {emptyBlock && emptyBlock.bytes != null
                  ? intl.formatMessage(messages.aboutRankingEmptySize, {
                      size: formatSize(intl, emptyBlock.bytes),
                    })
                  : intl.formatMessage(messages.aboutRanking)}
              </p>
              <p>{intl.formatMessage(messages.aboutCertifying)}</p>
              {HatchedGlyph && (
                <p>{intl.formatMessage(messages.aboutNotKnown)}</p>
              )}
              <p>
                {intl.formatMessage(messages.aboutHeight)}
                {blockBodyLimit != null && ' '}
                {blockBodyLimit != null &&
                  intl.formatMessage(
                    blockBodyLimitSource === 'genesis'
                      ? messages.aboutLimitGenesis
                      : messages.aboutLimit,
                    { size: formatSize(intl, blockBodyLimit) }
                  )}
              </p>
              {drawing.hasWash && (
                <p>{intl.formatMessage(messages.aboutWash)}</p>
              )}
            </NetworkPulseInfo>
          </div>
          <span className={styles.sheetCaption}>{this._caption()}</span>
        </div>
        <div className={styles.score}>
          <div className={styles.gutter}>
            <div className={styles.register} style={label(GUTTER.ranking)}>
              {intl.formatMessage(messages.rankingBlocks)}
            </div>
            <div
              className={styles.legend}
              style={label(GUTTER.withTransactions)}
            >
              {this._legendGlyph(<LegendGlyph kind="withTransactions" />)}
              {intl.formatMessage(messages.legendWithTransactions)}
            </div>
            <div className={styles.legend} style={label(GUTTER.empty)}>
              {this._legendGlyph(<LegendGlyph kind="empty" />)}
              {intl.formatMessage(messages.legendEmpty)}
            </div>
            {HatchedGlyph && (
              <div className={styles.legend} style={label(GUTTER.notKnown)}>
                {this._legendGlyph(<HatchedGlyph />)}
                {intl.formatMessage(messages.legendNotKnown)}
              </div>
            )}
            <div
              className={classNames(styles.register, styles.registerEndorser)}
              style={label(GUTTER.endorser)}
            >
              {intl.formatMessage(messages.endorserBlocks)}
              <NetworkPulseInfo
                label={intl.formatMessage(messages.aboutEndorser)}
              >
                <p>{intl.formatMessage(messages.aboutEndorserCarry)}</p>
                <p>{intl.formatMessage(messages.aboutEndorserStroke)}</p>
              </NetworkPulseInfo>
            </div>
            <div className={styles.legend} style={label(GUTTER.certified)}>
              {this._legendGlyph(<LegendGlyph kind="endorser" />)}
              {intl.formatMessage(messages.legendCertified)}
            </div>
            {largest != null && (
              <div
                className={classNames(styles.legend, styles.legendSmall)}
                style={label(GUTTER.largest)}
              >
                {intl.formatMessage(messages.largest, {
                  size: formatSize(intl, largest),
                })}
              </div>
            )}
          </div>
          <Measured className={styles.plotMeasure} defaultWidth={800}>
            {(width) => (
              <NetworkPulseTimeline
                intl={intl}
                drawing={drawing}
                width={width}
                timeline={timeline}
                latestReadingAt={latestReadingAt}
                readingsSince={readingsSince}
                blockBodyLimit={blockBodyLimit}
                now={now}
                label={this._summary()}
              />
            )}
          </Measured>
        </div>
        {this._table()}
        {this._footer()}
      </section>
    );
  }
}
