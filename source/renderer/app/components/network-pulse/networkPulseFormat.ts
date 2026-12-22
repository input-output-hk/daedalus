import { defineMessages } from 'react-intl';
import type { Intl } from '../../types/i18nTypes';
import { formattedNumber } from '../../utils/formatters';

// Units and amounts shared by the network pulse's tiles.
export const messages = defineMessages({
  bytes: {
    id: 'networkPulse.size.bytes',
    defaultMessage: '!!!{value} bytes',
    description: 'A size under 1,000 bytes on the network pulse page.',
  },
  kilobytes: {
    id: 'networkPulse.size.kilobytes',
    defaultMessage: '!!!{value} kB',
    description: 'A size in kilobytes (1,000 bytes) on the network pulse page.',
  },
  megabytes: {
    id: 'networkPulse.size.megabytes',
    defaultMessage: '!!!{value} MB',
    description:
      'A size in megabytes (1,000,000 bytes) on the network pulse page.',
  },
  gigabytes: {
    id: 'networkPulse.size.gigabytes',
    defaultMessage: '!!!{value} GB',
    description:
      'A size in gigabytes (1,000,000,000 bytes) on the network pulse page.',
  },
  seconds: {
    id: 'networkPulse.duration.seconds',
    defaultMessage: '!!!{seconds} s',
    description: 'A duration in seconds on the network pulse page.',
  },
  minutes: {
    id: 'networkPulse.duration.minutes',
    defaultMessage: '!!!{minutes} min',
    description: 'A duration in whole minutes on the network pulse page.',
  },
  hours: {
    id: 'networkPulse.duration.hours',
    defaultMessage: '!!!{hours} h',
    description: 'A duration in whole hours on the network pulse page.',
  },
  hoursMinutes: {
    id: 'networkPulse.duration.hoursMinutes',
    defaultMessage: '!!!{hours} h {minutes} min',
    description: 'A duration in hours and minutes on the network pulse page.',
  },
  ago: {
    id: 'networkPulse.duration.ago',
    defaultMessage: '!!!{duration} ago',
    description:
      'How long ago something happened on the network pulse page. {duration} is a duration such as "18 s" or "12 min".',
  },
  transactions: {
    id: 'networkPulse.transactions',
    defaultMessage:
      '!!!{count, plural, one {{value} transaction} other {{value} transactions}}',
    description:
      'A number of transactions on the network pulse page. {value} is the number formatted for display.',
  },
  percent: {
    id: 'networkPulse.percent',
    defaultMessage: '!!!{value} %',
    description: 'A percentage on the network pulse page.',
  },
});

// Sizes in bytes under 1,000 bytes, then kB with one decimal, MB with two
// under 10 MB and one above, and GB with two.
export const formatSize = (intl: Intl, bytes: number): string => {
  if (bytes >= 1e9)
    return intl.formatMessage(messages.gigabytes, {
      value: formattedNumber(bytes / 1e9, 2),
    });
  if (bytes >= 1e6)
    return intl.formatMessage(messages.megabytes, {
      value: formattedNumber(bytes / 1e6, bytes < 1e7 ? 2 : 1),
    });
  if (bytes >= 1000)
    return intl.formatMessage(messages.kilobytes, {
      value: formattedNumber(bytes / 1000, 1),
    });
  return intl.formatMessage(messages.bytes, {
    value: formattedNumber(Math.round(bytes)),
  });
};

// Whole seconds under a minute, whole minutes under an hour, then hours and
// minutes.
export const formatDuration = (intl: Intl, totalSeconds: number): string => {
  const seconds = Math.max(0, Math.round(totalSeconds));
  if (seconds < 60)
    return intl.formatMessage(messages.seconds, {
      seconds: formattedNumber(seconds),
    });
  const minutes = Math.floor(seconds / 60);
  if (minutes < 60)
    return intl.formatMessage(messages.minutes, {
      minutes: formattedNumber(minutes),
    });
  const hours = Math.floor(minutes / 60);
  return minutes % 60
    ? intl.formatMessage(messages.hoursMinutes, {
        hours: formattedNumber(hours),
        minutes: formattedNumber(minutes % 60),
      })
    : intl.formatMessage(messages.hours, { hours: formattedNumber(hours) });
};

export const formatAgo = (intl: Intl, ms: number): string =>
  intl.formatMessage(messages.ago, {
    duration: formatDuration(intl, ms / 1000),
  });

export const formatTransactions = (intl: Intl, count: number): string =>
  intl.formatMessage(messages.transactions, {
    count,
    value: formattedNumber(count),
  });

export const formatShare = (intl: Intl, share: number): string =>
  intl.formatMessage(messages.percent, {
    value: formattedNumber(share * 100, 1),
  });

// A rate with one decimal; a small rate keeps two, so it does not read as 0.
export const formatRate = (rate: number): string => {
  if (rate === 0) return '0';
  return formattedNumber(rate, rate < 0.1 ? 2 : 1);
};
