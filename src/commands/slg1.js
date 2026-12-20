'use strict';

const endpoint = '/sap/bc/z_abapgit_agent/slg1';

function formatter(timezone) {
  return new Intl.DateTimeFormat('en-GB', {
    timeZone: timezone, calendar: 'gregory', numberingSystem: 'latn',
    year: 'numeric', month: '2-digit', day: '2-digit',
    hour: '2-digit', minute: '2-digit', second: '2-digit', hourCycle: 'h23'
  });
}

function localStamp(date, format) {
  const parts = Object.fromEntries(format.formatToParts(date).map(p => [p.type, p.value]));
  return parts.year.padStart(4, '0') + parts.month + parts.day + parts.hour + parts.minute + parts.second;
}

function stampDate(stamp) {
  return new Date(`${stamp.slice(0, 4)}-${stamp.slice(4, 6)}-${stamp.slice(6, 8)}T${stamp.slice(8, 10)}:${stamp.slice(10, 12)}:${stamp.slice(12, 14)}Z`);
}

function utcStamp(local, format) {
  const naive = stampDate(local).getTime();
  const offsets = new Set();
  // Sample both sides of a transition, then round-trip every possible offset.
  for (let hours = -48; hours <= 48; hours += 6) {
    const sample = new Date(naive + hours * 3600000);
    if (sample.getUTCFullYear() < 1 || sample.getUTCFullYear() > 9999) continue;
    offsets.add(stampDate(localStamp(sample, format)).getTime() - sample.getTime());
  }
  const matches = [...offsets].map(offset => new Date(naive - offset))
    .filter(date => date.getUTCFullYear() >= 1 && date.getUTCFullYear() <= 9999 && localStamp(date, format) === local);
  if (matches.length !== 1) throw new Error('Date/time is ambiguous or nonexistent in --timezone; provide UTC instead');
  return matches[0].toISOString().replace(/[-T:Z]/g, '').slice(0, 14);
}

function dateValue(value) {
  if (!/^\d{4}-\d{2}-\d{2}$|^\d{8}$/.test(value)) throw new Error('Invalid --date; use YYYYMMDD, YYYY-MM-DD, TODAY or YESTERDAY');
  const date = value.replace(/-/g, '');
  const parsed = stampDate(date + '000000');
  if (date.slice(0, 4) === '0000' || !Number.isFinite(parsed.getTime()) || parsed.toISOString().slice(0, 10).replace(/-/g, '') !== date) {
    throw new Error('Invalid calendar date in --date');
  }
  return date;
}

function timeValue(value, end) {
  if (!/^(?:[01]\d|2[0-3]):[0-5]\d(?::[0-5]\d)?$/.test(value)) throw new Error('Invalid --time; use HH:MM or HH:MM:SS');
  return value.replace(/:/g, '') + (value.length === 5 ? (end ? '59' : '00') : '');
}

function parse(args) {
  const values = {};
  const flags = new Set(['--messages', '--json']);
  const options = new Set(['--object', '--subobject', '--user', '--date', '--time', '--timezone', '--log-number', '--limit', '--offset']);
  for (let i = 0; i < args.length; i++) {
    const option = args[i];
    if (!flags.has(option) && !options.has(option)) throw new Error(`Unknown option: ${option}`);
    if (Object.hasOwn(values, option)) throw new Error(`Duplicate option: ${option}`);
    if (flags.has(option)) values[option] = true;
    else {
      const value = args[++i];
      if (!value || value.startsWith('-')) throw new Error(`Missing value for ${option}`);
      values[option] = value;
    }
  }
  const timezone = values['--timezone'] || Intl.DateTimeFormat().resolvedOptions().timeZone;
  let format;
  try { format = formatter(timezone); } catch { throw new Error('Invalid --timezone; use an IANA timezone or UTC'); }
  const limit = values['--limit'] ?? '100';
  const offset = values['--offset'] ?? '0';
  if (!/^\d+$/.test(limit) || Number(limit) < 1 || Number(limit) > 500) throw new Error('--limit must be an integer between 1 and 500');
  if (!/^\d+$/.test(offset) || Number(offset) > 2147483647) throw new Error('--offset must be a non-negative integer no greater than 2147483647');
  const data = { messages: !!values['--messages'], limit: Number(limit), offset: Number(offset) };
  for (const [option, field, width] of [['--object', 'object', 20], ['--subobject', 'subobject', 20], ['--user', 'user', 12]]) {
    if (values[option]) {
      const value = values[option].toUpperCase();
      if (value.length > width || /[\s*+?%]/.test(value)) throw new Error(`${option} must be an exact value of at most ${width} characters, without whitespace or wildcards`);
      data[field] = value;
    }
  }
  if (values['--log-number']) {
    if (['--object', '--subobject', '--user', '--date', '--time'].some(option => values[option])) throw new Error('--log-number cannot be combined with search filters');
    if (!/^\d{1,20}$/.test(values['--log-number'])) throw new Error('--log-number must be a digit string of at most 20 characters');
    data.log_number = values['--log-number'];
  } else {
    if (values['--time'] && !values['--date']) throw new Error('--time requires --date');
    const today = localStamp(new Date(), format).slice(0, 8);
    const shift = days => {
      const date = stampDate(today + '000000');
      date.setUTCDate(date.getUTCDate() + days);
      return date.toISOString().slice(0, 10).replace(/-/g, '');
    };
    let from, to;
    const dateArg = values['--date'];
    if (!dateArg) { from = shift(-6); to = today; }
    else if (dateArg.toUpperCase() === 'TODAY') from = to = today;
    else if (dateArg.toUpperCase() === 'YESTERDAY') from = to = shift(-1);
    else {
      const dates = dateArg.split('..');
      if (dates.length > 2) throw new Error('Invalid --date range');
      from = dateValue(dates[0]); to = dateValue(dates[1] ?? dates[0]);
    }
    const times = values['--time']?.split('..') || ['00:00:00', '23:59:59'];
    if (times.length > 2) throw new Error('Invalid --time range');
    const start = from + timeValue(times[0], false);
    const end = to + timeValue(times[1] ?? times[0], true);
    if (start > end) throw new Error('Reversed date/time range; specify both dates for an overnight interval');
    data.ts_from = utcStamp(start, format); data.ts_to = utcStamp(end, format);
    if (data.ts_from > data.ts_to) throw new Error('Reversed UTC date/time range');
  }
  return { data, timezone, format };
}

function failure(args, error) {
  const status = error.response?.status || error.statusCode || error.status;
  const detail = error.response?.data?.ERROR || error.response?.data?.error;
  const message = status === 404 || status === 405 ? 'Installed backend does not support slg1' : detail || error.message;
  if (args.includes('--json')) console.log(JSON.stringify({ SUCCESS: false, COMMAND: 'SLG1', MESSAGE: 'Application-log retrieval failed', ERROR: message }, null, 2));
  console.error(`Error: ${message}`);
  process.exitCode = 1;
}

const graphemes = new Intl.Segmenter(undefined, { granularity: 'grapheme' });

function characterWidth(character) {
  if (/^[\p{Mark}\p{Cf}\x00-\x1f]+$/u.test(character)) return 0;
  if (/\p{Emoji_Presentation}|\uFE0F|\u20E3/u.test(character)) return 2;
  const code = character.codePointAt(0);
  // shortcut: ambiguous-width characters use one column; revisit for CJK terminal configurations.
  return code >= 0x1100 && (code <= 0x115f || code === 0x2329 || code === 0x232a ||
    code >= 0x2e80 && code <= 0xa4cf && code !== 0x303f || code >= 0xa960 && code <= 0xa97c ||
    code >= 0xac00 && code <= 0xd7a3 || code >= 0xf900 && code <= 0xfaff ||
    code >= 0xfe10 && code <= 0xfe19 || code >= 0xfe30 && code <= 0xfe6f ||
    code >= 0xff01 && code <= 0xff60 || code >= 0xffe0 && code <= 0xffe6 ||
    code >= 0x1b000 && code <= 0x1b2ff || code >= 0x1f200 && code <= 0x1f251 ||
    code >= 0x20000 && code <= 0x3fffd) ? 2 : 1;
}

function displayWidth(text) {
  return [...graphemes.segment(text)].reduce((sum, part) => sum + characterWidth(part.segment), 0);
}

function messageOutput(message, columns, prefix) {
  const prefixWidth = displayWidth(prefix);
  if (!Number.isInteger(columns) || columns < prefixWidth + 2) return prefix + message.TEXT;
  const available = columns - prefixWidth;
  const lines = [];
  for (const line of message.TEXT.split(/\r\n|\r|\n/)) {
    const parts = [...graphemes.segment(line)].map(part => part.segment);
    let start = 0;
    do {
      let end = start, used = 0, boundary = start;
      while (end < parts.length) {
        const size = parts[end] === '\t' ? 8 - (prefixWidth + used) % 8 : characterWidth(parts[end]);
        if (used + size > available) break;
        used += size;
        if (/^[\s/]$/u.test(parts[end])) boundary = end + 1;
        end++;
      }
      if (end < parts.length && boundary > start) end = boundary;
      if (end === start && end < parts.length) end++;
      lines.push(parts.slice(start, end).join(''));
      start = end;
    } while (start < parts.length);
  }
  return prefix + lines.join('\n' + ' '.repeat(prefixWidth));
}

function render(result, format, timezone) {
  console.log(`\n  Application Logs (${result.RETURNED} of ${result.TOTAL} returned) [${timezone}]\n`);
  if (!result.MESSAGES_INCLUDED && result.TOTAL) console.log('  Log Number            Date        Time      Object   Subobject  User');
  for (const [index, log] of result.LOGS.entries()) {
    const local = localStamp(stampDate(log.UTC_TIMESTAMP), format);
    const date = `${local.slice(0, 4)}-${local.slice(4, 6)}-${local.slice(6, 8)}`;
    const time = `${local.slice(8, 10)}:${local.slice(10, 12)}:${local.slice(12, 14)}`;
    const logNumber = log.LOG_NUMBER.replace(/^0+(?=\d)/, '');
    if (result.MESSAGES_INCLUDED) {
      if (index) console.log('');
      const columns = process.stdout.isTTY ? process.stdout.columns : undefined;
      const info = `${log.OBJECT}/${log.SUBOBJECT} | ${log.USER}`;
      const header = `  Log ${logNumber} | ${info} | ${date} ${time}`;
      if (Number.isInteger(columns) && columns > 0 && displayWidth(header) > columns) {
        console.log(`  Log ${logNumber} | ${date} ${time}`);
        console.log(`    ${info}`);
      } else console.log(header);
      const icons = { S: '✅', I: 'ℹ️', W: '⚠️', E: '❌', A: '🛑', X: '💥' };
      const messages = log.MESSAGES.map(message => ({ message,
        number: message.MESSAGE_NUMBER.replace(/^0+(?=\d)/, ''),
        severity: Object.hasOwn(icons, message.MESSAGE_TYPE) ? icons[message.MESSAGE_TYPE] : `❔ [${message.MESSAGE_TYPE}]`
      }));
      const numberWidth = messages.reduce((width, row) => Math.max(width, row.number.length), 1);
      const severityWidth = messages.reduce((width, row) => Math.max(width, displayWidth(row.severity)), 2);
      for (const { message, number, severity } of messages) {
        const prefix = `    ${severity}${' '.repeat(severityWidth - displayWidth(severity))} ${number.padStart(numberWidth)}  `;
        console.log(messageOutput(message, columns, prefix));
      }
    } else console.log(`  ${logNumber.padEnd(20)}  ${date}  ${time}  ${log.OBJECT}  ${log.SUBOBJECT}  ${log.USER}`);
  }
  if (!result.TOTAL) console.log('  No application logs found for the given filters.');
  if (result.MESSAGES_INCLUDED) console.log(`\n  Messages returned: ${result.MESSAGE_COUNT}`);
  else console.log('\n  Use --messages to include message text');
  console.log(`  Remaining logs: ${result.REMAINING}`);
  if (result.NEXT_OFFSET !== null) console.log(`  Use --offset ${result.NEXT_OFFSET} with the same filters to see more`);
}

module.exports = {
  name: 'slg1', description: 'Read SLG1 application logs and complete message text',
  requiresAbapConfig: true, requiresVersionCheck: false,
  handleError: failure,
  validateArgs(args) {
    try { parse(args); return true; }
    catch (error) { failure(args, error); return false; }
  },
  async execute(args, context) {
    if (args.includes('--help') || args.includes('-h')) {
      console.log(`
Usage:
  abapgit-agent slg1 [--object <object>] [--subobject <subobject>] [--user <user>]
                     [--date <date|date..date>] [--time <time|time..time>] [--timezone <IANA>]
                     [--log-number <digits>] [--messages] [--limit <1..500>] [--offset <n>] [--json]

Read persisted application logs only. Default: last 7 calendar days, 100 log headers.
Exact log lookup excludes search filters. Times require an explicit date; ambiguous DST times are rejected.
--messages includes every message in each returned log, in persisted order.
--json prints only JSON on stdout; errors go to stderr and exit with status 1.

Examples:
  abapgit-agent slg1 --object APP_LOG --date TODAY --messages
  abapgit-agent slg1 --log-number 00000000000000000001 --messages --json
`);
      return;
    }
    try {
      const { data, timezone, format } = parse(args);
      const http = new context.AbapHttp(context.loadConfig());
      const csrfToken = await http.fetchCsrfToken();
      const result = await http.post(endpoint, data, { csrfToken });
      if (result.SUCCESS !== true && result.SUCCESS !== 'X' || result.ERROR) throw new Error(result.ERROR || result.error || 'Application-log retrieval failed');
      if (args.includes('--json')) console.log(JSON.stringify(result, null, 2));
      else render(result, format, timezone);
    } catch (error) {
      failure(args, error);
    }
  }
};
