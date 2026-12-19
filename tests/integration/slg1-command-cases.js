'use strict';

const assert = require('assert');

// Each run shares a closed UTC window, never a moving TODAY filter or fixed production data.
module.exports = function slg1CommandCases() {
  let dates, headers, messages, lookup;
  const search = () => ['--date', dates, '--timezone', 'UTC', '--limit', '2', '--json'];
  function verifyPage(output, { exitCode }, included, offset = 0, inWindow = true) {
    assert.strictEqual(exitCode, 0);
    const page = JSON.parse(output);
    assert.strictEqual(page.SUCCESS, true);
    assert.strictEqual(page.COMMAND, 'SLG1');
    assert.strictEqual(typeof page.LANGUAGE, 'string');
    assert(!page.ERROR);
    for (const field of ['TOTAL', 'RETURNED', 'OFFSET', 'LIMIT', 'REMAINING', 'MESSAGE_COUNT']) {
      assert(Number.isInteger(page[field]) && page[field] >= 0, field);
    }
    assert.strictEqual(page.OFFSET, offset);
    assert.strictEqual(page.LIMIT, 2);
    assert.strictEqual(page.RETURNED, Math.min(2, Math.max(0, page.TOTAL - offset)));
    assert.strictEqual(page.REMAINING, Math.max(0, page.TOTAL - offset - page.RETURNED));
    assert.strictEqual(page.NEXT_OFFSET, page.REMAINING ? offset + page.RETURNED : null);
    assert.strictEqual(page.MESSAGES_INCLUDED, included);
    assert(Array.isArray(page.LOGS));
    assert.strictEqual(page.LOGS.length, page.RETURNED);
    let previous = '', count = 0;
    for (const log of page.LOGS) {
      assert.strictEqual(typeof log.LOG_NUMBER, 'string');
      assert(/^\d{20}$/.test(log.LOG_NUMBER) && log.LOG_NUMBER > previous);
      previous = log.LOG_NUMBER;
      for (const field of ['OBJECT', 'SUBOBJECT', 'USER', 'EXTERNAL_NUMBER', 'DATE', 'TIME', 'SERVER_TIMEZONE', 'UTC_TIMESTAMP']) {
        assert.strictEqual(typeof log[field], 'string', field);
      }
      assert(/^\d{14}$/.test(log.UTC_TIMESTAMP));
      if (inWindow) {
        const [from, to] = dates.split('..');
        assert(log.UTC_TIMESTAMP >= from + '000000' && log.UTC_TIMESTAMP <= to + '235959');
      }
      if (included) {
        assert(Array.isArray(log.MESSAGES));
        assert.strictEqual(log.MESSAGE_COUNT, log.MESSAGES.length);
        let number = '';
        for (const message of log.MESSAGES) {
          assert.strictEqual(message.LOG_NUMBER, log.LOG_NUMBER);
          assert.strictEqual(typeof message.MESSAGE_NUMBER, 'string');
          assert(/^\d{6}$/.test(message.MESSAGE_NUMBER) && message.MESSAGE_NUMBER > number);
          number = message.MESSAGE_NUMBER;
          for (const field of ['MESSAGE_TYPE', 'MESSAGE_ID', 'MESSAGE_NO', 'MESSAGE_V1', 'MESSAGE_V2', 'MESSAGE_V3', 'MESSAGE_V4', 'PROBLEM_CLASS', 'DETAIL_LEVEL', 'TEXT']) {
            assert.strictEqual(typeof message[field], 'string', field);
          }
        }
        count += log.MESSAGES.length;
      } else {
        assert(!Object.hasOwn(log, 'MESSAGES') && !Object.hasOwn(log, 'MESSAGE_COUNT'));
      }
    }
    assert.strictEqual(page.MESSAGE_COUNT, count);
    return page;
  }
  return [
    {
      command: 'slg1', name: 'help', args: ['--help'], expectSuccess: true,
      verify: (output, { exitCode }) => exitCode === 0 && output.includes('abapgit-agent slg1') && output.includes('--messages')
    },
    {
      command: 'slg1', name: 'reject invalid limit', args: ['--limit', '0', '--json'], expectSuccess: false,
      verify(output, { exitCode, stderr }) {
        const result = JSON.parse(output);
        return exitCode === 1 && result.SUCCESS === false && result.COMMAND === 'SLG1'
          && result.ERROR === '--limit must be an integer between 1 and 500'
          && stderr.includes(result.ERROR) && !Object.hasOwn(result, 'LOGS');
      }
    },
    {
      command: 'slg1', name: 'header search contract (empty allowed)', args: [], expectSuccess: true,
      setup() {
        headers = messages = undefined;
        const end = new Date();
        end.setUTCDate(end.getUTCDate() - 1);
        const start = new Date(end);
        start.setUTCDate(start.getUTCDate() - 6);
        const date = value => value.toISOString().slice(0, 10).replace(/-/g, '');
        dates = `${date(start)}..${date(end)}`;
        this.args = search();
      },
      verify(output, context) { headers = verifyPage(output, context, false); return true; }
    },
    {
      command: 'slg1', name: 'message-page contract (empty allowed)', args: [], expectSuccess: true,
      setup() { this.args = [...search(), '--messages']; },
      verify(output, context) { messages = verifyPage(output, context, true); return true; }
    },
    {
      command: 'slg1', name: 'nonempty exact-log message lookup', args: [], expectSuccess: true,
      skip: () => messages?.LOGS.some(log => log.MESSAGE_COUNT > 0) ? null : 'No sampled log with messages; nonempty rendering coverage unavailable',
      setup() {
        lookup = messages.LOGS.find(log => log.MESSAGE_COUNT > 0).LOG_NUMBER;
        this.args = ['--log-number', lookup, '--messages', '--limit', '2', '--json'];
      },
      verify(output, context) {
        const page = verifyPage(output, context, true, 0, false);
        if (!page.RETURNED || !page.MESSAGE_COUNT) return { skipped: true, reason: 'Selected log expired or lost its messages between reads' };
        assert.strictEqual(page.TOTAL, 1);
        assert.strictEqual(page.LOGS[0].LOG_NUMBER, lookup);
        return true;
      }
    },
    {
      command: 'slg1', name: 'next-page contract', args: [], expectSuccess: true,
      skip: () => headers?.NEXT_OFFSET != null ? null : 'No second page in sampled window',
      setup() { this.args = [...search(), '--offset', String(headers.NEXT_OFFSET)]; },
      // No cross-request total/identity equality: persisted logs can expire or arrive late.
      verify(output, context) { verifyPage(output, context, false, headers.NEXT_OFFSET); return true; }
    },
    {
      command: 'slg1', name: 'offset beyond selection returns an empty page', args: [], expectSuccess: true,
      setup() { this.args = [...search(), '--offset', '2147483647']; },
      verify(output, context) {
        const page = verifyPage(output, context, false, 2147483647);
        assert.strictEqual(page.RETURNED, 0);
        return true;
      }
    }
  ];
};
