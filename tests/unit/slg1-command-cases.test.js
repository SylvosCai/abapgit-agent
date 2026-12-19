const makeCases = require('../integration/slg1-command-cases');

const context = { exitCode: 0, stderr: '' };
function log(number, included = false) {
  const yesterday = new Date();
  yesterday.setUTCDate(yesterday.getUTCDate() - 1);
  const date = yesterday.toISOString().slice(0, 10).replace(/-/g, '');
  const result = {
    LOG_NUMBER: String(number).padStart(20, '0'), OBJECT: 'APP_LOG', SUBOBJECT: 'PROCESS', USER: 'DEMO',
    EXTERNAL_NUMBER: '', DATE: date, TIME: '120000', SERVER_TIMEZONE: 'UTC', UTC_TIMESTAMP: date + '120000'
  };
  if (included) {
    result.MESSAGE_COUNT = 1;
    result.MESSAGES = [{ LOG_NUMBER: result.LOG_NUMBER, MESSAGE_NUMBER: '000003', MESSAGE_TYPE: 'I',
      MESSAGE_ID: 'DEMO', MESSAGE_NO: '001', MESSAGE_V1: '', MESSAGE_V2: '', MESSAGE_V3: '', MESSAGE_V4: '',
      PROBLEM_CLASS: '1', DETAIL_LEVEL: '1', TEXT: 'Unicode 日本語\nPath fragment' }];
  }
  return result;
}
function page(total = 3, included = false, offset = 0) {
  const returned = Math.min(2, Math.max(0, total - offset));
  const remaining = Math.max(0, total - offset - returned);
  return { SUCCESS: true, COMMAND: 'SLG1', TOTAL: total, RETURNED: returned, OFFSET: offset, LIMIT: 2,
    REMAINING: remaining, NEXT_OFFSET: remaining ? offset + returned : null, MESSAGES_INCLUDED: included,
    MESSAGE_COUNT: included ? returned : 0, LANGUAGE: 'E',
    LOGS: Array.from({ length: returned }, (_, i) => log(offset + i + 1, included)) };
}
function initialized() {
  const cases = makeCases();
  cases[2].setup();
  return cases;
}

test('registered SLG1 cases use the existing command suite', () => {
  const registered = require('../integration/abap-commands').filter(c => c.command === 'slg1');
  expect(registered).toHaveLength(7);
  expect(registered.every(c => !c.run && !c.cleanup)).toBe(true);
});

test('one closed UTC window is reused without hard-coded users/objects or writes', () => {
  jest.useFakeTimers().setSystemTime(new Date('2030-04-01T00:00:01Z'));
  try {
    const cases = initialized();
    cases[3].setup();
    cases[6].setup();
    expect(cases[2].args).toEqual(['--date', '20300325..20300331', '--timezone', 'UTC', '--limit', '2', '--json']);
    expect(cases[3].args).toEqual([...cases[2].args, '--messages']);
    expect(cases[6].args).toEqual([...cases[2].args, '--offset', '2147483647']);
  } finally { jest.useRealTimers(); }
});

test('empty systems pass contracts but skip nonempty lookup and unavailable pagination', () => {
  const cases = initialized();
  expect(cases[2].verify(JSON.stringify(page(0)), context)).toBe(true);
  expect(cases[3].verify(JSON.stringify(page(0, true)), context)).toBe(true);
  expect(cases[4].skip()).toMatch(/nonempty rendering coverage unavailable/);
  expect(cases[5].skip()).toMatch(/No second page/);
  expect(cases[6].verify(JSON.stringify(page(0, false, 2147483647)), context)).toBe(true);
});

test('dynamic lookup preserves log identity and explicitly skips an expired log', () => {
  const cases = initialized();
  cases[3].verify(JSON.stringify(page(3, true)), context);
  expect(cases[4].skip()).toBeNull();
  cases[4].setup();
  expect(cases[4].args[1]).toBe('00000000000000000001');
  expect(cases[4].verify(JSON.stringify(page(1, true)), context)).toBe(true);
  expect(cases[4].verify(JSON.stringify(page(0, true)), context)).toEqual({
    skipped: true, reason: 'Selected log expired or lost its messages between reads'
  });
  const wrong = page(1, true);
  wrong.LOGS = [log(9, true)];
  expect(() => cases[4].verify(JSON.stringify(wrong), context)).toThrow();
});

test('next page uses returned offset without assuming a cross-request snapshot', () => {
  const cases = initialized();
  cases[2].verify(JSON.stringify(page(3)), context);
  expect(cases[5].skip()).toBeNull();
  cases[5].setup();
  expect(cases[5].args.slice(-2)).toEqual(['--offset', '2']);
  expect(cases[5].verify(JSON.stringify(page(4, false, 2)), context)).toBe(true);
});

test.each(['malformed', 'auth', 'exit', 'counts', 'parent', 'order', 'duplicate', 'text', 'headers', 'offset', 'window'])('contract rejects %s corruption', kind => {
  const cases = initialized();
  const value = page(3, true);
  let ctx = context;
  if (kind === 'malformed') return expect(() => cases[3].verify('{', context)).toThrow();
  if (kind === 'auth') value.SUCCESS = false;
  if (kind === 'exit') ctx = { ...context, exitCode: 1 };
  if (kind === 'counts') value.MESSAGE_COUNT++;
  if (kind === 'parent') value.LOGS[0].MESSAGES[0].LOG_NUMBER = 'wrong';
  if (kind === 'order') value.LOGS.reverse();
  if (kind === 'duplicate') value.LOGS[1] = value.LOGS[0];
  if (kind === 'text') value.LOGS[0].MESSAGES[0].TEXT = null;
  if (kind === 'offset') value.OFFSET = 1;
  if (kind === 'window') value.LOGS[0].UTC_TIMESTAMP = '19990101000000';
  if (kind === 'headers') return expect(() => cases[2].verify(JSON.stringify(value), context)).toThrow();
  expect(() => cases[3].verify(JSON.stringify(value), ctx)).toThrow();
});

test('invalid-limit case requires its exact JSON/stderr diagnostic, not any failure', () => {
  const testCase = makeCases()[1];
  const error = '--limit must be an integer between 1 and 500';
  const data = JSON.stringify({ SUCCESS: false, COMMAND: 'SLG1', ERROR: error });
  expect(testCase.verify(data, { exitCode: 1, stderr: `Error: ${error}` })).toBe(true);
  expect(testCase.verify(data, { exitCode: 0, stderr: error })).toBe(false);
  expect(testCase.verify(JSON.stringify({ SUCCESS: false, COMMAND: 'SLG1', ERROR: 'Authentication failed' }), { exitCode: 1, stderr: error })).toBe(false);
});
