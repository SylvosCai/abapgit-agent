const command = require('../../src/commands/slg1');
const fs = require('fs');
const path = require('path');

describe('slg1 command', () => {
  let context, post, logs, errors, result, terminalProperties;
  const setTerminal = (columns, isTTY = true) => {
    Object.defineProperty(process.stdout, 'columns', { configurable: true, value: columns });
    Object.defineProperty(process.stdout, 'isTTY', { configurable: true, value: isTTY });
  };
  beforeEach(() => {
    jest.useFakeTimers().setSystemTime(new Date('2026-01-15T12:00:00Z'));
    process.exitCode = 0;
    terminalProperties = Object.fromEntries(['columns', 'isTTY'].map(key => [key, Object.getOwnPropertyDescriptor(process.stdout, key)]));
    logs = jest.spyOn(console, 'log').mockImplementation(() => {});
    errors = jest.spyOn(console, 'error').mockImplementation(() => {});
    result = { SUCCESS: true, COMMAND: 'SLG1', TOTAL: 0, RETURNED: 0, REMAINING: 0,
      NEXT_OFFSET: null, MESSAGE_COUNT: 0, MESSAGES_INCLUDED: false, LOGS: [] };
    post = jest.fn().mockResolvedValue(result);
    context = { loadConfig: jest.fn().mockReturnValue({}), AbapHttp: jest.fn().mockImplementation(() => ({
      fetchCsrfToken: jest.fn().mockResolvedValue('token'), post
    })) };
  });
  afterEach(() => {
    process.exitCode = 0;
    jest.useRealTimers();
    jest.restoreAllMocks();
    for (const [key, descriptor] of Object.entries(terminalProperties)) {
      if (descriptor) Object.defineProperty(process.stdout, key, descriptor);
      else delete process.stdout[key];
    }
  });
  const request = () => post.mock.calls[0][1];

  test.each(['--help', '-h'])('help %s precedes validation and configuration', async help => {
    await command.execute(['--invalid', help], context);
    expect(context.loadConfig).not.toHaveBeenCalled();
    expect(logs.mock.calls[0][0]).toContain('Usage:');
  });
  test('registered with the command map', () => {
    expect(require('../../src/commands').slg1).toBe(command);
  });
  test('CLI validates before configuration, returning JSON even in an unconfigured folder', () => {
    const os = require('os');
    const { spawnSync } = require('child_process');
    const cwd = fs.mkdtempSync(path.join(os.tmpdir(), 'slg1-invalid-'));
    try {
      const run = spawnSync(process.execPath, [path.resolve(__dirname, '../../bin/abapgit-agent'),
        'slg1', '--limit', '0', '--json'], { cwd, encoding: 'utf8',
        env: Object.fromEntries(Object.entries(process.env).filter(([key]) => !key.startsWith('ABAP_'))) });
      expect(run.status).toBe(1);
      expect(JSON.parse(run.stdout).ERROR).toBe('--limit must be an integer between 1 and 500');
      expect(run.stderr).toContain('Error: --limit must be an integer between 1 and 500');
      const unconfigured = spawnSync(process.execPath, [path.resolve(__dirname, '../../bin/abapgit-agent'),
        'slg1', '--json'], { cwd, encoding: 'utf8',
        env: Object.fromEntries(Object.entries(process.env).filter(([key]) => !key.startsWith('ABAP_'))) });
      expect(unconfigured.status).toBe(1);
      expect(JSON.parse(unconfigured.stdout).ERROR).toBe('ABAP Git Agent is not configured for this repository');
      expect(unconfigured.stderr).toContain('Error: ABAP Git Agent is not configured');
    } finally { fs.rmSync(cwd, { recursive: true, force: true }); }
  });
  test('default seven calendar days and log-based pagination', async () => {
    await command.execute(['--timezone', 'UTC'], context);
    expect(request()).toEqual({ messages: false, limit: 100, offset: 0,
      ts_from: '20260109000000', ts_to: '20260115235959' });
    expect(post).toHaveBeenCalledWith('/sap/bc/z_abapgit_agent/slg1', request(), { csrfToken: 'token' });
  });
  test('exact filters combined and normalized, inclusive minute end', async () => {
    await command.execute(['--object', 'app_log', '--subobject', 'process', '--user', 'demo_user',
      '--date', '2026-01-01..2026-01-15', '--time', '08:00..18:00', '--timezone', 'UTC',
      '--messages', '--limit', '500', '--offset', '100'], context);
    expect(request()).toEqual({ object: 'APP_LOG', subobject: 'PROCESS', user: 'DEMO_USER',
      ts_from: '20260101080000', ts_to: '20260115180059', messages: true, limit: 500, offset: 100 });
  });
  test.each([['TODAY', '20260115'], ['yesterday', '20260114']])('relative date %s', async (date, day) => {
    await command.execute(['--date', date, '--timezone', 'UTC'], context);
    expect(request().ts_from).toBe(day + '000000');
    expect(request().ts_to).toBe(day + '235959');
  });
  test('specific second and overnight date range', async () => {
    await command.execute(['--date', '20260115..20260116', '--time', '23:00:01..01:00:02', '--timezone', 'UTC'], context);
    expect(request().ts_from).toBe('20260115230001');
    expect(request().ts_to).toBe('20260116010002');
  });
  test('IANA timezone conversion crosses midnight', async () => {
    await command.execute(['--date', '20260115', '--time', '00:00:00..00:01:00', '--timezone', 'Asia/Kolkata'], context);
    expect(request().ts_from).toBe('20260114183000');
    expect(request().ts_to).toBe('20260114183100');
  });
  test('DST day has 23 hours, not a fixed 24-hour interval', async () => {
    await command.execute(['--date', '20260308', '--timezone', 'America/New_York'], context);
    expect(request().ts_from).toBe('20260308050000');
    expect(request().ts_to).toBe('20260309035959');
  });
  test('exact log number retains leading zeros and omits all search fields', async () => {
    await command.execute(['--log-number', '00000000000000000001', '--messages', '--json'], context);
    expect(request()).toEqual({ log_number: '00000000000000000001', messages: true, limit: 100, offset: 0 });
    expect(logs).toHaveBeenCalledTimes(1);
    expect(JSON.parse(logs.mock.calls[0][0])).toEqual(result);
  });
  test.each([
    ['--unknown'], ['--date'], ['--date', 'TODAY', '--date', 'YESTERDAY'],
    ['--limit', '0'], ['--limit', '501'], ['--limit', '1.5'], ['--limit', 'x'],
    ['--offset', '-1'], ['--offset', '2147483648'], ['--offset', '1.5'],
    ['--object', 'A*'], ['--subobject', 'A?'], ['--user', 'TWO WORDS'], ['--object', 'A'.repeat(21)],
    ['--user', 'A'.repeat(13)], ['--object', 'ß'.repeat(11)], ['--log-number', 'x'], ['--log-number', '1'.repeat(21)],
    ['--log-number', '1', '--object', 'APP_LOG'], ['--log-number', '1', '--date', 'TODAY'],
    ['--time', '08:00'], ['--date', '20260230'], ['--date', '20261301'], ['--date', '00000101'],
    ['--date', '20260116..20260115'], ['--date', '20260115', '--time', '18:00..08:00'],
    ['--date', '20260115', '--time', '24:00'], ['--date', '20260115', '--time', '08:60'],
    ['--date', '20260115', '--time', '08:00..09:00..10:00'], ['--timezone', 'Not/AZone'],
    ['--date', '20260308', '--time', '02:30', '--timezone', 'America/New_York'],
    ['--date', '20261101', '--time', '01:30', '--timezone', 'America/New_York'],
    ['--date', '99991231', '--timezone', 'Pacific/Honolulu']
  ])('rejects invalid arguments before HTTP: %j', async (...args) => {
    await command.execute(args, context);
    expect(context.loadConfig).not.toHaveBeenCalled();
    expect(post).not.toHaveBeenCalled();
    expect(errors).toHaveBeenCalled();
    expect(process.exitCode).toBe(1);
  });
  test('maximum offset remains valid and is not clamped', async () => {
    await command.execute(['--offset', '2147483647', '--timezone', 'UTC'], context);
    expect(request().offset).toBe(2147483647);
  });
  test('human output preserves grouped full multiline Unicode paths in order', async () => {
    const text = 'Path[0]: /' + 'long/'.repeat(100) + 'ä\nPath[1]: tail';
    Object.assign(result, { TOTAL: 250, RETURNED: 1, REMAINING: 249, NEXT_OFFSET: 1,
      MESSAGE_COUNT: 2, MESSAGES_INCLUDED: true, LOGS: [{ LOG_NUMBER: '00001', OBJECT: 'APP_LOG',
        SUBOBJECT: 'PROCESS', USER: 'DEMO_USER', UTC_TIMESTAMP: '20260115080000',
        MESSAGES: [{ MESSAGE_NUMBER: '000003', MESSAGE_TYPE: 'I', TEXT: text },
          { MESSAGE_NUMBER: '000005', MESSAGE_TYPE: 'W', TEXT: 'done' }] }] });
    await command.execute(['--messages', '--timezone', 'UTC'], context);
    const output = logs.mock.calls.map(c => c[0]).join('\n');
    expect(output).toContain(text);
    expect(output.indexOf('ℹ️ 3  ')).toBeLessThan(output.indexOf('⚠️ 5  '));
    expect(output).toContain('Remaining logs: 249');
    expect(output).toContain('--offset 1');
  });
  const messageResult = text => Object.assign(result, { TOTAL: 1, RETURNED: 1, MESSAGES_INCLUDED: true, MESSAGE_COUNT: 1,
    LOGS: [{ LOG_NUMBER: '00001', OBJECT: 'APP_LOG', SUBOBJECT: 'PROCESS', USER: 'DEMO_USER',
      UTC_TIMESTAMP: '20260115080000', MESSAGES: [{ MESSAGE_NUMBER: '000001', MESSAGE_TYPE: 'I', TEXT: text }] }] });
  const messageLine = () => logs.mock.calls.map(c => c[0]).find(line => /^    [✅ℹ⚠❌🛑💥❔]/u.test(line));
  test.each([['S', '✅'], ['I', 'ℹ️'], ['W', '⚠️'], ['E', '❌'], ['A', '🛑'], ['X', '💥'], ['?', '❔']])(
    'human output shows %s severity first and preserves the original JSON', async (type, icon) => {
      messageResult('Message text').LOGS[0].MESSAGES[0].MESSAGE_TYPE = type;
      await command.execute(['--messages', '--timezone', 'UTC'], context);
      expect(messageLine()).toBe(`    ${icon}${type === '?' ? ' [?]' : ''} 1  Message text`);
      logs.mockClear();
      await command.execute(['--messages', '--json', '--timezone', 'UTC'], context);
      expect(logs).toHaveBeenCalledTimes(1);
      expect(JSON.parse(logs.mock.calls[0][0])).toEqual(result);
      expect(result.LOGS[0].MESSAGES[0].MESSAGE_NUMBER).toBe('000001');
      expect(logs.mock.calls[0][0]).not.toContain(icon);
    });
  test('numbers are unpadded, right aligned per log and not converted to JavaScript numbers', async () => {
    messageResult('start');
    const numbers = ['000001', '000009', '000010', '000123', '001000', '9007199254740993'];
    result.LOGS[0].MESSAGES = numbers.map(MESSAGE_NUMBER => ({ MESSAGE_NUMBER, MESSAGE_TYPE: 'I', TEXT: 'text' }));
    result.LOGS.push({ ...result.LOGS[0], LOG_NUMBER: '00002', MESSAGES: [
      { MESSAGE_NUMBER: '000000', MESSAGE_TYPE: 'W', TEXT: 'zero' }] });
    await command.execute(['--messages', '--timezone', 'UTC'], context);
    const lines = logs.mock.calls.map(c => c[0]);
    for (const number of numbers) expect(lines).toContain(`    ℹ️ ${number.replace(/^0+(?=\d)/, '').padStart(16)}  text`);
    expect(lines).toContain('    ⚠️ 0  zero');
    expect(lines).toContain('');
    expect(result.LOGS[0].MESSAGES.map(m => m.MESSAGE_NUMBER)).toEqual(numbers);
  });
  test('known and unknown severities keep number and text columns aligned within a log', async () => {
    messageResult('known');
    result.LOGS[0].MESSAGES.push({ MESSAGE_NUMBER: '000123', MESSAGE_TYPE: '?', TEXT: 'unknown' });
    await command.execute(['--messages', '--timezone', 'UTC'], context);
    expect(logs.mock.calls.map(c => c[0])).toContain('    ℹ️       1  known');
    expect(logs.mock.calls.map(c => c[0])).toContain('    ❔ [?] 123  unknown');
  });
  test('wide headers show the unpadded log identity and timestamp on one line', async () => {
    setTerminal(180); messageResult('text').LOGS[0].LOG_NUMBER = '00000000000000000001';
    await command.execute(['--messages', '--timezone', 'UTC'], context);
    expect(logs.mock.calls.map(c => c[0])).toContain('  Log 1 | APP_LOG/PROCESS | DEMO_USER | 2026-01-15 08:00:00');
    expect(result.LOGS[0].LOG_NUMBER).toBe('00000000000000000001');
    expect(logs.mock.calls.map(c => c[0])).not.toContain('  2026-01-15 08:00:00');
  });
  test('narrow headers attach the timestamp to the log number and move only context below', async () => {
    setTerminal(50); messageResult('text').LOGS[0].LOG_NUMBER = '00000000000000000001';
    await command.execute(['--messages', '--timezone', 'UTC'], context);
    expect(logs.mock.calls.map(c => c[0])).toContain('  Log 1 | 2026-01-15 08:00:00');
    expect(logs.mock.calls.map(c => c[0])).toContain('    APP_LOG/PROCESS | DEMO_USER');
  });
  test('header fit uses display width rather than Unicode string length', async () => {
    const log = messageResult('text').LOGS[0]; log.OBJECT = '界'.repeat(10);
    const header = `  Log 1 | ${log.OBJECT}/${log.SUBOBJECT} | ${log.USER} | 2026-01-15 08:00:00`;
    setTerminal(header.length);
    await command.execute(['--messages', '--timezone', 'UTC'], context);
    expect(logs.mock.calls.map(c => c[0])).not.toContain(header);
    expect(logs.mock.calls.map(c => c[0])).toContain('    界界界界界界界界界界/PROCESS | DEMO_USER');
  });
  test('wide terminal uses more than 80 columns without premature wrapping', async () => {
    setTerminal(180); const text = '/documents/' + 'working-papers/'.repeat(8);
    messageResult(text);
    await command.execute(['--messages', '--timezone', 'UTC'], context);
    expect(messageLine()).toBe('    ℹ️ 1  ' + text);
    expect(messageLine().length).toBeGreaterThan(80);
  });
  test('60-column path layout matches the spec and preserves all path characters', async () => {
    setTerminal(60);
    const text = 'Path[0]: /documents/projects/annual-review/working-papers/attachments/request-details.xml';
    messageResult(text);
    await command.execute(['--messages', '--timezone', 'UTC'], context);
    const output = messageLine();
    expect(output).toBe('    ℹ️ 1  Path[0]: /documents/projects/annual-review/\n' +
      '          working-papers/attachments/request-details.xml');
    expect(output.split('\n').every(line => line.length <= 60)).toBe(true);
    expect(output.slice(10).replace(/\n {10}/g, '')).toBe(text);
  });
  test('wrapping preserves Unicode graphemes, combining marks and emoji width', async () => {
    setTerminal(16);
    const text = '界界界e\u0301👩‍💻🇩🇪✅界';
    messageResult(text);
    await command.execute(['--messages', '--timezone', 'UTC'], context);
    expect(messageLine()).toBe('    ℹ️ 1  界界界\n          e\u0301👩‍💻🇩🇪\n          ✅界');
  });
  test('stored line breaks, blank lines and spaces survive aligned text output', async () => {
    setTerminal(80); messageResult('first\n\n  indented\n');
    await command.execute(['--messages', '--timezone', 'UTC'], context);
    expect(messageLine()).toBe('    ℹ️ 1  first\n          \n            indented\n          ');
  });
  test('unbroken long text wraps without truncation', async () => {
    setTerminal(16); const text = 'abcdefghijklmno'; messageResult(text);
    await command.execute(['--messages', '--timezone', 'UTC'], context);
    expect(messageLine()).toBe('    ℹ️ 1  abcdef\n          ghijkl\n          mno');
  });
  test.each([[40, false], [undefined, true], [10, true]])('redirected, unknown or unusable width %s/%s does not hard-wrap', async (width, isTTY) => {
    setTerminal(width, isTTY); const text = 'a'.repeat(100) + '\nsecond'; messageResult(text);
    await command.execute(['--messages', '--timezone', 'UTC'], context);
    expect(messageLine()).toBe('    ℹ️ 1  ' + text);
  });
  test('JSON text is unaffected by a narrow terminal', async () => {
    setTerminal(24); messageResult('a'.repeat(100) + '\nsecond');
    await command.execute(['--messages', '--json', '--timezone', 'UTC'], context);
    expect(logs).toHaveBeenCalledTimes(1);
    expect(JSON.parse(logs.mock.calls[0][0])).toEqual(result);
  });
  test('headers-only output shows timestamps and makes optional messages explicit', async () => {
    Object.assign(result, { TOTAL: 1, RETURNED: 1, LOGS: [{ LOG_NUMBER: '00001', OBJECT: 'APP_LOG',
      SUBOBJECT: 'PROCESS', USER: 'DEMO_USER', UTC_TIMESTAMP: '20260115080000' }] });
    await command.execute(['--timezone', 'UTC'], context);
    const output = logs.mock.calls.map(c => c[0]).join('\n');
    expect(output).toContain('Use --messages');
    expect(output).toContain('Log Number');
    expect(output).toContain('  1                     2026-01-15  08:00:00  APP_LOG  PROCESS  DEMO_USER');
    expect(output).not.toContain('00001');
    expect(result.LOGS[0].LOG_NUMBER).toBe('00001');
  });
  test.each([['00000000000000000000', '0'], ['00009007199254740993', '9007199254740993']])(
    'log %s displays as %s without numeric conversion or JSON mutation', async (original, displayed) => {
      messageResult('text').LOGS[0].LOG_NUMBER = original;
      await command.execute(['--messages', '--timezone', 'UTC'], context);
      expect(logs.mock.calls.map(c => c[0])).toContain(`  Log ${displayed} | APP_LOG/PROCESS | DEMO_USER | 2026-01-15 08:00:00`);
      logs.mockClear(); result.MESSAGES_INCLUDED = false;
      await command.execute(['--timezone', 'UTC'], context);
      expect(logs.mock.calls.map(c => c[0])).toContain(`  ${displayed.padEnd(20)}  2026-01-15  08:00:00  APP_LOG  PROCESS  DEMO_USER`);
      logs.mockClear();
      await command.execute(['--json', '--timezone', 'UTC'], context);
      expect(JSON.parse(logs.mock.calls[0][0]).LOGS[0].LOG_NUMBER).toBe(original);
    });
  test('JSON failure removes all partial data and reports a nonzero exit', async () => {
    post.mockResolvedValue({ SUCCESS: false, ERROR: 'Not authorized to read application logs',
      TOTAL: 296, LOGS: [{ secret: 'path' }] });
    await command.execute(['--json'], context);
    expect(JSON.parse(logs.mock.calls[0][0])).toEqual({ SUCCESS: false, COMMAND: 'SLG1',
      MESSAGE: 'Application-log retrieval failed', ERROR: 'Not authorized to read application logs' });
    expect(errors).toHaveBeenCalledWith('Error: Not authorized to read application logs');
    expect(process.exitCode).toBe(1);
  });
  test.each([404, 405])('shared HTTP client statusCode %s produces a clear old-backend error', async statusCode => {
    post.mockRejectedValue({ statusCode, message: `(HTTP ${statusCode}) Not Found`, body: 'unknown route' });
    await command.execute(['--json'], context);
    expect(JSON.parse(logs.mock.calls[0][0]).ERROR).toBe('Installed backend does not support slg1');
    expect(process.exitCode).toBe(1);
  });
  test.each([404, 405])('Axios-shaped HTTP %s still produces a clear error', async status => {
    post.mockRejectedValue({ response: { status, data: { error: 'unknown route' } } });
    await command.execute(['--json'], context);
    expect(JSON.parse(logs.mock.calls[0][0]).ERROR).toBe('Installed backend does not support slg1');
    expect(process.exitCode).toBe(1);
  });
  test('transport failure preserves diagnostics without partial data', async () => {
    post.mockRejectedValue(new Error('Connection failed'));
    await command.execute(['--json'], context);
    expect(JSON.parse(logs.mock.calls[0][0]).ERROR).toBe('Connection failed');
    expect(process.exitCode).toBe(1);
  });
  test('backend wiring remains synchronous and uses read-only BAL loading', () => {
    const read = name => fs.readFileSync(path.join(__dirname, '../../abap', name), 'utf8');
    const backend = read('zcl_abgagt_command_slg1.clas.abap');
    expect(read('zif_abgagt_command.intf.abap')).toContain("gc_slg1 TYPE string VALUE 'SLG1'");
    expect(read('zcl_abgagt_cmd_factory.clas.abap')).toContain("class_name = 'ZCL_ABGAGT_COMMAND_SLG1'");
    expect(read('zcl_abgagt_resource_slg1.clas.abap')).toContain('rs_config-force_sync = abap_true');
    expect(backend).toContain("AUTHORITY-CHECK OBJECT 'S_APPL_LOG'");
    expect(backend).toContain('i_lock_handling = 0');
    expect(backend).toContain("CALL FUNCTION 'BAL_DB_LOAD'");
    expect(backend).not.toMatch(/COMMIT WORK|ROLLBACK WORK|CALL FUNCTION 'BAL_DB_SAVE|CALL FUNCTION 'BAL_DB_DELETE|INSERT bal|UPDATE bal|DELETE FROM bal/i);
  });
});
