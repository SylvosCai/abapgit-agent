'use strict';

const fs = require('fs');
const { getLockWaitTimeout, validateLockWaitTimeout } = require('../../src/config');
const { parseGlobal } = require('../../src/utils/connection-context');
const { AbapHttp } = require('../../src/utils/abap-http');
const { pollForCompletion, completeCommand } = require('../../src/utils/backgroundJobPoller');

const endpoint = '/sap/bc/z_abapgit_agent/pull';
const connection = { host: 'example.test', sapport: 443, user: 'test', password: 'test', client: '100' };

afterEach(() => { jest.restoreAllMocks(); jest.useRealTimers(); });

describe('repository admission settings', () => {
  test('defaults to 300 and resolves CLI over project settings', () => {
    jest.spyOn(fs, 'existsSync').mockReturnValue(false);
    expect(getLockWaitTimeout()).toBe(300);
    fs.existsSync.mockReturnValue(true);
    jest.spyOn(fs, 'readFileSync').mockReturnValue('{"locking":{"waitTimeoutSeconds":900}}');
    expect(getLockWaitTimeout()).toBe(900);
    expect(getLockWaitTimeout(120)).toBe(120);
  });
  test.each([0, 3601, -1, 1.5, '300', null, NaN, Infinity])('rejects invalid setting %s', value => {
    expect(() => validateLockWaitTimeout(value)).toThrow('integer from 1 to 3600');
  });
  test('parses both override forms without passing them to command parsers', () => {
    expect(parseGlobal(['pull', '--lock-wait-timeout', '900', '--files', 'source'])).toEqual({
      args: ['pull', '--files', 'source'], override: undefined, lockWaitTimeoutSeconds: 900
    });
    expect(parseGlobal(['--lock-wait-timeout=1', 'create']).lockWaitTimeoutSeconds).toBe(1);
  });
  test.each([
    ['pull', '--lock-wait-timeout'], ['pull', '--lock-wait-timeout', '0'],
    ['pull', '--lock-wait-timeout', '3601'], ['pull', '--lock-wait-timeout', '1.5'],
    ['pull', '--lock-wait-timeout', 'abc'], ['pull', '--lock-wait-timeout='],
    ['pull', '--lock-wait-timeout=300', '--lock-wait-timeout=600']
  ])('rejects malformed override %s', (...args) => expect(() => parseGlobal(args)).toThrow());
  test.each(['pull', 'import', 'create', 'delete', 'drop'])('sends the effective timeout only on %s', async command => {
    const http = new AbapHttp(connection, { lockWaitTimeoutSeconds: 900 });
    jest.spyOn(http, 'request').mockResolvedValue({ success: true });
    await http.post(`/sap/bc/z_abapgit_agent/${command}`, { url: 'test' }, { headers: { Existing: 'value' } });
    expect(http.request).toHaveBeenLastCalledWith('POST', `/sap/bc/z_abapgit_agent/${command}`, { url: 'test' }, {
      headers: { Existing: 'value', 'X-ABGAGT-Lock-Wait-Seconds': '900' }
    });
    await http.post('/sap/bc/z_abapgit_agent/status', {});
    expect(http.request).toHaveBeenLastCalledWith('POST', '/sap/bc/z_abapgit_agent/status', {}, {});
  });
  test('preserves backend lock error codes without retrying the POST', async () => {
    const http = new AbapHttp(connection);
    http.csrfToken = 'token';
    http._axios.defaults.adapter = jest.fn().mockResolvedValue({
      status: 400, statusText: 'Bad Request', headers: {},
      data: '{"success":false,"code":"REPOSITORY_BUSY","error":"Busy"}'
    });
    await expect(http.post(endpoint, {})).rejects.toMatchObject({ code: 'REPOSITORY_BUSY' });
    expect(http._axios.defaults.adapter).toHaveBeenCalledTimes(1);
  });
});

describe('admission polling', () => {
  test('reports changed messages at the same zero percentage', async () => {
    jest.useFakeTimers();
    const complete = { status: 'completed', result: '{"success":true}' };
    const http = { get: jest.fn()
      .mockResolvedValueOnce({ status: 'running', progress: 0, message: 'Waiting for another repository operation...' })
      .mockResolvedValueOnce({ status: 'running', progress: 0, message: 'Waiting for another repository operation...' })
      .mockResolvedValueOnce({ status: 'running', progress: 0, message: 'Repository lock acquired; starting PULL...' })
      .mockResolvedValue(complete) };
    const onProgress = jest.fn();
    const pending = pollForCompletion(http, endpoint, '123', { onProgress });
    await jest.runAllTimersAsync();
    await pending;
    expect(onProgress).toHaveBeenCalledWith(0, 'Waiting for another repository operation...');
    expect(onProgress).toHaveBeenCalledWith(0, 'Repository lock acquired; starting PULL...');
    expect(onProgress.mock.calls.filter(([, message]) => message.startsWith('Waiting'))).toHaveLength(1);
  });
  test('extends the execution poll budget by admission wait', async () => {
    jest.useFakeTimers();
    const http = { get: jest.fn()
      .mockResolvedValueOnce({ status: 'running' })
      .mockResolvedValueOnce({ status: 'running' })
      .mockResolvedValue({ status: 'completed', result: '{"success":true}' }) };
    const pending = pollForCompletion(http, endpoint, '123', {
      maxAttempts: 1, pollInterval: 1000, lockWaitTimeoutSeconds: 2
    });
    await jest.runAllTimersAsync();
    await expect(pending).resolves.toMatchObject({ status: 'completed' });
  });
  test('timeout identifies the still-running job and never replays a POST', async () => {
    jest.useFakeTimers();
    const http = { get: jest.fn().mockResolvedValue({ status: 'running' }), post: jest.fn() };
    const pending = pollForCompletion(http, endpoint, '123', { maxAttempts: 1, pollInterval: 1000 });
    const assertion = expect(pending).rejects.toMatchObject({ jobNumber: '123', message: expect.stringContaining('may still be running') });
    await jest.runAllTimersAsync();
    await assertion;
    expect(http.post).not.toHaveBeenCalled();
  });
  test('reads native snake-case error diagnostics without replaying a POST', async () => {
    const http = { get: jest.fn().mockResolvedValue({ status: 'error',
      error_message: 'Function call failed; could not find the function ENQUEUE_EZABGAGT_GATE' }),
      post: jest.fn() };
    await expect(pollForCompletion(http, endpoint, '05523100')).rejects.toMatchObject({
      jobNumber: '05523100', message: 'Function call failed; could not find the function ENQUEUE_EZABGAGT_GATE'
    });
    expect(http.post).not.toHaveBeenCalled();
  });
  test('reads native snake-case completion metadata', async () => {
    const http = { get: jest.fn().mockResolvedValue({ status: 'completed', result: '{}',
      started_at: 'start', completed_at: 'end', job_number: '123', job_name: 'JOB' }) };
    await expect(pollForCompletion(http, endpoint, '123')).resolves.toMatchObject({
      startedAt: 'start', completedAt: 'end', jobNumber: '123', jobName: 'JOB'
    });
  });
  test('preserves a terminal admission error code', async () => {
    const http = { get: jest.fn().mockResolvedValue({ status: 'error', errorMessage: 'Repository busy',
      result: '{"success":false,"code":"REPOSITORY_BUSY"}' }) };
    await expect(pollForCompletion(http, endpoint, '123')).rejects.toMatchObject({ code: 'REPOSITORY_BUSY', jobNumber: '123' });
  });
  test('pull JSON mode preserves admission failure and job identity without progress or POST replay', async () => {
    const log = jest.spyOn(console, 'log').mockImplementation(() => {});
    const write = jest.spyOn(process.stdout, 'write').mockImplementation(() => true);
    const http = {
      fetchCsrfToken: jest.fn().mockResolvedValue('csrf'),
      post: jest.fn().mockResolvedValue({ status: 'accepted', jobNumber: '123', lockWaitTimeoutSeconds: 300 }),
      get: jest.fn().mockResolvedValue({ status: 'error', errorMessage: 'Repository busy',
        result: '{"success":false,"code":"REPOSITORY_BUSY"}' })
    };
    const exitCode = process.exitCode;
    try {
      const result = await require('../../src/commands/pull').pull(
        'https://example.test/repo.git', 'main', null, null,
        () => connection, jest.fn(() => http), true, null );
      expect(result).toMatchObject({ success: false, code: 'REPOSITORY_BUSY', jobNumber: '123' });
      expect(process.exitCode).toBe(1);
      expect(http.post).toHaveBeenCalledTimes(1);
      expect(log).toHaveBeenCalledTimes(1);
      expect(JSON.parse(log.mock.calls[0][0])).toEqual(result);
      expect(write).not.toHaveBeenCalled();
    } finally { process.exitCode = exitCode; }
  });
  test('synchronous results are untouched', async () => {
    const result = { success: true };
    const http = { get: jest.fn() };
    expect(await completeCommand(http, endpoint, result)).toBe(result);
    expect(http.get).not.toHaveBeenCalled();
  });
  test('formerly synchronous commands poll their scheduled job once', async () => {
    jest.spyOn(console, 'log').mockImplementation(() => {});
    const write = jest.spyOn(process.stdout, 'write').mockImplementation(() => true);
    const http = { get: jest.fn().mockResolvedValue({ status: 'completed', result: '{"success":true}' }), post: jest.fn() };
    expect(await completeCommand(http, endpoint, { status: 'accepted', jobNumber: '123', lockWaitTimeoutSeconds: 300 })).toEqual({ success: true });
    expect(http.post).not.toHaveBeenCalled();
    expect(write).toHaveBeenLastCalledWith('\n');
  });
  test('scheduled command errors finish the progress line and preserve their code', async () => {
    jest.spyOn(console, 'log').mockImplementation(() => {});
    const write = jest.spyOn(process.stdout, 'write').mockImplementation(() => true);
    const http = { get: jest.fn().mockResolvedValue({ status: 'error', errorMessage: 'Repository busy',
      result: '{"code":"REPOSITORY_BUSY"}' }) };
    await expect(completeCommand(http, endpoint, { status: 'accepted', jobNumber: '123' }))
      .rejects.toMatchObject({ code: 'REPOSITORY_BUSY' });
    expect(write).toHaveBeenLastCalledWith('\n');
  });
});
