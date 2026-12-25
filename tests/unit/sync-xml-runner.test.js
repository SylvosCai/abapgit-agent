jest.mock('child_process', () => ({ execSync: jest.fn() }));
jest.mock('fs', () => ({
  existsSync: jest.fn(),
  readFileSync: jest.fn(),
  writeFileSync: jest.fn(),
  copyFileSync: jest.fn(),
  rmSync: jest.fn(),
  mkdtempSync: jest.fn(() => '/mock-sync-clone')
}));
jest.mock('../integration/test-repos', () => ({
  getTestRepoUrl: jest.fn(() => 'https://example.com/pull-test.git')
}));
jest.mock('../integration/git-helpers', () => ({ gitExec: jest.fn() }));

const { execSync } = require('child_process');
const fs = require('fs');
const { runSyncXmlTests, _cleanupBranch } = require('../integration/sync-xml-runner');
const { gitExec } = require('../integration/git-helpers');
const START = 'a'.repeat(40);
const OTHER = 'c'.repeat(40);
const ref = 'refs/heads/feature/sync-xml-test';

const printers = {
  printSubHeader: jest.fn(), printInfo: jest.fn(),
  printSuccess: jest.fn(), printError: jest.fn(),
  colorize: (_color, text) => text
};

beforeEach(() => {
  jest.clearAllMocks();
  fs.existsSync.mockReturnValue(true);
  fs.readFileSync.mockReturnValue('    <EXPOSURE>2</EXPOSURE>');
  gitExec.mockImplementation(command => command.includes('ls-remote') ? `${START}\t${ref}\n` : '');
  execSync.mockImplementation(command => command.startsWith('node ')
    ? 'Pull completed' : command.includes('rev-parse HEAD') ? START : '');
});

test('unexpected test errors still run verified branch cleanup', () => {
  execSync.mockImplementation(command => {
    if (command === 'git status --porcelain') throw new Error('unexpected test failure');
    return command.startsWith('node ') ? 'Pull completed' : command.includes('rev-parse HEAD') ? START : '';
  });
  const result = runSyncXmlTests('/mock-repo', printers);
  expect(result.success).toBe(false);
  expect(result.results).toContainEqual({ name: 'sync-xml runner execution', passed: false });
  expect(result.results).toContainEqual({ name: 'sync-xml restores starting fixture SHA', passed: true });
  expect(fs.rmSync).toHaveBeenCalledWith('/mock-sync-clone', { recursive: true, force: true });
});

test('cleanup refusal is retained as a failed test result', () => {
  let racing = false;
  gitExec.mockImplementation(command => command.includes('ls-remote') ? `${racing ? OTHER : START}\t${ref}\n` : '');
  execSync.mockImplementation(command => {
    if (command === 'git status --porcelain') {
      racing = true;
      throw new Error('unexpected test failure');
    }
    return command.startsWith('node ') ? 'Pull completed' : command.includes('rev-parse HEAD') ? START : '';
  });
  const result = runSyncXmlTests('/mock-repo', printers);
  expect(result.success).toBe(false);
  expect(result.results).toContainEqual({ name: 'sync-xml restores starting fixture SHA', passed: false });
  expect(printers.printError).toHaveBeenCalledWith(expect.stringContaining('another writer'));
});

test('writes nonzero DDIC bounds for every nonempty DTEL label', () => {
  runSyncXmlTests('/mock-repo', printers);
  const writes = fs.writeFileSync.mock.calls.filter(([file]) =>
    file.endsWith('zabgagt_xo_dtel.dtel.xml'));
  expect(writes.length).toBeGreaterThan(0);
  for (const [, xml] of writes) {
    for (const [limit, label, maximum] of [
      ['HEADLEN', 'REPTEXT', 55], ['SCRLEN1', 'SCRTEXT_S', 10],
      ['SCRLEN2', 'SCRTEXT_M', 20], ['SCRLEN3', 'SCRTEXT_L', 40]
    ]) {
      const bound = Number(xml.match(new RegExp(`<${limit}>(.*?)</${limit}>`))[1]);
      const text = xml.match(new RegExp(`<${label}>(.*?)</${label}>`))[1];
      expect(bound).toBe(maximum);
      expect(text.length).toBeLessThanOrEqual(bound);
    }
    expect(xml).toContain('<PARAMID>BUK</PARAMID>');
  }
});

test('prints the complete failing pull response, including trailing diagnostics', () => {
  const stdout = 'Request failed\nUntrusted conflict baseline for DTEL TEST\n';
  const stderr = 'Additional server detail\n';
  execSync.mockImplementation(command => {
    if (command.startsWith('node ')) {
      throw Object.assign(new Error('pull failed'), { status: 1, stdout, stderr });
    }
    return command.includes('rev-parse HEAD') ? START : '';
  });
  const errorOutput = jest.spyOn(console, 'error').mockImplementation(() => {});
  try {
    const result = runSyncXmlTests('/mock-repo', printers);
    expect(result.success).toBe(false);
    expect(errorOutput).toHaveBeenCalledWith((stdout + stderr).trim());
  } finally {
    errorOutput.mockRestore();
  }
});
