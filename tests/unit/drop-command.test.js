/**
 * Unit tests for drop command
 */

jest.mock('fs', () => ({
  existsSync: jest.fn(() => true),
  readFileSync: jest.fn((p) => p.includes('.abapgit-agent.json') ? '{}' : 'mock content')
}));

jest.mock('path', () => ({
  isAbsolute: jest.fn(() => false),
  join: jest.fn((...args) => args.join('/')),
  resolve: jest.fn((...args) => '/' + args.join('/')),
  basename: jest.fn((p) => p.split('/').pop())
}));

const mockExit = jest.spyOn(process, 'exit').mockImplementation((code) => {
  throw new Error(`process.exit(${code})`);
});

describe('Drop Command - objectFromFile helper', () => {
  // Access the internal helper by loading the module
  let dropCommand;
  beforeAll(() => {
    dropCommand = require('../../src/commands/drop');
  });

  test('module has correct name', () => {
    expect(dropCommand.name).toBe('drop');
  });

  test('module requires ABAP config', () => {
    expect(dropCommand.requiresAbapConfig).toBe(true);
  });
});

describe('Drop Command - missing --files', () => {
  let consoleOutput;
  let originalConsoleError;

  beforeEach(() => {
    consoleOutput = [];
    originalConsoleError = console.error;
    console.error = (...args) => consoleOutput.push(args.join(' '));
    jest.resetModules();
  });

  afterEach(() => {
    console.error = originalConsoleError;
  });

  test('exits with error when --files is missing', async () => {
    const dropCommand = require('../../src/commands/drop');
    const mockContext = {
      loadConfig: jest.fn(() => ({})),
      AbapHttp: jest.fn(),
      gitUtils: {},
      getTransport: jest.fn(() => null)
    };

    await expect(dropCommand.execute([], mockContext))
      .rejects.toThrow('process.exit(1)');
    expect(consoleOutput.join('\n')).toMatch(/--files is required/);
  });

  test('exits with error when file does not exist', async () => {
    const fs = require('fs');
    fs.existsSync.mockReturnValue(false);

    const dropCommand = require('../../src/commands/drop');
    const mockContext = {
      loadConfig: jest.fn(() => ({})),
      AbapHttp: jest.fn(),
      gitUtils: {},
      getTransport: jest.fn(() => null)
    };

    await expect(dropCommand.execute(['--files', 'abap/nonexistent.clas.abap'], mockContext))
      .rejects.toThrow('process.exit(1)');
    expect(consoleOutput.join('\n')).toMatch(/file not found/);
  });

  test('exits with error for unrecognized file extension', async () => {
    const fs = require('fs');
    fs.existsSync.mockReturnValue(true);

    const dropCommand = require('../../src/commands/drop');
    const mockContext = {
      loadConfig: jest.fn(() => ({})),
      AbapHttp: jest.fn(),
      gitUtils: {},
      getTransport: jest.fn(() => null)
    };

    await expect(dropCommand.execute(['--files', 'abap/zrap.bdef.abap'], mockContext))
      .rejects.toThrow('process.exit(1)');
    expect(consoleOutput.join('\n')).toMatch(/ABAP source file/);
  });

  test('exits with error for unsupported DTEL type', async () => {
    const fs = require('fs');
    fs.existsSync.mockReturnValue(true);

    const dropCommand = require('../../src/commands/drop');
    const mockContext = {
      loadConfig: jest.fn(() => ({})),
      AbapHttp: jest.fn(),
      gitUtils: {},
      getTransport: jest.fn(() => null)
    };

    await expect(dropCommand.execute(['--files', 'abap/zabgagt_drp_dtel.dtel.xml'], mockContext))
      .rejects.toThrow('process.exit(1)');
    expect(consoleOutput.join('\n')).toMatch(/does not support DTEL/);
    expect(mockContext.loadConfig).not.toHaveBeenCalled();
    expect(mockContext.AbapHttp).not.toHaveBeenCalled();
    expect(mockContext.getTransport).not.toHaveBeenCalled();
  });
});

describe('Drop Command - success response', () => {
  let consoleOutput;
  let originalConsoleLog;
  let originalConsoleError;

  beforeEach(() => {
    consoleOutput = [];
    originalConsoleLog = console.log;
    originalConsoleError = console.error;
    console.log = (...args) => consoleOutput.push(args.join(' '));
    console.error = (...args) => consoleOutput.push(args.join(' '));
    jest.resetModules();
  });

  afterEach(() => {
    console.log = originalConsoleLog;
    console.error = originalConsoleError;
  });

  test('displays success message on successful drop', async () => {
    const fs = require('fs');
    fs.existsSync.mockReturnValue(true);

    const dropCommand = require('../../src/commands/drop');
    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: jest.fn().mockResolvedValue({
          SUCCESS: 'X',
          OBJECT: '/NS/ROOT',
          TYPE: 'BDEF',
          MESSAGE: 'Object deleted successfully'
        })
      })),
      gitUtils: {},
      getTransport: jest.fn(() => null)
    };

    await dropCommand.execute(['--files', 'src/#ns#root.bdef.asbdef'], mockContext);

    const output = consoleOutput.join('\n');
    expect(output).toMatch(/✅/);
    expect(output).toMatch(/\/NS\/ROOT/);
  });

  test('displays error message on failed drop', async () => {
    const fs = require('fs');
    fs.existsSync.mockReturnValue(true);

    const dropCommand = require('../../src/commands/drop');
    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: jest.fn().mockResolvedValue({
          SUCCESS: '',
          ERROR: 'Object ZCL_FOO (CLAS) not found in TADIR'
        })
      })),
      gitUtils: {},
      getTransport: jest.fn(() => null)
    };

    await expect(dropCommand.execute(['--files', 'abap/zcl_foo.clas.abap'], mockContext))
      .rejects.toThrow('process.exit(1)');
    expect(consoleOutput.join('\n')).toMatch(/not found in TADIR/);
  });

  test('--pull triggers pull command after successful drop', async () => {
    const fs = require('fs');
    fs.existsSync.mockReturnValue(true);

    // Mock the pull module
    const mockPull = jest.fn().mockResolvedValue({ success: 'X' });
    jest.doMock('../../src/commands/pull', () => ({
      pull: mockPull
    }));

    const dropCommand = require('../../src/commands/drop');
    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: jest.fn().mockResolvedValue({
          SUCCESS: 'X',
          OBJECT: 'ZCL_FOO',
          TYPE: 'CLAS',
          MESSAGE: 'Object deleted successfully'
        })
      })),
      gitUtils: {
        getRemoteUrl: jest.fn(() => 'https://github.com/test/repo.git'),
        getBranch: jest.fn(() => 'main')
      },
      getTransport: jest.fn(() => null)
    };

    await dropCommand.execute(['--files', 'abap/zcl_foo.clas.abap', '--pull'], mockContext);

    expect(mockPull).toHaveBeenCalledWith(
      'https://github.com/test/repo.git',
      'main',
      ['abap/zcl_foo.clas.abap'],
      null,
      expect.any(Function),
      expect.any(Function),
      false, undefined, 'abort', false, false, false, undefined
    );
  });

  test('accepts ENHO XML file (.enho.xml) without unrecognized-extension error', async () => {
    const fs = require('fs');
    fs.existsSync.mockReturnValue(true);

    const dropCommand = require('../../src/commands/drop');
    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: jest.fn().mockResolvedValue({
          SUCCESS: 'X',
          OBJECT: 'ZFOO_ENH',
          TYPE: 'ENHO',
          MESSAGE: 'Object deleted successfully'
        })
      })),
      gitUtils: {},
      getTransport: jest.fn(() => null)
    };

    await dropCommand.execute(['--files', 'abap/zfoo_enh.enho.xml'], mockContext);
    expect(mockContext.AbapHttp.mock.results[0].value.post).toHaveBeenCalledWith(
      '/sap/bc/z_abapgit_agent/drop', { file: 'abap/zfoo_enh.enho.xml' }, { csrfToken: 'token123' });
    expect(consoleOutput.join('\n')).toMatch(/✅/);
  });

  test('accepts ENHO hash source file (.enho.<hash>.abap)', async () => {
    const fs = require('fs');
    fs.existsSync.mockReturnValue(true);

    const dropCommand = require('../../src/commands/drop');
    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: jest.fn().mockResolvedValue({
          SUCCESS: 'X',
          OBJECT: 'ZFOO_ENH',
          TYPE: 'ENHO',
          MESSAGE: 'Object deleted successfully'
        })
      })),
      gitUtils: {},
      getTransport: jest.fn(() => null)
    };

    await dropCommand.execute(['--files', 'abap/zfoo_enh.enho.d639f45c.abap'], mockContext);
    expect(mockContext.AbapHttp.mock.results[0].value.post).toHaveBeenCalledWith(
      '/sap/bc/z_abapgit_agent/drop', { file: 'abap/zfoo_enh.enho.d639f45c.abap' }, { csrfToken: 'token123' });
    expect(consoleOutput.join('\n')).toMatch(/✅/);
  });

  test('accepts DCLS source file (.dcls.asdcls)', async () => {
    const fs = require('fs');
    fs.existsSync.mockReturnValue(true);

    const dropCommand = require('../../src/commands/drop');
    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: jest.fn().mockResolvedValue({
          SUCCESS: 'X',
          OBJECT: 'ZC_MY_ROLE',
          TYPE: 'DCLS',
          MESSAGE: 'Object deleted successfully'
        })
      })),
      gitUtils: {},
      getTransport: jest.fn(() => null)
    };

    await dropCommand.execute(['--files', 'abap/zc_my_role.dcls.asdcls'], mockContext);
    expect(mockContext.AbapHttp.mock.results[0].value.post).toHaveBeenCalledWith(
      '/sap/bc/z_abapgit_agent/drop', { file: 'abap/zc_my_role.dcls.asdcls' }, { csrfToken: 'token123' });
    expect(consoleOutput.join('\n')).toMatch(/✅/);
  });

  test.each(['bdef', 'srvd', 'ddlx'])('rejects %s XML --pull before loading config or sending DROP', async (type) => {
    require('fs').existsSync.mockReturnValue(true);
    const ctx = { loadConfig: jest.fn(), AbapHttp: jest.fn(), gitUtils: {}, getTransport: jest.fn() };
    await expect(require('../../src/commands/drop').execute(['--files', `src/zrap.${type}.xml`, '--pull'], ctx))
      .rejects.toThrow('process.exit(1)');
    expect(consoleOutput.join('\n')).toContain('No object was deleted');
    expect(ctx.loadConfig).not.toHaveBeenCalled();
    expect(ctx.AbapHttp).not.toHaveBeenCalled();
    expect(ctx.getTransport).not.toHaveBeenCalled();
  });
});
