/**
 * Unit tests for pull command in CLI
 * Tests the CLI parsing, file handling, and request building
 */

const verifiers = require('../helpers/output-verifiers');

// Mock fs module
jest.mock('fs', () => ({
  existsSync: jest.fn(() => true),
  readFileSync: jest.fn((p) => p.includes('.abapgit-agent.json') ? '{}' : 'mock content')
}));

// Mock path module
jest.mock('path', () => ({
  isAbsolute: jest.fn(() => false),
  join: jest.fn((...args) => args.join('/')),
  resolve: jest.fn((...args) => '/' + args.join('/')),
  basename: jest.fn((p) => p.split('/').pop())
}));

// Mock format-error so we can verify printHttpError is called correctly
jest.mock('../../src/utils/format-error', () => ({
  printHttpError: jest.fn()
}));

// Mock transport-selector for transport_required tests
jest.mock('../../src/utils/transport-selector', () => ({
  selectTransport: jest.fn(),
  isNonInteractive: jest.fn(() => false),
  _getTransportHookConfig: jest.fn(() => null),
  interactivePicker: jest.fn(() => Promise.resolve(null))
}));

// Mock process.exit
const mockExit = jest.spyOn(process, 'exit').mockImplementation((code) => {
  throw new Error(`process.exit(${code})`);
});

describe('Pull Command - Logic Tests', () => {
  describe('File parsing', () => {
    test('parses class file correctly', () => {
      const file = 'src/zcl_my_class.clas.abap';
      const baseName = file.split('/').pop();

      expect(baseName).toBe('zcl_my_class.clas.abap');
      expect(baseName.includes('.clas.')).toBe(true);
    });

    test('parses interface file correctly', () => {
      const file = 'src/zif_my_interface.intf.abap';
      const baseName = file.split('/').pop();

      expect(baseName.includes('.intf.')).toBe(true);
    });

    test('handles file paths with subdirectories', () => {
      const file = 'src/subfolder/zcl_test.clas.abap';
      const baseName = file.split('/').pop();

      expect(baseName).toBe('zcl_test.clas.abap');
    });

    test('handles comma-separated file list', () => {
      const filesArg = 'src/zcl_class1.clas.abap,src/zcl_class2.clas.abap';
      const files = filesArg.split(',').map(f => f.trim());

      expect(files.length).toBe(2);
      expect(files[0]).toBe('src/zcl_class1.clas.abap');
      expect(files[1]).toBe('src/zcl_class2.clas.abap');
    });
  });

  // Helper that mirrors the --files validation in pull.js
  function findNonSourceFiles(files) {
    const ABAP_SOURCE_EXTS = new Set(['abap', 'asddls', 'asdcls']);
    const isXmlOnlyObject = (f) => {
      const base = f.split('/').pop();
      const parts = base.split('.');
      return parts.length === 3 && parts[0].length > 0 && parts[2].toLowerCase() === 'xml';
    };
    return files.filter(f => {
      const base = f.split('/').pop();
      const parts = base.split('.');
      const ext = parts[parts.length - 1].toLowerCase();
      if (ABAP_SOURCE_EXTS.has(ext)) return false;
      if (isXmlOnlyObject(f)) return false;
      return true;
    });
  }

  describe('Non-source file rejection', () => {
    test('accepts .clas.abap files', () => {
      expect(findNonSourceFiles(['src/zcl_my_class.clas.abap'])).toHaveLength(0);
    });

    test('accepts .intf.abap files', () => {
      expect(findNonSourceFiles(['zif_my_intf.intf.abap'])).toHaveLength(0);
    });

    test('accepts .ddls.asddls files', () => {
      expect(findNonSourceFiles(['zc_my_view.ddls.asddls'])).toHaveLength(0);
    });

    test('accepts .dcls.asdcls files', () => {
      expect(findNonSourceFiles(['zc_my_acl.dcls.asdcls'])).toHaveLength(0);
      expect(findNonSourceFiles(['src/aud_main/zc_my_acl.dcls.asdcls'])).toHaveLength(0);
    });

    test('accepts .testclasses.abap files', () => {
      expect(findNonSourceFiles(['zcl_foo.clas.testclasses.abap'])).toHaveLength(0);
    });

    test('accepts .tabl.xml files (XML-only objects)', () => {
      expect(findNonSourceFiles(['abap/ztable.tabl.xml'])).toHaveLength(0);
    });

    test('accepts .dtel.xml files (XML-only objects)', () => {
      expect(findNonSourceFiles(['zdtel.dtel.xml'])).toHaveLength(0);
    });

    test('accepts .clas.xml files (companion XML — abapGit handles them)', () => {
      expect(findNonSourceFiles(['abap/zcl_abgagt_agent.clas.xml'])).toHaveLength(0);
    });

    test('accepts .intf.xml files (companion XML — abapGit handles them)', () => {
      expect(findNonSourceFiles(['zif_foo.intf.xml'])).toHaveLength(0);
    });

    test('rejects files with only one dot-segment', () => {
      expect(findNonSourceFiles(['zcl_foo.txt'])).toHaveLength(1);
    });

    test('rejects mixed list — flags only the invalid file', () => {
      const bad = findNonSourceFiles([
        'src/zcl_good.clas.abap',
        'zcl_foo.txt',  // unknown extension — invalid
      ]);
      expect(bad).toHaveLength(1);
      expect(bad[0]).toBe('zcl_foo.txt');
    });

    test('accepts mixed list of source and XML-only object files', () => {
      expect(findNonSourceFiles([
        'src/zcl_good.clas.abap',
        'abap/ztable.tabl.xml',
        'zdtel.dtel.xml',
      ])).toHaveLength(0);
    });

    test('accepts a list where every file is a valid source file', () => {
      expect(findNonSourceFiles([
        'src/zcl_a.clas.abap',
        'src/zif_b.intf.abap',
        'src/zc_c.ddls.asddls',
      ])).toHaveLength(0);
    });

    test('accepts ENHO hash source file (.enho.<hash>.abap)', () => {
      expect(findNonSourceFiles(['src/zcl_foo.enho.28bbfe2f.abap'])).toHaveLength(0);
    });

    test('accepts ENHO XML metadata file (.enho.xml)', () => {
      expect(findNonSourceFiles(['src/zcl_foo.enho.xml'])).toHaveLength(0);
    });

    test('accepts mixed list with ENHO and regular files', () => {
      expect(findNonSourceFiles([
        'src/zcl_foo.clas.abap',
        'src/zcl_bar.enho.28bbfe2f.abap',
        'src/zcl_bar.enho.668ab52c.abap',
        'src/zcl_bar.enho.xml',
      ])).toHaveLength(0);
    });
  });

  describe('Object type detection', () => {
    function extractObjectInfo(fileName) {
      // Extract object type from filename pattern: name.type.abap
      const match = fileName.match(/\.(\w+)\.abap$/);
      const type = match ? match[1].toUpperCase() : null;
      const objectName = fileName.split('.')[0].toUpperCase();
      return { type, objectName };
    }

    test('extracts object type from class file', () => {
      const fileName = 'zcl_my_class.clas.abap';
      const { type, objectName } = extractObjectInfo(fileName);

      expect(type).toBe('CLAS');
      expect(objectName).toBe('ZCL_MY_CLASS');
    });

    test('extracts object type from interface file', () => {
      const fileName = 'zif_my_interface.intf.abap';
      const { type, objectName } = extractObjectInfo(fileName);

      expect(type).toBe('INTF');
      expect(objectName).toBe('ZIF_MY_INTERFACE');
    });

    test('extracts object name from filename', () => {
      const fileName = 'zcl_my_class.clas.abap';
      const objectName = fileName.split('.')[0].toUpperCase();

      expect(objectName).toBe('ZCL_MY_CLASS');
    });
  });

  describe('Branch and URL handling', () => {
    test('uses default branch if not specified', () => {
      const args = ['pull', '--files', 'src/zcl_test.clas.abap'];
      const branchIndex = args.indexOf('--branch');
      const branch = branchIndex !== -1 ? args[branchIndex + 1] : null;

      expect(branch).toBeNull();
    });

    test('uses specified branch', () => {
      const args = ['pull', '--files', 'src/zcl_test.clas.abap', '--branch', 'develop'];
      const branchIndex = args.indexOf('--branch');
      const branch = branchIndex !== -1 ? args[branchIndex + 1] : null;

      expect(branch).toBe('develop');
    });

    test('uses specified URL', () => {
      const args = ['pull', '--url', 'https://github.com/test/repo.git'];
      const urlIndex = args.indexOf('--url');
      const url = urlIndex !== -1 ? args[urlIndex + 1] : null;

      expect(url).toBe('https://github.com/test/repo.git');
    });

    test('uses specified transport', () => {
      const args = ['pull', '--transport', 'DEVK900001'];
      const transportIndex = args.indexOf('--transport');
      const transport = transportIndex !== -1 ? args[transportIndex + 1] : null;

      expect(transport).toBe('DEVK900001');
    });
  });

  describe('Request building', () => {
    test('builds request with files', () => {
      const files = ['src/zcl_class1.clas.abap', 'src/zcl_class2.clas.abap'];
      const objects = files.map(f => {
        const baseName = f.split('/').pop();
        const match = baseName.match(/\.(\w+)\.abap$/);
        return {
          obj_type: match ? match[1].toUpperCase() : null,
          obj_name: baseName.split('.')[0].toUpperCase()
        };
      });

      expect(objects.length).toBe(2);
      expect(objects[0].obj_type).toBe('CLAS');
      expect(objects[0].obj_name).toBe('ZCL_CLASS1');
    });

    test('builds request with URL and branch', () => {
      const request = {
        url: 'https://github.com/test/repo.git',
        branch: 'develop'
      };

      expect(request.url).toBe('https://github.com/test/repo.git');
      expect(request.branch).toBe('develop');
    });

    test('builds request with transport', () => {
      const request = {
        transport: 'DEVK900001'
      };

      expect(request.transport).toBe('DEVK900001');
    });
  });

  describe('Response handling', () => {
    test('handles successful response', () => {
      const response = {
        success: 'X',
        message: 'Pull completed successfully',
        activated_objects: [
          { obj_type: 'CLAS', obj_name: 'ZCL_TEST' }
        ]
      };

      const success = response.success === 'X' || response.SUCCESS === 'X';
      const activatedObjects = response.activated_objects || response.ACTIVATED_OBJECTS || [];

      expect(success).toBe(true);
      expect(activatedObjects.length).toBe(1);
    });

    test('handles failed response', () => {
      const response = {
        success: '',
        message: 'Pull failed',
        errors: ['Syntax error in ZCL_TEST']
      };

      const success = response.success === 'X' || response.SUCCESS === 'X';
      const errors = response.errors || response.ERRORS || [];

      expect(success).toBe(false);
      expect(errors.length).toBeGreaterThan(0);
    });

    test('handles response with warnings', () => {
      const response = {
        success: 'X',
        message: 'Pull completed with warnings',
        warnings: ['Warning in ZCL_TEST']
      };

      const warnings = response.warnings || response.WARNINGS || [];

      expect(warnings).toBeDefined();
    });
  });

  describe('Multiple files handling', () => {
    test('handles pulling multiple files', () => {
      const files = [
        'src/zcl_class1.clas.abap',
        'src/zcl_class2.clas.abap',
        'src/zif_interface.intf.abap'
      ];

      expect(files.length).toBe(3);
      expect(files.every(f => f.includes('.abap'))).toBe(true);
    });

    test('validates all files have valid extensions', () => {
      const files = [
        'src/zcl_class.clas.abap',
        'src/zif_intf.intf.abap',
        'src/ztest.prog.abap'
      ];

      const validExtensions = ['.clas.abap', '.intf.abap', '.prog.abap', '.ddls.asddls', '.dcls.asdcls'];
      const allValid = files.every(f =>
        validExtensions.some(ext => f.endsWith(ext))
      );

      expect(allValid).toBe(true);
    });
  });
});

describe('Pull Command - CLI Output Format', () => {
  let consoleOutput;
  let originalConsoleLog;
  let originalConsoleError;

  beforeEach(() => {
    consoleOutput = [];
    originalConsoleLog = console.log;
    originalConsoleError = console.error;
    console.log = (...args) => consoleOutput.push(args.join(' '));
    console.error = (...args) => consoleOutput.push(args.join(' '));
  });

  afterEach(() => {
    console.log = originalConsoleLog;
    console.error = originalConsoleError;
  });

  test('output matches spec format for successful pull', async () => {
    const pullCommand = require('../../src/commands/pull');

    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: jest.fn().mockResolvedValue({
          success: 'X',
          message: 'Pull completed successfully',
          
          activated_objects: [
            { obj_type: 'CLAS', obj_name: 'ZCL_MY_CLASS' },
            { obj_type: 'INTF', obj_name: 'ZIF_MY_INTERFACE' }
          ],
          failed_objects: [],
          pull_log: [
            { icon: '✅', object: 'CLAS ZCL_MY_CLASS', message: 'Activated successfully' },
            { icon: '✅', object: 'INTF ZIF_MY_INTERFACE', message: 'Activated successfully' }
          ]
        })
      })),
      gitUtils: {
        getBranch: jest.fn(() => 'master'),
        getRemoteUrl: jest.fn(() => 'https://github.com/test/repo.git')
      },
      getTransport: jest.fn(() => null),
      getSafeguards: jest.fn(() => ({ requireFilesForPull: false, disablePull: false, reason: null })),
      getConflictSettings: jest.fn(() => ({ mode: 'abort', reason: null }))
    };

    await pullCommand.execute(['--files', 'zcl_my_class.clas.abap,zif_my_interface.intf.abap'], mockContext);

    const output = consoleOutput.join('\n');

    // Check pull command output elements
    expect(output).toMatch(/✅/); // Success icon
    expect(output).toMatch(/Pull completed/i);
  });

  test('output shows failed objects when pull has errors', async () => {
    const pullCommand = require('../../src/commands/pull');

    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: jest.fn().mockResolvedValue({
          success: '',
          message: '1 object(s) failed activation',
          
          activated_objects: [
            { obj_type: 'INTF', obj_name: 'ZIF_MY_INTERFACE' }
          ],
          failed_objects: [
            { obj_type: 'CLAS', obj_name: 'ZCL_MY_CLASS', error: 'Syntax error on line 10' }
          ],
          pull_log: [
            { icon: '❌', object: 'CLAS ZCL_MY_CLASS', message: 'Syntax error' },
            { icon: '✅', object: 'INTF ZIF_MY_INTERFACE', message: 'Activated' }
          ]
        })
      })),
      gitUtils: {
        getBranch: jest.fn(() => 'master'),
        getRemoteUrl: jest.fn(() => 'https://github.com/test/repo.git')
      },
      getTransport: jest.fn(() => null),
      getSafeguards: jest.fn(() => ({ requireFilesForPull: false, disablePull: false, reason: null })),
      getConflictSettings: jest.fn(() => ({ mode: 'abort', reason: null }))
    };

    await expect(
      pullCommand.execute(['--files', 'zcl_my_class.clas.abap,zif_my_interface.intf.abap'], mockContext)
    ).rejects.toThrow('1 object(s) failed activation');

    const output = consoleOutput.join('\n');

    expect(output).toMatch(/❌/); // Error icon
    expect(output).toMatch(/failed/i);
    expect(output).toMatch(/Failed Objects/i);
  });

  test('output shows job ID and branch', async () => {
    const pullCommand = require('../../src/commands/pull');

    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: jest.fn().mockResolvedValue({
          success: 'X',
          message: 'Pull completed',
          
          activated_objects: [
            { obj_type: 'CLAS', obj_name: 'ZCL_MY_CLASS' }
          ],
          failed_objects: [],
          pull_log: [
            { icon: '📥', object: 'CLAS ZCL_MY_CLASS', message: 'Pulling from repository' },
            { icon: '🔨', object: 'CLAS ZCL_MY_CLASS', message: 'Activating object' },
            { icon: '✅', object: 'CLAS ZCL_MY_CLASS', message: 'Activated successfully' }
          ]
        })
      })),
      gitUtils: {
        getBranch: jest.fn(() => 'develop'),
        getRemoteUrl: jest.fn(() => 'https://github.com/test/repo.git')
      },
      getTransport: jest.fn(() => null),
      getSafeguards: jest.fn(() => ({ requireFilesForPull: false, disablePull: false, reason: null })),
      getConflictSettings: jest.fn(() => ({ mode: 'abort', reason: null }))
    };

    await pullCommand.execute(['--files', 'zcl_my_class.clas.abap'], mockContext);

    const output = consoleOutput.join('\n');

    expect(output).toMatch(/Branch: develop/i);
    expect(output).toMatch(/Starting pull/i);
  });

  test('JSON output mode suppresses progress messages', async () => {
    const pullCommand = require('../../src/commands/pull');

    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: jest.fn().mockResolvedValue({
          SUCCESS: 'X',
          JOB_ID: 'CAIS20260301120000',
          MESSAGE: 'Pull completed successfully',
          ACTIVATED_COUNT: 1,
          FAILED_COUNT: 0,
          ACTIVATED_OBJECTS: [
            { OBJ_TYPE: 'CLAS', OBJ_NAME: 'ZCL_MY_CLASS' }
          ]
        })
      })),
      gitUtils: {
        getBranch: jest.fn(() => 'master'),
        getRemoteUrl: jest.fn(() => 'https://github.com/test/repo.git')
      },
      getTransport: jest.fn(() => null),
      getSafeguards: jest.fn(() => ({ requireFilesForPull: false, disablePull: false, reason: null })),
      getConflictSettings: jest.fn(() => ({ mode: 'abort', reason: null }))
    };

    await pullCommand.execute(['--files', 'zcl_my_class.clas.abap', '--json'], mockContext);

    const output = consoleOutput.join('\n');

    // JSON mode should NOT show progress messages
    expect(output).not.toMatch(/🚀/);
    expect(output).not.toMatch(/Starting pull/i);
    expect(output).not.toMatch(/Branch:/i);

    // Should only contain JSON
    expect(() => JSON.parse(output)).not.toThrow();
    const parsed = JSON.parse(output);
    expect(parsed.SUCCESS).toBe('X');
    expect(parsed.JOB_ID).toBe('CAIS20260301120000');
  });

  test('JSON output mode returns complete result object', async () => {
    const pullCommand = require('../../src/commands/pull');

    const mockResult = {
      SUCCESS: 'X',
      JOB_ID: 'CAIS20260301120000',
      MESSAGE: 'Pull completed successfully',
      ACTIVATED_COUNT: 2,
      FAILED_COUNT: 0,
      ACTIVATED_OBJECTS: [
        { OBJ_TYPE: 'CLAS', OBJ_NAME: 'ZCL_CLASS1' },
        { OBJ_TYPE: 'INTF', OBJ_NAME: 'ZIF_INTERFACE' }
      ],
      LOG_MESSAGES: [
        { TYPE: 'S', OBJ_TYPE: 'CLAS', OBJ_NAME: 'ZCL_CLASS1', TEXT: 'Activated' },
        { TYPE: 'S', OBJ_TYPE: 'INTF', OBJ_NAME: 'ZIF_INTERFACE', TEXT: 'Activated' }
      ]
    };

    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: jest.fn().mockResolvedValue(mockResult)
      })),
      gitUtils: {
        getBranch: jest.fn(() => 'master'),
        getRemoteUrl: jest.fn(() => 'https://github.com/test/repo.git')
      },
      getTransport: jest.fn(() => null),
      getSafeguards: jest.fn(() => ({ requireFilesForPull: false, disablePull: false, reason: null })),
      getConflictSettings: jest.fn(() => ({ mode: 'abort', reason: null }))
    };

    await pullCommand.execute(['--files', 'zcl_class1.clas.abap', '--json'], mockContext);

    const output = consoleOutput.join('\n');
    const parsed = JSON.parse(output);

    // Verify all expected fields are present
    expect(parsed.SUCCESS).toBe('X');
    expect(parsed.ACTIVATED_COUNT).toBe(2);
    expect(parsed.FAILED_COUNT).toBe(0);
    expect(parsed.ACTIVATED_OBJECTS).toHaveLength(2);
    expect(parsed.LOG_MESSAGES).toHaveLength(2);
  });

  test('shows error (not "already active") when message contains HTTP/SSL error', async () => {
    jest.resetModules();
    const pullCommand = require('../../src/commands/pull');

    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: jest.fn().mockResolvedValue({
          success: '',
          message: 'HTTP error 421 occurred: SSL handshake with github.tools.sap:443 failed after 16ms: SSSLERR_PEER_CERT_UNTRUSTED (-102)',
          activated_count: 0,
          failed_count: 0,
          log_messages: [],
          activated_objects: [],
          failed_objects: []
        })
      }))
    };

    await expect(
      pullCommand.pull('https://github.tools.sap/test/repo.git', 'main', null, null,
        mockContext.loadConfig, mockContext.AbapHttp, false)
    ).rejects.toThrow();

    expect(consoleOutput.join('\n')).not.toContain('already active');
    expect(consoleOutput.join('\n')).toContain('SSL');
  });

  test('shows "already active" when message is "Activation cancelled"', async () => {
    jest.resetModules();
    const pullCommand = require('../../src/commands/pull');

    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: jest.fn().mockResolvedValue({
          success: '',
          message: 'Activation cancelled',
          activated_count: 0,
          failed_count: 0,
          log_messages: [],
          activated_objects: [],
          failed_objects: []
        })
      }))
    };

    await pullCommand.pull('https://github.tools.sap/test/repo.git', 'main', null, null,
      mockContext.loadConfig, mockContext.AbapHttp, false);

    expect(consoleOutput.join('\n')).toContain('already active');
  });

  test('warns when success=X but ACTIVATED_COUNT=0 and --files was specified', async () => {
    jest.resetModules();
    const pullCommand = require('../../src/commands/pull');

    const consoleWarnOutput = [];
    const originalWarn = console.warn;
    console.warn = jest.fn((...args) => consoleWarnOutput.push(args.join(' ')));

    const mockPost = jest.fn().mockResolvedValue({
      success: 'X',
      message: 'Pull completed successfully',
      activated_count: 0,
      failed_count: 0,
      log_messages: [],
      activated_objects: [],
      failed_objects: []
    });

    await pullCommand.pull(
      'https://github.com/test/repo.git', 'main',
      ['src/zcl_foo.clas.abap'], null,
      jest.fn(() => ({ host: 'test', port: 443 })),
      jest.fn().mockImplementation(() => ({ fetchCsrfToken: jest.fn().mockResolvedValue('token'), post: mockPost })),
      false
    );

    console.warn = originalWarn;
    expect(consoleWarnOutput.join('\n')).toMatch(/ACTIVATED_COUNT: 0/);
    expect(consoleWarnOutput.join('\n')).toMatch(/git log origin/);
  });

  test('does not warn about ACTIVATED_COUNT=0 when no --files specified', async () => {
    jest.resetModules();
    const pullCommand = require('../../src/commands/pull');

    const consoleWarnOutput = [];
    const originalWarn = console.warn;
    console.warn = jest.fn((...args) => consoleWarnOutput.push(args.join(' ')));

    const mockPost = jest.fn().mockResolvedValue({
      success: 'X',
      message: 'Pull completed successfully',
      activated_count: 0,
      failed_count: 0,
      log_messages: [],
      activated_objects: [],
      failed_objects: []
    });

    await pullCommand.pull(
      'https://github.com/test/repo.git', 'main',
      null, null,
      jest.fn(() => ({ host: 'test', port: 443 })),
      jest.fn().mockImplementation(() => ({ fetchCsrfToken: jest.fn().mockResolvedValue('token'), post: mockPost })),
      false
    );

    console.warn = originalWarn;
    expect(consoleWarnOutput.join('\n')).not.toMatch(/ACTIVATED_COUNT: 0/);
  });
});

describe('Pull Command - Safeguard Validation', () => {
  let consoleOutput = [];
  let consoleErrorOutput = [];
  const originalConsoleLog = console.log;
  const originalConsoleError = console.error;

  beforeEach(() => {
    consoleOutput = [];
    consoleErrorOutput = [];
    console.log = jest.fn((...args) => consoleOutput.push(args.join(' ')));
    console.error = jest.fn((...args) => consoleErrorOutput.push(args.join(' ')));
    jest.clearAllMocks();
  });

  afterEach(() => {
    console.log = originalConsoleLog;
    console.error = originalConsoleError;
  });

  test('rejects pull without --files when requireFilesForPull is true', async () => {
    const pullCommand = require('../../src/commands/pull');

    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      getSafeguards: jest.fn(() => ({
        requireFilesForPull: true,
        disablePull: false,
        reason: 'Large project with 500+ objects'
      })),
      AbapHttp: jest.fn(),
      gitUtils: {
        getBranch: jest.fn(() => 'master'),
        getRemoteUrl: jest.fn(() => 'https://github.com/test/repo.git')
      },
      getTransport: jest.fn(() => null),
      getConflictSettings: jest.fn(() => ({ mode: 'abort', reason: null }))
    };

    await expect(async () => {
      await pullCommand.execute([], mockContext);
    }).rejects.toThrow('process.exit(1)');

    const errorOutput = consoleErrorOutput.join('\n');
    expect(errorOutput).toMatch(/--files parameter is required/);
    expect(errorOutput).toMatch(/Large project with 500\+ objects/);
    expect(errorOutput).toMatch(/\.abapgit-agent\.json/);
  });

  test('allows pull with --files when requireFilesForPull is true', async () => {
    const pullCommand = require('../../src/commands/pull');

    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      getSafeguards: jest.fn(() => ({
        requireFilesForPull: true,
        disablePull: false,
        reason: null
      })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: jest.fn().mockResolvedValue({
          success: 'X',
          message: 'Success'
        })
      })),
      gitUtils: {
        getBranch: jest.fn(() => 'master'),
        getRemoteUrl: jest.fn(() => 'https://github.com/test/repo.git')
      },
      getTransport: jest.fn(() => null),
      getConflictSettings: jest.fn(() => ({ mode: 'abort', reason: null }))
    };

    // Should NOT throw
    await pullCommand.execute(['--files', 'zcl_test.clas.abap'], mockContext);

    // Should have attempted to make the pull request
    expect(mockContext.AbapHttp).toHaveBeenCalled();
  });

  test('rejects all pull commands when disablePull is true', async () => {
    const pullCommand = require('../../src/commands/pull');

    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      getSafeguards: jest.fn(() => ({
        requireFilesForPull: false,
        disablePull: true,
        reason: 'CI/CD only'
      })),
      AbapHttp: jest.fn(),
      gitUtils: {
        getBranch: jest.fn(() => 'master'),
        getRemoteUrl: jest.fn(() => 'https://github.com/test/repo.git')
      },
      getTransport: jest.fn(() => null),
      getConflictSettings: jest.fn(() => ({ mode: 'abort', reason: null }))
    };

    // Should reject even with --files
    await expect(async () => {
      await pullCommand.execute(['--files', 'zcl_test.clas.abap'], mockContext);
    }).rejects.toThrow('process.exit(1)');

    const errorOutput = consoleErrorOutput.join('\n');
    expect(errorOutput).toMatch(/pull command is disabled/);
    expect(errorOutput).toMatch(/CI\/CD only/);
  });

  test('allows pull when no safeguards are configured', async () => {
    const pullCommand = require('../../src/commands/pull');

    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      getSafeguards: jest.fn(() => ({
        requireFilesForPull: false,
        disablePull: false,
        reason: null
      })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: jest.fn().mockResolvedValue({
          success: 'X',
          message: 'Success'
        })
      })),
      gitUtils: {
        getBranch: jest.fn(() => 'master'),
        getRemoteUrl: jest.fn(() => 'https://github.com/test/repo.git')
      },
      getTransport: jest.fn(() => null),
      getConflictSettings: jest.fn(() => ({ mode: 'abort', reason: null }))
    };

    // Should work without --files when no safeguards
    await pullCommand.execute([], mockContext);

    expect(mockContext.AbapHttp).toHaveBeenCalled();
  });

  test('shows reason in error message when provided', async () => {
    const pullCommand = require('../../src/commands/pull');

    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      getSafeguards: jest.fn(() => ({
        requireFilesForPull: true,
        disablePull: false,
        reason: 'Project contains 100+ ABAP objects'
      })),
      AbapHttp: jest.fn(),
      gitUtils: {
        getBranch: jest.fn(() => 'master'),
        getRemoteUrl: jest.fn(() => 'https://github.com/test/repo.git')
      },
      getTransport: jest.fn(() => null),
      getConflictSettings: jest.fn(() => ({ mode: 'abort', reason: null }))
    };

    await expect(async () => {
      await pullCommand.execute([], mockContext);
    }).rejects.toThrow('process.exit(1)');

    const errorOutput = consoleErrorOutput.join('\n');
    expect(errorOutput).toMatch(/Reason: Project contains 100\+ ABAP objects/);
  });

  test('exits with error when a specified file does not exist on disk', async () => {
    const fs = require('fs');
    fs.existsSync.mockReturnValueOnce(false); // first file missing

    const pullCommand = require('../../src/commands/pull');

    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      getSafeguards: jest.fn(() => ({ requireFilesForPull: false, disablePull: false, reason: null })),
      AbapHttp: jest.fn(),
      gitUtils: {
        getBranch: jest.fn(() => 'master'),
        getRemoteUrl: jest.fn(() => 'https://github.com/test/repo.git')
      },
      getTransport: jest.fn(() => null),
      getConflictSettings: jest.fn(() => ({ mode: 'abort', reason: null }))
    };

    await expect(async () => {
      await pullCommand.execute(['--files', 'abap/zcl_nonexistent.clas.abap'], mockContext);
    }).rejects.toThrow('process.exit(1)');

    const errorOutput = consoleErrorOutput.join('\n');
    expect(errorOutput).toMatch(/do not exist/);
    expect(errorOutput).toMatch(/zcl_nonexistent\.clas\.abap/);
  });

  test('skips file existence check when --url is explicitly provided', async () => {
    const pullCommand = require('../../src/commands/pull');

    const mockHttp = {
      fetchCsrfToken: jest.fn(() => 'token'),
      post: jest.fn(() => ({ success: true, message: 'Pull completed successfully', log_messages: [], activated_objects: [], failed_objects: [] }))
    };

    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      getSafeguards: jest.fn(() => ({ requireFilesForPull: false, disablePull: false, reason: null })),
      AbapHttp: jest.fn(() => mockHttp),
      gitUtils: {
        getBranch: jest.fn(() => 'master'),
        getRemoteUrl: jest.fn(() => null)
      },
      getTransport: jest.fn(() => null),
      getConflictSettings: jest.fn(() => ({ mode: 'abort', reason: null })),
      getTransportSettings: jest.fn(() => ({}))
    };

    const fs = require('fs');
    // Should NOT call existsSync for the --files paths when --url is explicit
    await pullCommand.execute(
      ['--url', 'https://example.com/other-repo.git', '--files', 'src/zrap.bdef.asbdef'],
      mockContext
    );
    const checkedPaths = fs.existsSync.mock.calls.map(c => c[0]);
    expect(checkedPaths.some(p => String(p).includes('zrap.bdef.asbdef'))).toBe(false);
  });
  test('rejects RAP XML-only selective pull', async () => {
    const pullCommand = require('../../src/commands/pull');
    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      getSafeguards: jest.fn(() => ({ requireFilesForPull: false, disablePull: false, reason: null })),
      gitUtils: { getBranch: jest.fn(() => 'master'), getRemoteUrl: jest.fn(() => null) },
      getTransport: jest.fn(() => null),
      getConflictSettings: jest.fn(() => ({ mode: 'abort', reason: null }))
    };

    await expect(pullCommand.execute([
      '--url', 'https://example.com/repo.git', '--files', 'src/zrap.bdef.xml'
    ], mockContext)).rejects.toThrow('process.exit(1)');
    expect(consoleErrorOutput.join('\n')).toMatch(/native \.asbdef/);
  });
});

describe('Pull Command - Selective file support via execute', () => {
  const { entries, representativeFile } = require('../helpers/object-command-support');
  let log, error, post, context;

  beforeEach(() => {
    jest.clearAllMocks();
    require('fs').existsSync.mockReturnValue(true);
    log = jest.spyOn(console, 'log').mockImplementation(() => {});
    error = jest.spyOn(console, 'error').mockImplementation(() => {});
    post = jest.fn().mockImplementation(url => Promise.resolve(url.endsWith('/status')
      ? { transport_required: false }
      : { success: true, activated_objects: [], failed_objects: [], log_messages: [] }));
    context = {
      loadConfig: jest.fn(() => ({})),
      getSafeguards: jest.fn(() => ({ requireFilesForPull: false, disablePull: false })),
      getConflictSettings: jest.fn(() => ({ mode: 'abort' })),
      gitUtils: { getBranch: jest.fn(() => 'main'), getRemoteUrl: jest.fn(() => null) },
      getTransport: jest.fn(() => null),
      AbapHttp: jest.fn(() => ({ fetchCsrfToken: jest.fn().mockResolvedValue('token'), post }))
    };
  });

  afterEach(() => { log.mockRestore(); error.mockRestore(); process.exitCode = undefined; });

  test.each([
    ...entries.map(({ type }) => representativeFile(type)),
    'src/zservice.srvd.assrvd', 'src/zfoo.enho.xml', 'src/zobject.zzzz.xml'
  ])('accepts selector %s unchanged without certifying abapGit activation', async file => {
    await require('../../src/commands/pull').execute([
      '--url', 'https://example.com/repo.git', '--files', file, '--json'
    ], context);
    expect(post).toHaveBeenCalledWith('/sap/bc/z_abapgit_agent/pull',
      expect.objectContaining({ url: 'https://example.com/repo.git', branch: 'main', files: [file] }),
      { csrfToken: 'token' });
    expect(JSON.parse(log.mock.calls[0][0]).success).toBe(true);
  });

  test.each([false, true])('applies optional unsupported-type filtering when enabled=%s', async enabled => {
    const config = require('../../src/config');
    const patterns = jest.spyOn(config, 'getExcludePatterns').mockReturnValue([]);
    const flag = jest.spyOn(config, 'getUnsupportedTypesFlag').mockReturnValue(enabled);
    const classify = jest.spyOn(config, 'isUnsupportedType');
    try {
      const files = ['CLAS', 'SRVB', 'DEVC'].map(representativeFile);
      await require('../../src/commands/pull').execute([
        '--url', 'https://example.com/repo.git', '--files', files.join(','), '--json'
      ], context);
      expect(post).toHaveBeenCalledWith('/sap/bc/z_abapgit_agent/pull',
        expect.objectContaining({ files: enabled ? [files[0], files[2]] : files }),
        { csrfToken: 'token' });
      if (enabled) expect(classify).toHaveBeenCalledWith(files[1]);
      else expect(classify).not.toHaveBeenCalled();
    } finally {
      patterns.mockRestore(); flag.mockRestore(); classify.mockRestore();
    }
  });

  test.each(['src/zrap.bdef.xml', 'src/zservice.srvd.xml', 'src/zrap.ddlx.xml',
    'src/wrong.bdef.asddlxs', 'src/zrap.asbdef', 'src/.abapgit.xml', 'src/readme.txt'])
    ('rejects unsafe or unrecognized selector %s before HTTP', async file => {
      await expect(require('../../src/commands/pull').execute([
        '--url', 'https://example.com/repo.git', '--files', `src/zclass.clas.abap,${file}`, '--json'
      ], context)).rejects.toThrow('process.exit(1)');
      expect(error.mock.calls.flat().join('\n')).toContain(file);
      expect(context.AbapHttp).not.toHaveBeenCalled();
      expect(post).not.toHaveBeenCalled();
      expect(require('../../src/utils/transport-selector').selectTransport).not.toHaveBeenCalled();
    });
});

describe('Pull Command - Transport Required Detection', () => {
  let consoleOutput = [];
  const originalConsoleLog = console.log;
  const originalConsoleError = console.error;
  let originalStderrWrite;

  beforeEach(() => {
    consoleOutput = [];
    console.log = jest.fn((...args) => consoleOutput.push(args.join(' ')));
    console.error = jest.fn((...args) => consoleOutput.push(args.join(' ')));
    originalStderrWrite = process.stderr.write.bind(process.stderr);
    process.stderr.write = () => true;
    jest.clearAllMocks();
  });

  afterEach(() => {
    console.log = originalConsoleLog;
    console.error = originalConsoleError;
    process.stderr.write = originalStderrWrite;
  });

  const makeMockHttp = (statusResult, pullResult) => ({
    fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
    post: jest.fn().mockImplementation((url) => {
      if (url.includes('/status')) return Promise.resolve(statusResult);
      return Promise.resolve(pullResult);
    })
  });

  const baseContext = (mockHttp) => ({
    loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
    getSafeguards: jest.fn(() => ({ requireFilesForPull: false, disablePull: false })),
    AbapHttp: jest.fn().mockImplementation(() => mockHttp),
    gitUtils: {
      getBranch: jest.fn(() => 'main'),
      getRemoteUrl: jest.fn(() => 'https://github.com/test/repo.git')
    },
    getTransport: jest.fn(() => null),
    getConflictSettings: jest.fn(() => ({ mode: 'abort', reason: null }))
  });

  const successPull = { success: 'X',  message: 'Done', log_messages: [], activated_objects: [] };

  test('skips transport selector when transport_required is false', async () => {
    const { selectTransport } = jest.requireMock('../../src/utils/transport-selector');
    selectTransport.mockResolvedValue(null);

    const mockHttp = makeMockHttp(
      { success: true, status: 'Found', transport_required: false },
      successPull
    );
    const pullCommand = require('../../src/commands/pull');
    await pullCommand.execute(['--files', 'src/zcl_test.clas.abap', '--url', 'https://github.com/test/repo.git'], baseContext(mockHttp));

    expect(selectTransport).not.toHaveBeenCalled();
  });

  test('skips transport selector when transport_required is string "false"', async () => {
    const { selectTransport } = jest.requireMock('../../src/utils/transport-selector');
    selectTransport.mockResolvedValue(null);

    const mockHttp = makeMockHttp(
      { success: true, status: 'Found', transport_required: 'false' },
      successPull
    );
    const pullCommand = require('../../src/commands/pull');
    await pullCommand.execute(['--files', 'src/zcl_test.clas.abap', '--url', 'https://github.com/test/repo.git'], baseContext(mockHttp));

    expect(selectTransport).not.toHaveBeenCalled();
  });

  test('runs transport selector when transport_required is true', async () => {
    const { selectTransport } = jest.requireMock('../../src/utils/transport-selector');
    selectTransport.mockResolvedValue('DEVK123456');

    const mockHttp = makeMockHttp(
      { success: true, status: 'Found', transport_required: true },
      successPull
    );
    const pullCommand = require('../../src/commands/pull');
    await pullCommand.execute(['--files', 'src/zcl_test.clas.abap', '--url', 'https://github.com/test/repo.git'], baseContext(mockHttp));

    expect(selectTransport).toHaveBeenCalled();
  });

  test('exits with error when status check throws', async () => {
    const mockHttp = {
      fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
      post: jest.fn().mockImplementation((url) => {
        if (url.includes('/status')) return Promise.reject(new Error('Connection failed'));
        return Promise.resolve(successPull);
      })
    };
    const pullCommand = require('../../src/commands/pull');
    await expect(
      pullCommand.execute(['--files', 'src/zcl_test.clas.abap', '--url', 'https://github.com/test/repo.git'], baseContext(mockHttp))
    ).rejects.toThrow('process.exit(1)');

    const output = consoleOutput.join('\n');
    expect(output).toMatch(/status check failed/);
    expect(output).toMatch(/Connection failed/);
  });

  test('fails with error when hook is configured but returns no transport', async () => {
    const { selectTransport, isNonInteractive, _getTransportHookConfig } = jest.requireMock('../../src/utils/transport-selector');
    selectTransport.mockResolvedValue(null);
    isNonInteractive.mockReturnValue(true);
    _getTransportHookConfig.mockReturnValue({ hook: './scripts/get-transport.js', description: 'Sprint transport' });

    const mockHttp = makeMockHttp(
      { success: true, status: 'Found', transport_required: true },
      successPull
    );
    const pullCommand = require('../../src/commands/pull');

    await expect(
      pullCommand.execute(['--files', 'src/zcl_test.clas.abap', '--url', 'https://github.com/test/repo.git'], baseContext(mockHttp))
    ).rejects.toThrow('process.exit(1)');

    const output = consoleOutput.join('\n');
    expect(output).toMatch(/transport hook returned no transport request/);
    expect(output).toMatch(/scripts\/get-transport\.js/);
  });

  test('warns and falls through to picker when hook returns null in interactive (TTY) mode', async () => {
    const { selectTransport, isNonInteractive, _getTransportHookConfig, interactivePicker } = jest.requireMock('../../src/utils/transport-selector');
    selectTransport.mockResolvedValue(null);
    isNonInteractive.mockReturnValue(false);  // TTY / manual mode
    _getTransportHookConfig.mockReturnValue({ hook: './scripts/get-transport.js' });
    interactivePicker.mockResolvedValue('DEVK900001');

    const mockHttp = makeMockHttp(
      { success: true, status: 'Found', transport_required: true },
      successPull
    );
    const pullCommand = require('../../src/commands/pull');

    // Should not throw — falls through to picker
    await pullCommand.execute(['--files', 'src/zcl_test.clas.abap', '--url', 'https://github.com/test/repo.git'], baseContext(mockHttp));
    expect(mockExit).not.toHaveBeenCalled();
    expect(interactivePicker).toHaveBeenCalled();
  });
});

describe('Pull Command - --verbose flag', () => {
  let consoleMocks = [];

  beforeEach(() => {
    jest.clearAllMocks();
    consoleMocks = [
      jest.spyOn(console, 'log').mockImplementation(() => {}),
      jest.spyOn(console, 'error').mockImplementation(() => {}),
      jest.spyOn(console, 'warn').mockImplementation(() => {})
    ];
  });

  afterEach(() => {
    consoleMocks.forEach(m => m.mockRestore());
    consoleMocks = [];
  });

  const makeContext = (mockPost) => ({
    loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
    AbapHttp: jest.fn().mockImplementation(() => ({
      fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
      post: mockPost
    })),
    gitUtils: {
      getBranch: jest.fn(() => 'master'),
      getRemoteUrl: jest.fn(() => 'https://github.com/test/repo.git')
    },
    getTransport: jest.fn(() => null),
    getTransportSettings: jest.fn(() => ({})),
    getSafeguards: jest.fn(() => ({ requireFilesForPull: false, disablePull: false })),
    getConflictSettings: jest.fn(() => ({ mode: 'abort', reason: null }))
  });

  test('passes verbose: true to printHttpError when --verbose is set', async () => {
    const { printHttpError } = jest.requireMock('../../src/utils/format-error');
    const pullCommand = require('../../src/commands/pull');

    const httpError = new Error('Connection refused');
    const mockPost = jest.fn().mockImplementation((url) => {
      if (url.includes('/status')) return Promise.resolve({ success: true, status: 'Found', transport_required: false });
      return Promise.reject(httpError);
    });

    await expect(
      pullCommand.execute(['--verbose', '--files', 'src/zcl_test.clas.abap'], makeContext(mockPost))
    ).rejects.toThrow('process.exit(1)');

    expect(printHttpError).toHaveBeenCalledWith(httpError, { verbose: true });
  });

  test('passes verbose: false to printHttpError when --verbose is not set', async () => {
    const { printHttpError } = jest.requireMock('../../src/utils/format-error');
    const pullCommand = require('../../src/commands/pull');

    const httpError = new Error('Connection refused');
    const mockPost = jest.fn().mockImplementation((url) => {
      if (url.includes('/status')) return Promise.resolve({ success: true, status: 'Found', transport_required: false });
      return Promise.reject(httpError);
    });

    await expect(
      pullCommand.execute(['--files', 'src/zcl_test.clas.abap'], makeContext(mockPost))
    ).rejects.toThrow('process.exit(1)');

    expect(printHttpError).toHaveBeenCalledWith(httpError, { verbose: false });
  });
});

describe('Pull Command - .abapgit.xml detection', () => {
  let consoleOutput;
  let consoleWarnOutput;
  const originalConsoleLog = console.log;
  const originalConsoleWarn = console.warn;
  const originalConsoleError = console.error;

  beforeEach(() => {
    jest.clearAllMocks();
    consoleOutput = [];
    consoleWarnOutput = [];
    console.log = jest.fn((...args) => consoleOutput.push(args.join(' ')));
    console.warn = jest.fn((...args) => consoleWarnOutput.push(args.join(' ')));
    console.error = jest.fn();
  });

  afterEach(() => {
    console.log = originalConsoleLog;
    console.warn = originalConsoleWarn;
    console.error = originalConsoleError;
  });

  const makeContext = (mockPost) => ({
    loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
    AbapHttp: jest.fn().mockImplementation(() => ({
      fetchCsrfToken: jest.fn().mockResolvedValue('token'),
      post: mockPost
    })),
    gitUtils: {
      getBranch: jest.fn(() => 'master'),
      getRemoteUrl: jest.fn(() => 'https://github.com/test/repo.git')
    },
    getTransport: jest.fn(() => 'DEVK900001'),
    getTransportSettings: jest.fn(() => ({})),
    getSafeguards: jest.fn(() => ({ requireFilesForPull: false, disablePull: false })),
    getConflictSettings: jest.fn(() => ({ mode: 'abort', reason: null }))
  });

  const successResult = {
    success: 'X',
    message: 'Pull completed successfully',
    log_messages: [],
    activated_objects: [],
    failed_objects: []
  };

  test('warns when .abapgit.xml is missing (non-JSON mode)', async () => {
    const fs = require('fs');
    // .git exists, .abapgit.xml does not
    fs.existsSync.mockImplementation((p) => !String(p).endsWith('.abapgit.xml'));

    const pullCommand = require('../../src/commands/pull');
    const mockPost = jest.fn().mockResolvedValue(successResult);

    await pullCommand.pull(
      'https://github.com/test/repo.git', 'master', null, 'DEVK900001',
      jest.fn(() => ({ host: 'test', port: 443 })),
      jest.fn().mockImplementation(() => ({ fetchCsrfToken: jest.fn().mockResolvedValue('token'), post: mockPost })),
      false
    );

    const warnings = consoleWarnOutput.join('\n');
    expect(warnings).toMatch(/\.abapgit\.xml not found/);
    expect(warnings).toMatch(/ACTIVATED_COUNT=0/);
    expect(warnings).toMatch(/abapgit-agent init/);
  });

  test('does NOT warn when .abapgit.xml exists (non-JSON mode)', async () => {
    const fs = require('fs');
    fs.existsSync.mockReturnValue(true); // both .git and .abapgit.xml exist

    const pullCommand = require('../../src/commands/pull');
    const mockPost = jest.fn().mockResolvedValue(successResult);

    await pullCommand.pull(
      'https://github.com/test/repo.git', 'master', null, 'DEVK900001',
      jest.fn(() => ({ host: 'test', port: 443 })),
      jest.fn().mockImplementation(() => ({ fetchCsrfToken: jest.fn().mockResolvedValue('token'), post: mockPost })),
      false
    );

    expect(consoleWarnOutput).toHaveLength(0);
  });

  test('does NOT warn when not in a git repo (non-JSON mode)', async () => {
    const fs = require('fs');
    // neither .git nor .abapgit.xml exist
    fs.existsSync.mockReturnValue(false);

    const pullCommand = require('../../src/commands/pull');
    const mockPost = jest.fn().mockResolvedValue(successResult);

    await pullCommand.pull(
      'https://github.com/test/repo.git', 'master', null, 'DEVK900001',
      jest.fn(() => ({ host: 'test', port: 443 })),
      jest.fn().mockImplementation(() => ({ fetchCsrfToken: jest.fn().mockResolvedValue('token'), post: mockPost })),
      false
    );

    expect(consoleWarnOutput).toHaveLength(0);
  });

  test('sets missing_abapgit_xml: true in JSON output when .abapgit.xml is missing', async () => {
    const fs = require('fs');
    fs.existsSync.mockImplementation((p) => !String(p).endsWith('.abapgit.xml'));

    const pullCommand = require('../../src/commands/pull');
    const mockPost = jest.fn().mockResolvedValue({ ...successResult });

    const result = await pullCommand.pull(
      'https://github.com/test/repo.git', 'master', null, 'DEVK900001',
      jest.fn(() => ({ host: 'test', port: 443 })),
      jest.fn().mockImplementation(() => ({ fetchCsrfToken: jest.fn().mockResolvedValue('token'), post: mockPost })),
      true  // jsonOutput
    );

    expect(result.missing_abapgit_xml).toBe(true);
    const jsonPrinted = consoleOutput.join('\n');
    expect(JSON.parse(jsonPrinted)).toMatchObject({ missing_abapgit_xml: true });
  });

  test('does NOT set missing_abapgit_xml in JSON output when .abapgit.xml exists', async () => {
    const fs = require('fs');
    fs.existsSync.mockReturnValue(true);

    const pullCommand = require('../../src/commands/pull');
    const mockPost = jest.fn().mockResolvedValue({ ...successResult });

    const result = await pullCommand.pull(
      'https://github.com/test/repo.git', 'master', null, 'DEVK900001',
      jest.fn(() => ({ host: 'test', port: 443 })),
      jest.fn().mockImplementation(() => ({ fetchCsrfToken: jest.fn().mockResolvedValue('token'), post: mockPost })),
      true  // jsonOutput
    );

    expect(result.missing_abapgit_xml).toBeUndefined();
  });

  test('does NOT warn in JSON mode even when .abapgit.xml is missing', async () => {
    const fs = require('fs');
    fs.existsSync.mockImplementation((p) => !String(p).endsWith('.abapgit.xml'));

    const pullCommand = require('../../src/commands/pull');
    const mockPost = jest.fn().mockResolvedValue({ ...successResult });

    await pullCommand.pull(
      'https://github.com/test/repo.git', 'master', null, 'DEVK900001',
      jest.fn(() => ({ host: 'test', port: 443 })),
      jest.fn().mockImplementation(() => ({ fetchCsrfToken: jest.fn().mockResolvedValue('token'), post: mockPost })),
      true  // jsonOutput
    );

    expect(consoleWarnOutput).toHaveLength(0);
  });
});

describe('Pull Command - calcWidth()', () => {
  let pullCommand;

  beforeEach(() => {
    jest.resetModules();
    pullCommand = require('../../src/commands/pull');
  });

  const calcWidth = () => pullCommand._calcWidth;

  test('returns 0 for null/undefined/empty string', () => {
    const fn = pullCommand._calcWidth;
    expect(fn(null)).toBe(0);
    expect(fn(undefined)).toBe(0);
    expect(fn('')).toBe(0);
  });

  test('counts ASCII characters as width 1 each', () => {
    expect(pullCommand._calcWidth('hello')).toBe(5);
    expect(pullCommand._calcWidth('abc')).toBe(3);
    expect(pullCommand._calcWidth('A')).toBe(1);
  });

  test('counts emoji as width 2', () => {
    expect(pullCommand._calcWidth('✅')).toBe(2);
    expect(pullCommand._calcWidth('❌')).toBe(2);
    expect(pullCommand._calcWidth('⚠️')).toBe(2);
  });

  test('counts supplementary plane emoji (U+1F4XX) as width 2', () => {
    // 🛑 is U+1F6D1 (> 0xFFFF) — two JS chars (surrogate pair), counts as width 2
    expect(pullCommand._calcWidth('🛑')).toBe(2);
  });

  test('skips variation selectors (zero-width)', () => {
    // ⚠️ is ⚠ (U+26A0) + variation selector U+FE0F
    // Total visual width = 2 (one wide char, variation selector adds 0)
    const w = pullCommand._calcWidth('⚠️');
    expect(w).toBe(2);
  });

  test('handles mixed ASCII + emoji string', () => {
    // '✅ OK' = emoji (2) + space (1) + 'O' (1) + 'K' (1) = 5
    expect(pullCommand._calcWidth('✅ OK')).toBe(5);
  });
});

describe('Pull Command - padToWidth()', () => {
  let pullCommand;

  beforeEach(() => {
    jest.resetModules();
    pullCommand = require('../../src/commands/pull');
  });

  test('pads short string to exact width with spaces', () => {
    const result = pullCommand._padToWidth('hi', 6);
    expect(result).toBe('hi    ');
    expect(result.length).toBe(6);
  });

  test('does not truncate string already at target width', () => {
    const result = pullCommand._padToWidth('hello', 5);
    expect(result).toBe('hello');
  });

  test('does not add negative padding (string wider than target)', () => {
    const result = pullCommand._padToWidth('hello world', 5);
    expect(result).toBe('hello world');
  });

  test('treats null/undefined as empty string', () => {
    expect(pullCommand._padToWidth(null, 3)).toBe('   ');
    expect(pullCommand._padToWidth(undefined, 3)).toBe('   ');
  });

  test('accounts for emoji display width when padding', () => {
    // '✅' has visual width 2, target 5 → needs 3 spaces
    const result = pullCommand._padToWidth('✅', 5);
    expect(result).toBe('✅   ');
  });
});

// ---------------------------------------------------------------------------
// Conflict detection logic
// ---------------------------------------------------------------------------

describe('Pull Command - Conflict Detection', () => {
  let consoleOutput;
  let originalConsoleLog;
  let originalConsoleError;
  let fs;

  beforeEach(() => {
    jest.resetModules();
    jest.mock('fs', () => ({ existsSync: jest.fn(() => true), readFileSync: jest.fn((p) => p.includes('.abapgit-agent.json') ? '{}' : 'mock content') }));
    jest.mock('path', () => ({ isAbsolute: jest.fn(() => false), join: jest.fn((...args) => args.join('/')), resolve: jest.fn((...args) => '/' + args.join('/')), basename: jest.fn((p) => p.split('/').pop()) }));
    jest.mock('../../src/utils/format-error', () => ({ printHttpError: jest.fn() }));
    jest.mock('../../src/utils/transport-selector', () => ({ selectTransport: jest.fn(), isNonInteractive: jest.fn(() => false), _getTransportHookConfig: jest.fn(() => null), interactivePicker: jest.fn(() => Promise.resolve(null)) }));
    fs = require('fs');
    consoleOutput = [];
    originalConsoleLog = console.log;
    originalConsoleError = console.error;
    console.log = (...args) => consoleOutput.push(args.join(' '));
    console.error = (...args) => consoleOutput.push(args.join(' '));
  });

  afterEach(() => {
    console.log = originalConsoleLog;
    console.error = originalConsoleError;
  });

  function makeContext({ conflictSettingsMode = 'abort', postResult, postMock = null }) {
    const resolvedPost = postMock || jest.fn().mockResolvedValue(postResult);
    return {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token'),
        post: resolvedPost
      })),
      gitUtils: {
        getBranch: jest.fn(() => 'main'),
        getRemoteUrl: jest.fn(() => 'https://github.com/test/repo.git')
      },
      getTransport: jest.fn(() => null),
      getSafeguards: jest.fn(() => ({ requireFilesForPull: false, disablePull: false, reason: null })),
      getConflictSettings: jest.fn(() => ({ mode: conflictSettingsMode, reason: null })),
      _postMock: resolvedPost
    };
  }

  // ── conflict_mode sent in request body ────────────────────────────────────

  test('sends conflict_mode: abort by default (from getConflictSettings)', async () => {
    const pullCommand = require('../../src/commands/pull');
    const successResult = { success: 'X', message: 'Pull completed', activated_objects: [], failed_objects: [], pull_log: [] };
    const ctx = makeContext({ conflictSettingsMode: 'abort', postResult: successResult });

    await pullCommand.execute(['--files', 'zcl_test.clas.abap'], ctx);

    // post() is called twice: first for status check, second for the actual pull
    const pullCallBody = ctx._postMock.mock.calls.find(c => c[0].includes('/pull'))[1];
    expect(pullCallBody.conflict_mode).toBe('abort');
  });

  test('sends conflict_mode: ignore when project config returns ignore', async () => {
    const pullCommand = require('../../src/commands/pull');
    const successResult = { success: 'X', message: 'Pull completed', activated_objects: [], failed_objects: [], pull_log: [] };
    const ctx = makeContext({ conflictSettingsMode: 'ignore', postResult: successResult });

    await pullCommand.execute(['--files', 'zcl_test.clas.abap'], ctx);

    const pullCallBody = ctx._postMock.mock.calls.find(c => c[0].includes('/pull'))[1];
    expect(pullCallBody.conflict_mode).toBe('ignore');
  });

  test('--conflict-mode flag overrides project config', async () => {
    const pullCommand = require('../../src/commands/pull');
    const successResult = { success: 'X', message: 'Pull completed', activated_objects: [], failed_objects: [], pull_log: [] };
    // project config says abort, CLI flag says ignore
    const ctx = makeContext({ conflictSettingsMode: 'abort', postResult: successResult });

    await pullCommand.execute(['--files', 'zcl_test.clas.abap', '--conflict-mode', 'ignore'], ctx);

    const pullCallBody = ctx._postMock.mock.calls.find(c => c[0].includes('/pull'))[1];
    expect(pullCallBody.conflict_mode).toBe('ignore');
  });

  test('--conflict-mode abort overrides project config ignore', async () => {
    const pullCommand = require('../../src/commands/pull');
    const successResult = { success: 'X', message: 'Pull completed', activated_objects: [], failed_objects: [], pull_log: [] };
    const ctx = makeContext({ conflictSettingsMode: 'ignore', postResult: successResult });

    await pullCommand.execute(['--files', 'zcl_test.clas.abap', '--conflict-mode', 'abort'], ctx);

    const pullCallBody = ctx._postMock.mock.calls.find(c => c[0].includes('/pull'))[1];
    expect(pullCallBody.conflict_mode).toBe('abort');
  });

  // ── conflict response handling ────────────────────────────────────────────

  test('throws and prints warning when API returns conflict_count > 0', async () => {
    const pullCommand = require('../../src/commands/pull');
    const ctx = makeContext({
      postResult: {
        success: '',
        message: 'Pull aborted due to conflicts',
        conflict_count: 2,
        conflict_report: 'ZCL_FOO changed by USER1\nZCL_BAR changed by USER2'
      }
    });

    await expect(
      pullCommand.execute(['--files', 'zcl_test.clas.abap'], ctx)
    ).rejects.toThrow(/conflict/i);

    const output = consoleOutput.join('\n');
    expect(output).toMatch(/Pull aborted/i);
    expect(output).toMatch(/2 conflict/i);
  });

  test('includes conflict_report text in output', async () => {
    const pullCommand = require('../../src/commands/pull');
    const ctx = makeContext({
      postResult: {
        success: '',
        message: 'Pull aborted due to conflicts',
        conflict_count: 1,
        conflict_report: 'ZCL_MY_CLASS last changed by DEVELOPER1 on branch feature/x'
      }
    });

    await expect(
      pullCommand.execute(['--files', 'zcl_test.clas.abap'], ctx)
    ).rejects.toThrow();

    const output = consoleOutput.join('\n');
    expect(output).toMatch(/ZCL_MY_CLASS/);
    expect(output).toMatch(/DEVELOPER1/);
  });

  test('uses CONFLICT_COUNT / CONFLICT_REPORT uppercase keys (ABAP response style)', async () => {
    const pullCommand = require('../../src/commands/pull');
    const ctx = makeContext({
      postResult: {
        SUCCESS: '',
        MESSAGE: 'Aborted',
        CONFLICT_COUNT: 1,
        CONFLICT_REPORT: 'Conflict on ZCL_FOO'
      }
    });

    await expect(
      pullCommand.execute(['--files', 'zcl_test.clas.abap'], ctx)
    ).rejects.toThrow();

    expect(consoleOutput.join('\n')).toMatch(/Conflict on ZCL_FOO/);
  });

  test('does NOT throw when conflict_count is 0 even if conflict_report present', async () => {
    const pullCommand = require('../../src/commands/pull');
    const ctx = makeContext({
      postResult: {
        success: 'X',
        message: 'Pull completed',
        conflict_count: 0,
        conflict_report: '',
        activated_objects: [], failed_objects: [], pull_log: []
      }
    });

    await expect(
      pullCommand.execute(['--files', 'zcl_test.clas.abap'], ctx)
    ).resolves.not.toThrow();
  });

  test('error has _isPullError flag set', async () => {
    const pullCommand = require('../../src/commands/pull');
    const ctx = makeContext({
      postResult: {
        success: '',
        message: 'Conflict detected',
        conflict_count: 1,
        conflict_report: 'ZCL_X changed by USER'
      }
    });

    let thrownError;
    try {
      await pullCommand.execute(['--files', 'zcl_test.clas.abap'], ctx);
    } catch (e) {
      thrownError = e;
    }

    expect(thrownError._isPullError).toBe(true);
  });
});

// ─── XML Sync Tests ───────────────────────────────────────────────────────────

describe('Pull Command - XML Sync (--sync-xml)', () => {
  let consoleOutput;
  let originalConsoleLog;
  let originalConsoleError;

  // Base64 helper
  const encode = (str) => Buffer.from(str).toString('base64');

  // Stable holder for execSync mock — prefixed "mock" so Jest's hoist allows it.
  const mockExecSyncHolder = { fn: jest.fn() };

  beforeEach(() => {
    jest.resetModules();
    mockExecSyncHolder.fn = jest.fn();

    jest.mock('child_process', () => ({
      execSync: (...a) => mockExecSyncHolder.fn(...a),
      execFileSync: jest.fn((file, args, options) => mockExecSyncHolder.fn(`${file} ${args.join(' ')}`, options))
    }));
    jest.mock('fs', () => ({
      existsSync: jest.fn(() => true),
      readFileSync: jest.fn((p) => p && p.includes && p.includes('.abapgit-agent.json') ? '{}' : Buffer.from('original content')),
      writeFileSync: jest.fn()
    }));
    jest.mock('path', () => ({
      isAbsolute: jest.fn(() => false),
      join: jest.fn((...args) => args.join('/')),
      resolve: jest.fn((...args) => '/' + args.join('/')),
      basename: jest.fn((p) => p.split('/').pop())
    }));
    jest.mock('../../src/utils/format-error', () => ({ printHttpError: jest.fn() }));
    jest.mock('../../src/utils/transport-selector', () => ({
      selectTransport: jest.fn(),
      isNonInteractive: jest.fn(() => false),
      _getTransportHookConfig: jest.fn(() => null),
      interactivePicker: jest.fn(() => Promise.resolve(null))
    }));

    consoleOutput = [];
    originalConsoleLog = console.log;
    originalConsoleError = console.error;
    console.log = (...args) => consoleOutput.push(args.join(' '));
    console.error = (...args) => consoleOutput.push(args.join(' '));
  });

  afterEach(() => {
    console.log = originalConsoleLog;
    console.error = originalConsoleError;
  });

  function makeXmlContext({ postResult, postMock = null }) {
    const resolvedPost = postMock || jest.fn().mockResolvedValue(postResult);
    return {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token'),
        post: resolvedPost
      })),
      gitUtils: {
        getBranch: jest.fn(() => 'main'),
        getRemoteUrl: jest.fn(() => 'https://github.com/test/repo.git')
      },
      getTransport: jest.fn(() => null),
      getSafeguards: jest.fn(() => ({ requireFilesForPull: false, disablePull: false, reason: null })),
      getConflictSettings: jest.fn(() => ({ mode: 'abort', reason: null })),
      getTransportSettings: jest.fn(() => ({})),
      _postMock: resolvedPost
    };
  }

  // ── no local_xml_files in response ─────────────────────────────────────────

  test('no warning when local_xml_files is absent', async () => {
    const pullCommand = require('../../src/commands/pull');
    const ctx = makeXmlContext({
      postResult: { success: 'X', message: 'Pull completed successfully' }
    });

    await pullCommand.execute(['--files', 'zcl_test.clas.abap'], ctx);

    const output = consoleOutput.join('\n');
    expect(output).not.toMatch(/XML file/i);
    expect(output).not.toMatch(/sync-xml/i);
  });

  test('no warning when local_xml_files is empty array', async () => {
    const pullCommand = require('../../src/commands/pull');
    const ctx = makeXmlContext({
      postResult: { success: 'X', message: 'Pull completed successfully', local_xml_files: [] }
    });

    await pullCommand.execute(['--files', 'zcl_test.clas.abap'], ctx);

    const output = consoleOutput.join('\n');
    expect(output).not.toMatch(/XML file/i);
  });

  // ── files differ, no --sync-xml ────────────────────────────────────────────

  test('prints warning when XML files differ and --sync-xml not passed', async () => {
    const pullCommand = require('../../src/commands/pull');
    const fs = require('fs');

    const serializedXml = '<xml>serialized</xml>';
    fs.readFileSync.mockImplementation((p) => p && p.includes('.abapgit-agent.json') ? '{}' : Buffer.from('<xml>hand-crafted</xml>'));

    const ctx = makeXmlContext({
      postResult: {
        success: 'X',
        message: 'Pull completed successfully',
        local_xml_files: [
          { path: '/src/', filename: 'zcl_test.clas.xml', data: encode(serializedXml) }
        ]
      }
    });

    await pullCommand.execute(['--files', 'zcl_test.clas.abap'], ctx);

    const output = consoleOutput.join('\n');
    expect(output).toMatch(/1 XML file\(s\) differ/);
    expect(output).toMatch(/src\/zcl_test\.clas\.xml/);
    expect(output).toMatch(/--sync-xml/);
    expect(fs.writeFileSync).not.toHaveBeenCalled();
  });

  test('lists all differing XML files in the warning', async () => {
    const pullCommand = require('../../src/commands/pull');
    const fs = require('fs');

    fs.readFileSync.mockImplementation((p) => p && p.includes('.abapgit-agent.json') ? '{}' : Buffer.from('old'));

    const ctx = makeXmlContext({
      postResult: {
        success: 'X',
        message: 'Pull completed successfully',
        local_xml_files: [
          { path: '/src/', filename: 'zcl_a.clas.xml', data: encode('new-a') },
          { path: '/src/', filename: 'zcl_b.clas.xml', data: encode('new-b') }
        ]
      }
    });

    await pullCommand.execute(['--files', 'zcl_a.clas.abap,zcl_b.clas.abap'], ctx);

    const output = consoleOutput.join('\n');
    expect(output).toMatch(/2 XML file\(s\) differ/);
    expect(output).toMatch(/zcl_a\.clas\.xml/);
    expect(output).toMatch(/zcl_b\.clas\.xml/);
  });

  // ── file not on disk ────────────────────────────────────────────────────────

  test('skips XML file that does not exist on disk', async () => {
    const pullCommand = require('../../src/commands/pull');
    const fs = require('fs');

    fs.existsSync.mockImplementation((p) => !p.includes('zcl_test.clas.xml'));

    const ctx = makeXmlContext({
      postResult: {
        success: 'X',
        message: 'Pull completed successfully',
        local_xml_files: [
          { path: '/src/', filename: 'zcl_test.clas.xml', data: encode('<xml>new</xml>') }
        ]
      }
    });

    await pullCommand.execute(['--files', 'zcl_test.clas.abap'], ctx);

    const output = consoleOutput.join('\n');
    expect(output).not.toMatch(/XML file/i);
    expect(fs.writeFileSync).not.toHaveBeenCalled();
  });

  // ── bytes match after decode ────────────────────────────────────────────────

  test('no warning when bytes on disk already match serializer output', async () => {
    const pullCommand = require('../../src/commands/pull');
    const fs = require('fs');

    const content = '<xml>identical</xml>';
    fs.readFileSync.mockImplementation((p) => p && p.includes('.abapgit-agent.json') ? '{}' : Buffer.from(content));

    const ctx = makeXmlContext({
      postResult: {
        success: 'X',
        message: 'Pull completed successfully',
        local_xml_files: [
          { path: '/src/', filename: 'zcl_test.clas.xml', data: encode(content) }
        ]
      }
    });

    await pullCommand.execute(['--files', 'zcl_test.clas.abap'], ctx);

    const output = consoleOutput.join('\n');
    expect(output).not.toMatch(/XML file/i);
    expect(fs.writeFileSync).not.toHaveBeenCalled();
  });

  // ── --sync-xml: write + amend + push + re-pull ──────────────────────────────

  test('--sync-xml writes files, stages, amends, pushes and re-pulls', async () => {
    const statusResponse = { status: 'Found', transport_required: false };
    const postMock = jest.fn()
      .mockResolvedValueOnce(statusResponse)           // status check (execute)
      .mockResolvedValueOnce({                          // pull
        success: 'X',
        message: 'Pull completed successfully',
        local_xml_files: [
          { path: '/src/', filename: 'zcl_test.clas.xml', data: encode('<xml>serialized</xml>') }
        ]
      })
      .mockResolvedValueOnce({                          // re-pull (this.pull() skips status check)
        success: 'X',
        message: 'Pull completed successfully',
        local_xml_files: []
      });

    const pullCommand = require('../../src/commands/pull');
    const fs = require('fs');
    fs.readFileSync.mockImplementation((p) => p && p.includes('.abapgit-agent.json') ? '{}' : Buffer.from('<xml>hand-crafted</xml>'));

    const ctx = makeXmlContext({ postMock });

    // git rev-parse HEAD returns a SHA before amend; origin/main exists (branch already pushed)
    mockExecSyncHolder.fn.mockImplementation((cmd) => {
      if (cmd === 'git rev-parse HEAD') return 'abc1234\n';
      if (cmd === 'git remote') return 'origin\n';
      if (cmd === 'git ls-remote origin "refs/heads/main"') return 'abc1234\trefs/heads/main\n';
    });

    await pullCommand.execute(['--files', 'zcl_test.clas.abap', '--sync-xml'], ctx);

    // 1. File written with serializer content
    expect(fs.writeFileSync).toHaveBeenCalledWith(
      expect.stringContaining('zcl_test.clas.xml'),
      Buffer.from('<xml>serialized</xml>')
    );

    // 2. git add called with the file path
    expect(mockExecSyncHolder.fn).toHaveBeenCalledWith(
      expect.stringMatching(/git add.*zcl_test\.clas\.xml/),
      expect.any(Object)
    );

    // 3. git commit --amend called
    expect(mockExecSyncHolder.fn).toHaveBeenCalledWith(
      'git commit --amend --no-edit --allow-empty',
      expect.any(Object)
    );

    // 4. Push the amended HEAD with the exact pre-amend SHA lease.
    expect(mockExecSyncHolder.fn).toHaveBeenCalledWith(
      'git push --set-upstream origin HEAD:refs/heads/main --force-with-lease=refs/heads/main:abc1234',
      expect.any(Object)
    );

    // 5. ABAP HTTP post: status + pull + re-pull = 3
    // (re-pull calls this.pull() directly, skipping the status check in execute())
    expect(postMock).toHaveBeenCalledTimes(3);

    // 6. Success message printed
    const output = consoleOutput.join('\n');
    expect(output).toMatch(/Synced 1 XML file\(s\)/);
    expect(output).toMatch(/amended commit/);
    expect(output).toMatch(/re-pulled/);
  });

  test.each([
    ['bdef', 'asbdef', false, 'attached'], ['srvd', 'srvdsrv', false, 'attached'], ['ddlx', 'asddlxs', false, 'attached'],
    ['bdef', 'asbdef', true, 'attached'], ['srvd', 'srvdsrv', true, 'attached'], ['ddlx', 'asddlxs', true, 'attached'],
    ['bdef', 'asbdef', false, 'detached'], ['bdef', 'asbdef', true, 'detached'],
    ['bdef', 'asbdef', false, 'detached-stale'],
    ['bdef', 'asbdef', false, 'concurrent'], ['bdef', 'asbdef', true, 'concurrent'],
    ['bdef', 'asbdef', false, 'new'], ['bdef', 'asbdef', false, 'new-concurrent']
  ])('--sync-xml preserves normalized %s.%s commits and remote leases (real Git, json=%s, layout=%s)', async (type, extension, json, layout) => {
    const realFs = jest.requireActual('fs');
    const realPath = jest.requireActual('path');
    const { execFileSync, execSync } = jest.requireActual('child_process');
    const root = realFs.mkdtempSync(realPath.join(require('os').tmpdir(), 'rap-xml-sync-test-'));
    const work = realPath.join(root, 'work');
    const remote = realPath.join(root, 'remote.git');
    const git = (...args) => execFileSync('git', args, { cwd: work, encoding: 'utf8', stdio: 'pipe' }).trim();
    let cwdSpy;
    const warnSpy = jest.spyOn(console, 'warn').mockImplementation(() => {});
    try {
      realFs.mkdirSync(work);
      execFileSync('git', ['init', '--bare', remote], { stdio: 'pipe' });
      git('init', '-b', 'main');
      git('config', 'user.name', 'XML Sync Test');
      git('config', 'user.email', 'xml-sync@example.invalid');
      git('config', 'commit.gpgsign', 'false');
      git('config', 'core.hooksPath', realPath.join(root, 'no-hooks'));
      realFs.mkdirSync(realPath.join(work, 'src'));
      realFs.writeFileSync(realPath.join(work, '.abapgit.xml'), `\ufeff<?xml version="1.0" encoding="utf-8"?>
<asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">
 <asx:values>
  <DATA>
   <NAME>XML Sync Test</NAME>
   <MASTER_LANGUAGE>E</MASTER_LANGUAGE>
   <STARTING_FOLDER>/src/</STARTING_FOLDER>
   <FOLDER_LOGIC>PREFIX</FOLDER_LOGIC>
  </DATA>
 </asx:values>
</asx:abap>
`);
      const native = `src/zrap_sync.${type}.${extension}`;
      const xml = `src/zrap_sync.${type}.xml`;
      const canonical = Buffer.from('\ufeff<xml>canonical</xml>\n');
      realFs.writeFileSync(realPath.join(work, native), 'unchanged source\n');
      realFs.writeFileSync(realPath.join(work, xml), canonical);
      git('add', '.');
      git('commit', '-m', 'Original canonical XML');
      const base = git('rev-parse', 'HEAD');
      realFs.writeFileSync(realPath.join(work, xml), '\ufeff<xml>canonical</xml>\n\n');
      git('add', xml);
      git('commit', '-m', 'XML formatting only');
      const before = git('rev-parse', 'HEAD');
      git('remote', 'add', 'origin', remote);
      if (!layout.startsWith('new')) git('push', '-u', 'origin', 'main');
      if (layout.startsWith('detached')) {
        git('checkout', '--detach', before);
        if (layout === 'detached') git('branch', '-D', 'main');
      }
      const concurrent = layout.includes('concurrent')
        ? git('commit-tree', `${base}^{tree}`, '-p', before, '-m', 'Concurrent remote edit')
        : null;
      if (concurrent) git('push', 'origin', `${concurrent}:refs/heads/fixture`);

      const pullCommand = require('../../src/commands/pull');
      const fs = require('fs');
      fs.existsSync.mockImplementation((p) => realFs.existsSync(realPath.resolve(work, p)));
      fs.readFileSync.mockImplementation((p) => p.includes('.abapgit-agent.json') ? '{}' : realFs.readFileSync(realPath.resolve(work, p)));
      fs.writeFileSync.mockImplementation(realFs.writeFileSync);
      let raced = false;
      mockExecSyncHolder.fn.mockImplementation((cmd, options) => {
        if (concurrent && !raced && cmd.startsWith('git push')) {
          execFileSync('git', ['update-ref', 'refs/heads/main', concurrent], { cwd: remote });
          raced = true;
        }
        return execSync(cmd, options);
      });
      cwdSpy = jest.spyOn(process, 'cwd').mockReturnValue(work);
      const postMock = jest.fn();
      if (!json) postMock.mockResolvedValueOnce({ status: 'Found', transport_required: false });
      postMock.mockResolvedValueOnce({ success: 'X', local_xml_files: [
          { path: '/src/', filename: `zrap_sync.${type}.xml`, data: canonical.toString('base64') }
        ] })
        .mockResolvedValueOnce({ success: 'X', local_xml_files: [] });
      const run = pullCommand.execute(['--files', native, '--sync-xml', ...(json ? ['--json'] : [])], makeXmlContext({ postMock }));
      if (concurrent) {
        if (json) {
          await run;
          expect(process.exitCode).toBe(1);
          expect(JSON.parse(consoleOutput[0]).success).toBe(false);
        } else {
          await expect(run).rejects.toThrow('process.exit(1)');
        }
        expect(git('ls-remote', 'origin', 'refs/heads/main').split(/\s/)[0]).toBe(concurrent);
        expect(postMock).toHaveBeenCalledTimes(json ? 1 : 2);
        expect(consoleOutput.join('\n')).not.toContain('re-pulled');
        return;
      }
      await run;
      if (layout.startsWith('detached')) expect(git('rev-parse', '--abbrev-ref', 'HEAD')).toBe('HEAD');
      if (json) {
        expect(consoleOutput).toHaveLength(1);
        expect(JSON.parse(consoleOutput[0]).success).toBe('X');
      }

      const after = git('rev-parse', 'HEAD');
      expect(after).not.toBe(before);
      expect(git('rev-parse', 'HEAD^')).toBe(base);
      expect(git('rev-parse', 'HEAD^{tree}')).toBe(git('rev-parse', `${base}^{tree}`));
      expect(git('ls-remote', 'origin', 'refs/heads/main').split(/\s/)[0]).toBe(after);
      expect(git('rev-parse', 'origin/main')).toBe(after);
      expect(git('status', '--porcelain')).toBe('');
      expect(realFs.readFileSync(realPath.join(work, xml))).toEqual(canonical);
      expect(realFs.readFileSync(realPath.join(work, native), 'utf8')).toBe('unchanged source\n');
      expect(mockExecSyncHolder.fn).toHaveBeenCalledWith(
        `git push --set-upstream origin HEAD:refs/heads/main --force-with-lease=refs/heads/main:${layout === 'new' ? '' : before}`, expect.any(Object));
      expect(require('child_process').execFileSync).toHaveBeenCalledWith('git',
        ['push', '--set-upstream', 'origin', 'HEAD:refs/heads/main',
          `--force-with-lease=refs/heads/main:${layout === 'new' ? '' : before}`], expect.any(Object));
      expect(postMock).toHaveBeenCalledTimes(json ? 2 : 3);
      expect(warnSpy).not.toHaveBeenCalled();
    } finally {
      process.exitCode = undefined;
      warnSpy.mockRestore();
      if (cwdSpy) cwdSpy.mockRestore();
      realFs.rmSync(root, { recursive: true, force: true });
    }
  });

  test.each([false, true])('JSON sync reports a failed pull without a false success (repull=%s)', async (repull) => {
    const pullCommand = require('../../src/commands/pull');
    const fs = require('fs');
    const failed = { SUCCESS: '', CONFLICT_COUNT: 1, CONFLICT_REPORT: 'LOCAL_EDIT', MESSAGE: 'Pull aborted' };
    const postMock = jest.fn();
    if (repull) postMock.mockResolvedValueOnce({ SUCCESS: 'X', LOCAL_XML_FILES: [
      { PATH: '/src/', FILENAME: 'zrap_sync.bdef.xml', DATA: encode('<xml>serialized</xml>') }
    ] });
    postMock.mockResolvedValueOnce(failed);
    mockExecSyncHolder.fn.mockImplementation((cmd) => cmd === 'git remote' ? 'origin\n' : cmd.startsWith('git rev-parse') ? 'abc1234\n' : 'abc1234\trefs/heads/main\n');
    try {
      await pullCommand.execute(['--files', 'zrap_sync.bdef.asbdef', '--sync-xml', '--json'], makeXmlContext({ postMock }));
      expect(consoleOutput).toHaveLength(1);
      expect(JSON.parse(consoleOutput[0])).toEqual(failed);
      expect(process.exitCode).toBe(1);
      expect(postMock).toHaveBeenCalledTimes(repull ? 2 : 1);
      if (!repull) {
        expect(fs.writeFileSync).not.toHaveBeenCalled();
        expect(mockExecSyncHolder.fn).not.toHaveBeenCalled();
      }
    } finally {
      process.exitCode = undefined;
    }
  });

  test('--sync-xml push always uses --set-upstream to keep remote tracking ref current', async () => {
    const statusResponse = { status: 'Found', transport_required: false };
    const postMock = jest.fn()
      .mockResolvedValueOnce(statusResponse)
      .mockResolvedValueOnce({
        success: 'X',
        message: 'Pull completed successfully',
        local_xml_files: [
          { path: '/src/', filename: 'zcl_test.clas.xml', data: encode('<xml>new</xml>') }
        ]
      })
      .mockResolvedValueOnce({
        success: 'X',
        message: 'Pull completed successfully',
        local_xml_files: []
      });

    mockExecSyncHolder.fn.mockImplementation((cmd) => {
      if (cmd === 'git rev-parse HEAD') return 'abc1234\n';
      if (cmd === 'git remote') return 'origin\n';
      if (cmd === 'git ls-remote origin "refs/heads/main"') return 'abc1234\trefs/heads/main\n'; // branch already pushed
      // primary push (with --set-upstream) succeeds
    });

    const pullCommand = require('../../src/commands/pull');
    const fs = require('fs');
    fs.readFileSync.mockImplementation((p) => p && p.includes('.abapgit-agent.json') ? '{}' : Buffer.from('<xml>old</xml>'));

    const ctx = makeXmlContext({ postMock });

    await pullCommand.execute(['--files', 'zcl_test.clas.abap', '--sync-xml'], ctx);

    // Attached branches retain upstream/tracking behavior with an explicit HEAD source.
    expect(mockExecSyncHolder.fn).toHaveBeenCalledWith(
      'git push --set-upstream origin HEAD:refs/heads/main --force-with-lease=refs/heads/main:abc1234',
      expect.any(Object)
    );

    // Re-pull happened: status + pull + re-pull = 3
    expect(postMock).toHaveBeenCalledTimes(3);

    const output = consoleOutput.join('\n');
    expect(output).toMatch(/Synced 1 XML file\(s\)/);
    expect(output).toMatch(/re-pulled/);
  });

  test('--sync-xml skips push and re-pull when no remote exists', async () => {
    const statusResponse = { status: 'Found', transport_required: false };
    const postMock = jest.fn()
      .mockResolvedValueOnce(statusResponse)
      .mockResolvedValueOnce({
        success: 'X',
        message: 'Pull completed successfully',
        local_xml_files: [
          { path: '/src/', filename: 'zcl_test.clas.xml', data: encode('<xml>new</xml>') }
        ]
      });

    mockExecSyncHolder.fn.mockImplementation((cmd) => {
      if (cmd === 'git rev-parse HEAD') return 'abc1234\n';
      if (cmd === 'git remote') return ''; // genuinely local-only, not an unreachable configured origin
      if (cmd === 'git ls-remote origin "refs/heads/main"') throw new Error('unexpected remote lookup');
      if (cmd === 'git push --set-upstream origin main') throw new Error('remote: repository not found');
    });

    const pullCommand = require('../../src/commands/pull');
    const fs = require('fs');
    fs.readFileSync.mockImplementation((p) => p && p.includes('.abapgit-agent.json') ? '{}' : Buffer.from('<xml>old</xml>'));

    const ctx = makeXmlContext({ postMock });

    await expect(
      pullCommand.execute(['--files', 'zcl_test.clas.abap', '--sync-xml'], ctx)
    ).resolves.not.toThrow();

    // No re-pull — only 2 HTTP calls (status + pull)
    expect(postMock).toHaveBeenCalledTimes(2);

    const output = consoleOutput.join('\n');
    expect(output).toMatch(/Synced 1 XML file\(s\)/);
    expect(output).toMatch(/Push skipped/);
    expect(output).not.toMatch(/re-pulled/);
  });

  test('--sync-xml uses an empty expected-SHA lease when branch not yet on remote', async () => {
    const statusResponse = { status: 'Found', transport_required: false };
    const postMock = jest.fn()
      .mockResolvedValueOnce(statusResponse)
      .mockResolvedValueOnce({
        success: 'X',
        message: 'Pull completed successfully',
        local_xml_files: [
          { path: '/src/', filename: 'zcl_test.clas.xml', data: encode('<xml>new</xml>') }
        ]
      })
      .mockResolvedValueOnce({
        success: 'X',
        message: 'Pull completed successfully',
        local_xml_files: []
      });

    mockExecSyncHolder.fn.mockImplementation((cmd) => {
      if (cmd === 'git rev-parse HEAD') return 'abc1234\n';
      if (cmd === 'git remote') return 'origin\n';
      if (cmd === 'git ls-remote origin "refs/heads/main"') return ''; // branch not yet on remote
      // New-branch push with an empty expected-SHA lease succeeds.
    });

    const pullCommand = require('../../src/commands/pull');
    const fs = require('fs');
    fs.readFileSync.mockImplementation((p) => p && p.includes('.abapgit-agent.json') ? '{}' : Buffer.from('<xml>old</xml>'));

    const ctx = makeXmlContext({ postMock });

    await pullCommand.execute(['--files', 'zcl_test.clas.abap', '--sync-xml'], ctx);

    // The remote must still be absent when creating the branch.
    expect(mockExecSyncHolder.fn).toHaveBeenCalledWith(
      'git push --set-upstream origin HEAD:refs/heads/main --force-with-lease=refs/heads/main:',
      expect.any(Object)
    );

    const output = consoleOutput.join('\n');
    expect(output).toMatch(/Synced 1 XML file\(s\)/);
    expect(output).toMatch(/re-pulled/);
  });

  test.each([
    ['stale info', false], ['Authentication failed', false], ['Could not resolve host', false],
    ['stale info', true], ['Authentication failed', true], ['Could not resolve host', true],
    ['remote lookup failed', true]
  ])('configured remote failure is not sync success (%s, json=%s)', async (message, json) => {
    const failure = new Error(message);
    const postMock = jest.fn();
    if (!json) postMock.mockResolvedValueOnce({ status: 'Found', transport_required: false });
    postMock.mockResolvedValueOnce({ SUCCESS: 'X', LOCAL_XML_FILES: [
      { PATH: '/src/', FILENAME: 'zrap.bdef.xml', DATA: encode('<xml>canonical</xml>') }
    ] });
    mockExecSyncHolder.fn.mockImplementation((cmd) => {
      if (cmd === 'git remote') return 'origin\n';
      if (cmd.startsWith('git ls-remote')) {
        if (message === 'remote lookup failed') throw failure;
        return 'abc1234\trefs/heads/main\n';
      }
      if (cmd === 'git rev-parse HEAD') return 'abc1234\n';
      if (cmd.startsWith('git push')) throw failure;
      return '';
    });
    try {
      const args = ['--files', 'zrap.bdef.asbdef', '--sync-xml', ...(json ? ['--json'] : [])];
      const run = require('../../src/commands/pull').execute(args, makeXmlContext({ postMock }));
      if (json) {
        await run;
        expect(consoleOutput).toHaveLength(1);
        expect(JSON.parse(consoleOutput[0])).toEqual({ success: false, message });
        expect(process.exitCode).toBe(1);
      } else {
        await expect(run).rejects.toThrow('process.exit(1)');
        expect(consoleOutput.join('\n')).not.toContain('Push skipped');
        expect(consoleOutput.join('\n')).not.toContain('re-pulled');
      }
      expect(postMock).toHaveBeenCalledTimes(json ? 1 : 2);
      if (message === 'remote lookup failed') {
        expect(require('fs').writeFileSync).not.toHaveBeenCalled();
      } else {
        expect(mockExecSyncHolder.fn).toHaveBeenCalledWith(
          'git push --set-upstream origin HEAD:refs/heads/main --force-with-lease=refs/heads/main:abc1234', expect.any(Object));
      }
    } finally { process.exitCode = undefined; }
  });

  test('--sync-xml does nothing when no files differ', async () => {
    const content = '<xml>same</xml>';

    const postMock = jest.fn().mockResolvedValue({
      success: 'X',
      message: 'Pull completed successfully',
      local_xml_files: [
        { path: '/src/', filename: 'zcl_test.clas.xml', data: encode(content) }
      ]
    });

    const pullCommand = require('../../src/commands/pull');
    const fs = require('fs');
    fs.readFileSync.mockImplementation((p) => p && p.includes('.abapgit-agent.json') ? '{}' : Buffer.from(content));

    const ctx = makeXmlContext({ postMock });

    await pullCommand.execute(['--files', 'zcl_test.clas.abap', '--sync-xml'], ctx);

    expect(fs.writeFileSync).not.toHaveBeenCalled();
    expect(mockExecSyncHolder.fn).not.toHaveBeenCalled();
    // postMock is called twice: once for status check, once for the actual pull
    expect(postMock).toHaveBeenCalledTimes(2);  });

  // ── uppercase keys (ABAP JSON) ──────────────────────────────────────────────

  test('handles uppercase LOCAL_XML_FILES from ABAP JSON serialization', async () => {
    const pullCommand = require('../../src/commands/pull');
    const fs = require('fs');
    fs.readFileSync.mockImplementation((p) => p && p.includes('.abapgit-agent.json') ? '{}' : Buffer.from('old'));

    const ctx = makeXmlContext({
      postResult: {
        success: 'X',
        message: 'Pull completed successfully',
        LOCAL_XML_FILES: [
          { PATH: '/src/', FILENAME: 'zcl_test.clas.xml', DATA: encode('new') }
        ]
      }
    });

    await pullCommand.execute(['--files', 'zcl_test.clas.abap'], ctx);

    const output = consoleOutput.join('\n');
    expect(output).toMatch(/1 XML file\(s\) differ/);
  });

  // ── --sync-xml flag detection ───────────────────────────────────────────────

  test('--sync-xml flag is detected in args', () => {
    const args = ['--files', 'zcl_test.clas.abap', '--sync-xml'];
    expect(args.includes('--sync-xml')).toBe(true);
  });

  test('--sync-xml flag absent by default', () => {
    const args = ['--files', 'zcl_test.clas.abap'];
    expect(args.includes('--sync-xml')).toBe(false);
  });
});

describe('Pull Command - Exclude Patterns', () => {
  let consoleOutput;
  let originalConsoleLog;

  beforeEach(() => {
    consoleOutput = [];
    originalConsoleLog = console.log;
    console.log = (...args) => consoleOutput.push(args.join(' '));
    jest.resetModules();
  });

  afterEach(() => {
    console.log = originalConsoleLog;
  });

  test('skips files matching exclude patterns and prints warning', async () => {
    jest.mock('../../src/config', () => ({
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      getSafeguards: jest.fn(() => ({ requireFilesForPull: false, disablePull: false, reason: null })),
      getConflictSettings: jest.fn(() => ({ mode: 'abort', reason: null })),
      getExcludePatterns: jest.fn(() => ['zcl_*_dpc*.clas.*']),
      isExcluded: jest.fn((f) => f.includes('_dpc')),
      getUnsupportedTypesFlag: jest.fn(() => false),
      isUnsupportedType: jest.fn(() => false)
    }));

    const pullCommand = require('../../src/commands/pull');
    const mockHttp = {
      fetchCsrfToken: jest.fn().mockResolvedValue('token'),
      post: jest.fn().mockResolvedValue({ SUCCESS: 'X', ACTIVATED_COUNT: 1, ACTIVATED_OBJECTS: [], LOG: [] }),
      get: jest.fn().mockResolvedValue({ body: '' })
    };
    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      AbapHttp: jest.fn(() => mockHttp),
      gitUtils: { getRemoteUrl: jest.fn(() => 'https://github.com/test/repo'), getBranch: jest.fn(() => 'main') },
      getSafeguards: jest.fn(() => ({ requireFilesForPull: false, disablePull: false, reason: null })),
      getConflictSettings: jest.fn(() => ({ mode: 'abort', reason: null })),
      getTransport: jest.fn(() => null)
    };

    await pullCommand.execute(
      ['--files', 'abap/zcl_zsegw_dpc.clas.abap,abap/zcl_normal.clas.abap', '--url', 'https://github.com/test/repo'],
      mockContext
    );

    const output = consoleOutput.join('\n');
    expect(output).toMatch(/Skipping 1 excluded file/);
    expect(output).toMatch(/zcl_zsegw_dpc\.clas\.abap/);

    // Only non-excluded file should be sent to ABAP
    const pullCall = mockHttp.post.mock.calls.find(c => c[0].includes('/pull'));
    const payload = pullCall ? pullCall[1] : null;
    expect(payload).not.toBeNull();
    expect(payload.files).not.toContain('abap/zcl_zsegw_dpc.clas.abap');
    expect(payload.files).toContain('abap/zcl_normal.clas.abap');
  });

  test('skips unsupported-type file when unsupportedTypes flag is true', async () => {
    jest.mock('../../src/config', () => ({
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      getSafeguards: jest.fn(() => ({ requireFilesForPull: false, disablePull: false, reason: null })),
      getConflictSettings: jest.fn(() => ({ mode: 'abort', reason: null })),
      getExcludePatterns: jest.fn(() => []),
      isExcluded: jest.fn(() => false),
      getUnsupportedTypesFlag: jest.fn(() => true),
      isUnsupportedType: jest.fn((f) => f.includes('.badi.'))
    }));

    const pullCommand = require('../../src/commands/pull');
    const mockHttp = {
      fetchCsrfToken: jest.fn().mockResolvedValue('token'),
      post: jest.fn().mockResolvedValue({ SUCCESS: 'X', ACTIVATED_COUNT: 1, ACTIVATED_OBJECTS: [], LOG: [] }),
      get: jest.fn().mockResolvedValue({ body: '' })
    };
    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      AbapHttp: jest.fn(() => mockHttp),
      gitUtils: { getRemoteUrl: jest.fn(() => 'https://github.com/test/repo'), getBranch: jest.fn(() => 'main') },
      getSafeguards: jest.fn(() => ({ requireFilesForPull: false, disablePull: false, reason: null })),
      getConflictSettings: jest.fn(() => ({ mode: 'abort', reason: null })),
      getTransport: jest.fn(() => null)
    };

    await pullCommand.execute(
      ['--files', 'abap/zfoo.badi.xml,abap/zcl_normal.clas.abap', '--url', 'https://github.com/test/repo'],
      mockContext
    );

    const output = consoleOutput.join('\n');
    expect(output).toMatch(/Skipping 1 excluded file/);
    expect(output).toMatch(/zfoo\.badi\.xml/);

    const pullCall = mockHttp.post.mock.calls.find(c => c[0].includes('/pull'));
    const payload = pullCall ? pullCall[1] : null;
    expect(payload).not.toBeNull();
    expect(payload.files).not.toContain('abap/zfoo.badi.xml');
    expect(payload.files).toContain('abap/zcl_normal.clas.abap');
  });
});
