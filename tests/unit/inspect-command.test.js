/**
 * Unit tests for inspect command in CLI
 * Tests the CLI parsing, file handling, and request building
 */

const verifiers = require('../helpers/output-verifiers');

// Mock fs module to fake file existence
jest.mock('fs', () => ({
  existsSync: jest.fn(() => true), // All files exist in tests
  readFileSync: jest.fn(() => 'mock file content'),
  mkdirSync: jest.fn(),
  writeFileSync: jest.fn()
}));

// Mock path module
jest.mock('path', () => ({
  isAbsolute: jest.fn(() => false),
  join: jest.fn((...args) => args.join('/')),
  resolve: jest.fn((...args) => '/' + args.join('/')),
  basename: jest.fn((p) => p.split('/').pop()),
  dirname: jest.fn((p) => p.split('/').slice(0, -1).join('/') || '.')
}));

// Mock process.exit to prevent tests from actually exiting
const mockExit = jest.spyOn(process, 'exit').mockImplementation((code) => {
  throw new Error(`process.exit(${code})`);
});

describe('Inspect Command - Logic Tests', () => {
  describe('File parsing', () => {
    test('parses class file for inspection', () => {
      const file = 'src/zcl_my_class.clas.abap';
      const baseName = file.split('/').pop();

      expect(baseName).toBe('zcl_my_class.clas.abap');
      expect(baseName.includes('.clas.')).toBe(true);
    });

    test('parses CDS view file', () => {
      const file = 'src/zc_my_view.ddls.asddls';
      const baseName = file.split('/').pop();

      expect(baseName.includes('.ddls.')).toBe(true);
    });

    test('extracts object name from file', () => {
      const file = 'zcl_test.clas.abap';
      const objName = file.split('.')[0].toUpperCase();

      expect(objName).toBe('ZCL_TEST');
    });
  });

  describe('Object type detection', () => {
    function detectObjectType(fileName) {
      if (fileName.includes('.clas.')) return 'CLAS';
      if (fileName.includes('.intf.')) return 'INTF';
      if (fileName.includes('.ddls.')) return 'DDLS';
      if (fileName.includes('.fugr.')) return 'FUGR';
      return null;
    }

    test('detects CLAS type', () => {
      const file = 'zcl_test.clas.abap';
      const objType = detectObjectType(file);

      expect(objType).toBe('CLAS');
    });

    test('detects INTF type', () => {
      const file = 'zif_test.intf.abap';
      const objType = detectObjectType(file);

      expect(objType).toBe('INTF');
    });

    test('detects DDLS type', () => {
      const file = 'zc_view.ddls.asddls';
      const objType = detectObjectType(file);

      expect(objType).toBe('DDLS');
    });

    test('detects FUGR type', () => {
      const file = 'ztest.fugr.xml';
      const objType = detectObjectType(file);

      expect(objType).toBe('FUGR');
    });
  });

  describe('Variant handling', () => {
    test('uses default variant if not specified', () => {
      const args = ['inspect', '--files', 'src/zcl_test.clas.abap'];
      const variantIndex = args.indexOf('--variant');
      const variant = variantIndex !== -1 ? args[variantIndex + 1] : null;

      expect(variant).toBeNull();
    });

    test('uses specified variant', () => {
      const args = ['inspect', '--files', 'src/zcl_test.clas.abap', '--variant', 'ALL_CHECKS'];
      const variantIndex = args.indexOf('--variant');
      const variant = args[variantIndex + 1];

      expect(variant).toBe('ALL_CHECKS');
    });

    test('handles EMPTY variant', () => {
      const args = ['inspect', '--variant', 'EMPTY'];
      const variantIndex = args.indexOf('--variant');
      const variant = args[variantIndex + 1];

      expect(variant).toBe('EMPTY');
    });

    test('CLI --variant overrides project config variant', () => {
      const variantArg = 'CLI_VARIANT';
      const inspectConfig = { variant: 'PROJECT_VARIANT' };
      const variant = variantArg || inspectConfig.variant || null;

      expect(variant).toBe('CLI_VARIANT');
    });

    test('falls back to project config variant when no --variant flag', () => {
      const variantArg = null;
      const inspectConfig = { variant: 'PROJECT_VARIANT' };
      const variant = variantArg || inspectConfig.variant || null;

      expect(variant).toBe('PROJECT_VARIANT');
    });

    test('variant is null when neither CLI flag nor project config set', () => {
      const variantArg = null;
      const inspectConfig = { variant: null };
      const variant = variantArg || inspectConfig.variant || null;

      expect(variant).toBeNull();
    });
  });

  describe('Response handling', () => {
    test('handles successful inspection with no errors', () => {
      const response = {
        success: 'X',
        results: [{
          object_type: 'CLAS',
          object_name: 'ZCL_TEST',
          success: 'X',
          errors: [],
          warnings: []
        }]
      };

      const success = response.success === 'X' || response.SUCCESS === 'X';
      const results = response.results || response.RESULTS || [];

      expect(success).toBe(true);
      expect(results[0].errors.length).toBe(0);
    });

    test('handles inspection with errors', () => {
      const response = {
        success: '',
        results: [{
          object_type: 'CLAS',
          object_name: 'ZCL_TEST',
          success: '',
          errors: [
            { line: 10, text: 'Syntax error' }
          ]
        }]
      };

      const success = response.success === 'X' || response.SUCCESS === 'X';
      const results = response.results || response.RESULTS || [];

      expect(success).toBe(false);
      expect(results[0].errors.length).toBeGreaterThan(0);
    });

    test('handles inspection with warnings', () => {
      const response = {
        success: 'X',
        results: [{
          object_type: 'CLAS',
          object_name: 'ZCL_TEST',
          success: 'X',
          errors: [],
          warnings: [
            { line: 5, text: 'Unused variable' }
          ]
        }]
      };

      const results = response.results || response.RESULTS || [];

      expect(results[0].warnings.length).toBeGreaterThan(0);
    });

    test('handles multiple objects in response', () => {
      const response = {
        success: 'X',
        results: [
          { object_name: 'ZCL_TEST1', success: 'X' },
          { object_name: 'ZCL_TEST2', success: 'X' }
        ]
      };

      const results = response.results || response.RESULTS || [];

      expect(results.length).toBe(2);
    });
  });

  describe('Error formatting', () => {
    test('formats error with line number', () => {
      const error = {
        line: 10,
        column: 5,
        text: 'Syntax error'
      };

      const line = error.line || error.LINE || '?';
      const column = error.column || error.COLUMN;
      const text = error.text || error.TEXT || 'Unknown error';

      expect(line).toBe(10);
      expect(text).toBeDefined();
    });

    test('formats error with method name', () => {
      const error = {
        line: 10,
        method_name: 'GET_DATA',
        text: 'Undefined variable'
      };

      const methodName = error.method_name || error.METHOD_NAME;

      expect(methodName).toBe('GET_DATA');
    });

    test('handles error without column', () => {
      const error = {
        line: 10,
        text: 'Error message'
      };

      const column = error.column || error.COLUMN;

      expect(column).toBeUndefined();
      expect(error.line).toBeDefined();
    });
  });

  describe('Multiple files handling', () => {
    test('handles inspecting multiple files', () => {
      const filesArg = 'src/zcl_class1.clas.abap,src/zcl_class2.clas.abap';
      const files = filesArg.split(',').map(f => f.trim());

      expect(files.length).toBe(2);
    });

    test('handles mixed file types', () => {
      const files = [
        'src/zcl_class.clas.abap',
        'src/zc_view.ddls.asddls',
        'src/zif_intf.intf.abap'
      ];

      const types = files.map(f => {
        if (f.includes('.clas.')) return 'CLAS';
        if (f.includes('.ddls.')) return 'DDLS';
        if (f.includes('.intf.')) return 'INTF';
        return null;
      });

      expect(types).toContain('CLAS');
      expect(types).toContain('DDLS');
      expect(types).toContain('INTF');
    });
  });
});

describe('Inspect Command - CLI Output Format', () => {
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

  test('output matches spec format for passed syntax check', async () => {
    const inspectCommand = require('../../src/commands/inspect');

    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      getInspectConfig: jest.fn(() => ({ variant: null, exclude: [], suppress: [] })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: jest.fn().mockResolvedValue([
          {
            OBJECT_TYPE: 'CLAS',
            OBJECT_NAME: 'ZCL_MY_CLASS',
            SUCCESS: true,
            ERROR_COUNT: 0,
            WARNING_COUNT: 0,
            ERRORS: [],
            WARNINGS: [],
            MESSAGE: 'Syntax check passed'
          }
        ])
      }))
    };

    await inspectCommand.execute(['--files', 'zcl_my_class.clas.abap'], mockContext);

    const output = consoleOutput.join('\n');

    // Verify format using verifier
    const verified = verifiers.verifyInspectOutput(output, 'ZCL_MY_CLASS');
    expect(verified).toBe(true);

    // Additional specific checks
    expect(output).toMatch(/✅/);
    expect(output).toMatch(/CLAS/);
    expect(output).toMatch(/ZCL_MY_CLASS/);
    expect(output).toMatch(/Syntax check passed/);
  });

  test('output matches spec format for syntax check with warnings', async () => {
    const inspectCommand = require('../../src/commands/inspect');

    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      getInspectConfig: jest.fn(() => ({ variant: null, exclude: [], suppress: [] })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: jest.fn().mockResolvedValue([
          {
            OBJECT_TYPE: 'CLAS',
            OBJECT_NAME: 'ZCL_MY_CLASS',
            SUCCESS: true,
            ERROR_COUNT: 0,
            WARNING_COUNT: 2,
            ERRORS: [],
            WARNINGS: [
              {
                SOBJNAME: 'ZCL_MY_CLASS========CM002',
                LINE: 49,
                COLUMN: 0,
                METHOD_NAME: 'MY_METHOD',
                TEXT: 'The exception CX_DD_DDL_READ is not caught'
              },
              {
                SOBJNAME: 'ZCL_MY_CLASS========CM002',
                LINE: 31,
                COLUMN: 0,
                METHOD_NAME: 'MY_METHOD',
                TEXT: 'Another warning'
              }
            ],
            MESSAGE: 'Syntax check passed with warnings'
          }
        ])
      }))
    };

    await inspectCommand.execute(['--files', 'zcl_my_class.clas.abap'], mockContext);

    const output = consoleOutput.join('\n');

    // Verify format
    const verified = verifiers.verifyInspectOutput(output, 'ZCL_MY_CLASS');
    expect(verified).toBe(true);

    // Specific checks for warnings
    expect(output).toMatch(/⚠️/);
    expect(output).toMatch(/Warnings:/);
    expect(output).toMatch(/─{20,}/); // Separator line
    expect(output).toMatch(/MY_METHOD/);
    expect(output).toMatch(/Line.*49/);
  });

  test('output matches spec format for failed syntax check', async () => {
    const inspectCommand = require('../../src/commands/inspect');

    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      getInspectConfig: jest.fn(() => ({ variant: null, exclude: [], suppress: [] })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: jest.fn().mockResolvedValue([
          {
            OBJECT_TYPE: 'CLAS',
            OBJECT_NAME: 'ZCL_MY_CLASS',
            SUCCESS: false,
            ERROR_COUNT: 1,
            WARNING_COUNT: 0,
            ERRORS: [
              {
                SOBJNAME: 'ZCL_MY_CLASS========CM002',
                LINE: 21,
                COLUMN: 12,
                METHOD_NAME: 'MY_METHOD',
                TEXT: 'Syntax error: Unknown statement'
              }
            ],
            WARNINGS: [],
            MESSAGE: 'Syntax check failed'
          }
        ])
      }))
    };

    await expect(
      inspectCommand.execute(['--files', 'zcl_my_class.clas.abap'], mockContext)
    ).rejects.toThrow('process.exit(1)');

    const output = consoleOutput.join('\n');

    // Verify format
    const verified = verifiers.verifyInspectOutput(output, 'ZCL_MY_CLASS');
    expect(verified).toBe(true);

    // Specific checks for errors
    expect(output).toMatch(/❌/);
    expect(output).toMatch(/Errors:/);
    expect(output).toMatch(/─{20,}/); // Separator line
    expect(output).toMatch(/Line.*21/);
    expect(output).toMatch(/Column.*12/);
    expect(output).toMatch(/Syntax error/);
  });

  test('JSON output mode suppresses progress messages', async () => {
    const inspectCommand = require('../../src/commands/inspect');

    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      getInspectConfig: jest.fn(() => ({ variant: null, exclude: [], suppress: [] })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: jest.fn().mockResolvedValue([
          {
            OBJECT_TYPE: 'CLAS',
            OBJECT_NAME: 'ZCL_MY_CLASS',
            SUCCESS: true,
            ERROR_COUNT: 0,
            ERRORS: [],
            WARNINGS: []
          }
        ])
      }))
    };

    await inspectCommand.execute(['--files', 'zcl_my_class.clas.abap', '--json'], mockContext);

    const output = consoleOutput.join('\n');

    // JSON mode should NOT show progress messages
    expect(output).not.toMatch(/Inspect for/i);
    expect(output).not.toMatch(/✅/);

    // Should only contain JSON
    expect(() => JSON.parse(output)).not.toThrow();
    const parsed = JSON.parse(output);
    expect(Array.isArray(parsed)).toBe(true);
    expect(parsed[0].OBJECT_TYPE).toBe('CLAS');
  });

  test('JSON output mode returns complete result array', async () => {
    const inspectCommand = require('../../src/commands/inspect');

    const mockResult = [
      {
        OBJECT_TYPE: 'CLAS',
        OBJECT_NAME: 'ZCL_CLASS1',
        SUCCESS: false,
        ERROR_COUNT: 2,
        ERRORS: [
          { LINE: '10', COLUMN: '5', TEXT: 'Variable not defined', METHOD_NAME: 'METHOD1' },
          { LINE: '25', COLUMN: '12', TEXT: 'Type mismatch', METHOD_NAME: 'METHOD2' }
        ],
        WARNINGS: [
          { LINE: '15', MESSAGE: 'Obsolete statement' }
        ]
      },
      {
        OBJECT_TYPE: 'INTF',
        OBJECT_NAME: 'ZIF_INTERFACE',
        SUCCESS: true,
        ERROR_COUNT: 0,
        ERRORS: [],
        WARNINGS: []
      }
    ];

    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      getInspectConfig: jest.fn(() => ({ variant: null, exclude: [], suppress: [] })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: jest.fn().mockResolvedValue(mockResult)
      }))
    };

    await inspectCommand.execute(['--files', 'zcl_class1.clas.abap,zif_interface.intf.abap', '--json'], mockContext);

    const output = consoleOutput.join('\n');
    const parsed = JSON.parse(output);

    // Verify structure
    expect(Array.isArray(parsed)).toBe(true);
    expect(parsed).toHaveLength(2);

    // Verify first result (with errors)
    expect(parsed[0].OBJECT_TYPE).toBe('CLAS');
    expect(parsed[0].ERROR_COUNT).toBe(2);
    expect(parsed[0].ERRORS).toHaveLength(2);
    expect(parsed[0].WARNINGS).toHaveLength(1);

    // Verify second result (no errors)
    expect(parsed[1].OBJECT_TYPE).toBe('INTF');
    expect(parsed[1].ERROR_COUNT).toBe(0);
  });
});

describe('Inspect Command - JUnit Output', () => {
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
    const fs = require('fs');
    fs.existsSync.mockReturnValue(true);
    fs.mkdirSync.mockReset();
    fs.writeFileSync.mockReset();
  });

  afterEach(() => {
    console.log = originalConsoleLog;
    console.error = originalConsoleError;
  });

  test('writes JUnit XML file when --junit-output is specified', async () => {
    const fs = require('fs');
    const inspectCommand = require('../../src/commands/inspect');

    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      getInspectConfig: jest.fn(() => ({ variant: null, exclude: [], suppress: [] })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: jest.fn().mockResolvedValue([{
          OBJECT_TYPE: 'CLAS',
          OBJECT_NAME: 'ZCL_MY_CLASS',
          SUCCESS: true,
          ERROR_COUNT: 0,
          ERRORS: [],
          WARNINGS: []
        }])
      }))
    };

    await inspectCommand.execute(
      ['--files', 'zcl_my_class.clas.abap', '--junit-output', 'reports/inspect.xml'],
      mockContext
    );

    expect(fs.writeFileSync).toHaveBeenCalledWith(
      expect.stringContaining('inspect.xml'),
      expect.stringContaining('<?xml version="1.0"'),
      'utf8'
    );
  });

  test('JUnit XML contains testsuite for each object', async () => {
    const fs = require('fs');
    const inspectCommand = require('../../src/commands/inspect');

    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      getInspectConfig: jest.fn(() => ({ variant: null, exclude: [], suppress: [] })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: jest.fn().mockResolvedValue([
          { OBJECT_TYPE: 'CLAS', OBJECT_NAME: 'ZCL_FOO', SUCCESS: true, ERROR_COUNT: 0, ERRORS: [], WARNINGS: [] },
          { OBJECT_TYPE: 'INTF', OBJECT_NAME: 'ZIF_BAR', SUCCESS: true, ERROR_COUNT: 0, ERRORS: [], WARNINGS: [] }
        ])
      }))
    };

    await inspectCommand.execute(
      ['--files', 'zcl_foo.clas.abap,zif_bar.intf.abap', '--junit-output', 'out.xml'],
      mockContext
    );

    const writtenXml = fs.writeFileSync.mock.calls[0][1];
    expect(writtenXml).toContain('ZCL_FOO');
    expect(writtenXml).toContain('ZIF_BAR');
    expect(writtenXml).toContain('<testsuite');
    expect(writtenXml).toContain('<testsuites>');
  });

  test('JUnit XML contains failure element for syntax errors', async () => {
    const fs = require('fs');
    const inspectCommand = require('../../src/commands/inspect');

    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      getInspectConfig: jest.fn(() => ({ variant: null, exclude: [], suppress: [] })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: jest.fn().mockResolvedValue([{
          OBJECT_TYPE: 'CLAS',
          OBJECT_NAME: 'ZCL_MY_CLASS',
          SUCCESS: false,
          ERROR_COUNT: 1,
          ERRORS: [{ LINE: '21', COLUMN: '12', TEXT: 'Field "LV_VAR" is unknown', METHOD_NAME: 'MY_METHOD' }],
          WARNINGS: []
        }])
      }))
    };

    await expect(
      inspectCommand.execute(['--files', 'zcl_my_class.clas.abap', '--junit-output', 'out.xml'], mockContext)
    ).rejects.toThrow('process.exit(1)');

    const writtenXml = fs.writeFileSync.mock.calls[0][1];
    expect(writtenXml).toContain('<failure');
    expect(writtenXml).toContain('SyntaxError');
    expect(writtenXml).toContain('MY_METHOD');
    expect(writtenXml).toContain('LV_VAR');
  });

  test('JUnit XML testcase name uses check_class/check_code for findings', async () => {
    const fs = require('fs');
    const inspectCommand = require('../../src/commands/inspect');

    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      getInspectConfig: jest.fn(() => ({ variant: null, exclude: [], suppress: [] })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: jest.fn().mockResolvedValue([{
          OBJECT_TYPE: 'CLAS',
          OBJECT_NAME: 'ZCL_MY_CLASS',
          SUCCESS: false,
          ERROR_COUNT: 1,
          ERRORS: [{
            LINE: '49', COLUMN: '0', TEXT: 'Exception not caught',
            METHOD_NAME: 'MY_METHOD', CHECK_CLASS: 'CL_CI_TEST_EXCEPTION', CHECK_CODE: 'UNHANDLED_01'
          }],
          WARNINGS: [{
            LINE: '26', TEXT: 'Buffer bypass',
            METHOD_NAME: 'MY_METHOD', CHECK_CLASS: 'CL_CI_TEST_SELECT_TAW_BYBUF', CHECK_CODE: '0051'
          }]
        }])
      }))
    };

    await expect(
      inspectCommand.execute(['--files', 'zcl_my_class.clas.abap', '--junit-output', 'out.xml'], mockContext)
    ).rejects.toThrow('process.exit(1)');

    const writtenXml = fs.writeFileSync.mock.calls[0][1];
    expect(writtenXml).toContain('name="CL_CI_TEST_EXCEPTION/UNHANDLED_01"');
    // Warnings are aggregated into a single <system-out> testcase under default
    // 'info' mode — the check_class/check_code is rendered inside the text.
    expect(writtenXml).toContain('CL_CI_TEST_SELECT_TAW_BYBUF/0051');
    expect(writtenXml).toContain('<system-out>');
  });

  test('JUnit XML clean object uses "Syntax check" testcase name with class-first classname', async () => {
    const fs = require('fs');
    const inspectCommand = require('../../src/commands/inspect');

    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      getInspectConfig: jest.fn(() => ({ variant: null, exclude: [], suppress: [] })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: jest.fn().mockResolvedValue([{
          OBJECT_TYPE: 'CLAS', OBJECT_NAME: 'ZCL_CLEAN',
          SUCCESS: true, ERROR_COUNT: 0, ERRORS: [], WARNINGS: []
        }])
      }))
    };

    await inspectCommand.execute(
      ['--files', 'zcl_clean.clas.abap', '--junit-output', 'out.xml'],
      mockContext
    );

    const writtenXml = fs.writeFileSync.mock.calls[0][1];
    expect(writtenXml).toContain('name="Syntax check"');
    expect(writtenXml).toContain('classname="ZCL_CLEAN.Inspect"');
  });

  test('JUnit XML escapes special XML characters', async () => {
    const fs = require('fs');
    const inspectCommand = require('../../src/commands/inspect');

    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      getInspectConfig: jest.fn(() => ({ variant: null, exclude: [], suppress: [] })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: jest.fn().mockResolvedValue([{
          OBJECT_TYPE: 'CLAS',
          OBJECT_NAME: 'ZCL_MY_CLASS',
          SUCCESS: false,
          ERROR_COUNT: 1,
          ERRORS: [{ LINE: '5', COLUMN: '1', TEXT: 'Use ">" instead of \'<\'', METHOD_NAME: 'M' }],
          WARNINGS: []
        }])
      }))
    };

    await expect(
      inspectCommand.execute(['--files', 'zcl_my_class.clas.abap', '--junit-output', 'out.xml'], mockContext)
    ).rejects.toThrow('process.exit(1)');

    const writtenXml = fs.writeFileSync.mock.calls[0][1];
    expect(writtenXml).not.toContain('Use ">');      // raw > in attribute is ok but < must be escaped
    expect(writtenXml).toContain('&lt;');
    expect(writtenXml).toContain('&quot;');
  });

  test('creates output directory if it does not exist', async () => {
    const fs = require('fs');
    fs.existsSync.mockReturnValue(false);
    const inspectCommand = require('../../src/commands/inspect');

    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      getInspectConfig: jest.fn(() => ({ variant: null, exclude: [], suppress: [] })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: jest.fn().mockResolvedValue([{
          OBJECT_TYPE: 'CLAS', OBJECT_NAME: 'ZCL_FOO',
          SUCCESS: true, ERROR_COUNT: 0, ERRORS: [], WARNINGS: []
        }])
      }))
    };

    await inspectCommand.execute(
      ['--files', 'zcl_foo.clas.abap', '--junit-output', 'reports/sub/out.xml'],
      mockContext
    );

    expect(fs.mkdirSync).toHaveBeenCalledWith(expect.any(String), { recursive: true });
  });

  test('still prints normal output when --junit-output is set', async () => {
    const inspectCommand = require('../../src/commands/inspect');

    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      getInspectConfig: jest.fn(() => ({ variant: null, exclude: [], suppress: [] })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: jest.fn().mockResolvedValue([{
          OBJECT_TYPE: 'CLAS', OBJECT_NAME: 'ZCL_FOO',
          SUCCESS: true, ERROR_COUNT: 0, ERRORS: [], WARNINGS: []
        }])
      }))
    };

    await inspectCommand.execute(
      ['--files', 'zcl_foo.clas.abap', '--junit-output', 'out.xml'],
      mockContext
    );

    const output = consoleOutput.join('\n');
    expect(output).toContain('ZCL_FOO');
    expect(output).toContain('Syntax check passed');
    expect(output).toContain('JUnit report written to');
  });

  test('excludes files matching inspect.exclude patterns', async () => {
    const inspectCommand = require('../../src/commands/inspect');

    const mockPost = jest.fn().mockResolvedValue([{
      OBJECT_TYPE: 'CLAS', OBJECT_NAME: 'ZCL_KEPT',
      SUCCESS: true, ERROR_COUNT: 0, ERRORS: [], WARNINGS: []
    }]);

    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      getInspectConfig: jest.fn(() => ({ variant: null, exclude: ['zcl_skip_*', 'zcl_exact'] })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: mockPost
      }))
    };

    await inspectCommand.execute(
      ['--files', 'zcl_kept.clas.abap,zcl_skip_this.clas.abap,zcl_exact.clas.abap'],
      mockContext
    );

    // Only zcl_kept should reach the API
    expect(mockPost).toHaveBeenCalledTimes(1);
    const postedFiles = mockPost.mock.calls[0][1].files;
    expect(postedFiles).toEqual(['ZCL_KEPT.CLAS.ABAP']);

    const output = consoleOutput.join('\n');
    expect(output).toContain('Skipped 2 file(s) excluded');
  });

  test('outputs empty JSON when all files are excluded', async () => {
    const inspectCommand = require('../../src/commands/inspect');

    const mockPost = jest.fn();

    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      getInspectConfig: jest.fn(() => ({ variant: null, exclude: ['zcl_*'], suppress: [] })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: mockPost
      }))
    };

    await inspectCommand.execute(
      ['--files', 'zcl_foo.clas.abap', '--json'],
      mockContext
    );

    // Should not call the API
    expect(mockPost).not.toHaveBeenCalled();
    const output = consoleOutput.join('\n');
    expect(output).toContain('[]');
  });

  test('suppress downgrades matching errors to infos', async () => {
    const inspectCommand = require('../../src/commands/inspect');

    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      getInspectConfig: jest.fn(() => ({
        variant: null, exclude: [],
        suppress: [{ object: 'zcl_foo', message: '*pragma*' }]
      })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: jest.fn().mockResolvedValue([{
          OBJECT_TYPE: 'CLAS', OBJECT_NAME: 'ZCL_FOO',
          SUCCESS: false, ERROR_COUNT: 2,
          ERRORS: [
            { LINE: '10', TEXT: 'Missing pragma ##NO_TEXT' },
            { LINE: '20', TEXT: 'Variable not used' }
          ],
          WARNINGS: [], INFOS: []
        }])
      }))
    };

    await inspectCommand.execute(
      ['--files', 'zcl_foo.clas.abap', '--json'],
      mockContext
    );

    const output = JSON.parse(consoleOutput.join(''));
    const result = output[0];
    // Pragma error should be downgraded: removed from ERRORS, added to INFOS
    expect(result.ERROR_COUNT).toBe(1);
    expect(result.ERRORS).toHaveLength(1);
    expect(result.ERRORS[0].TEXT).toBe('Variable not used');
    expect(result.INFOS).toHaveLength(1);
    expect(result.INFOS[0].MESSAGE).toContain('[suppressed]');
    expect(result.INFOS[0].MESSAGE).toContain('pragma');
  });

  test('suppress does not affect non-matching objects', async () => {
    const inspectCommand = require('../../src/commands/inspect');

    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      getInspectConfig: jest.fn(() => ({
        variant: null, exclude: [],
        suppress: [{ object: 'zcl_other', message: '*' }]
      })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: jest.fn().mockResolvedValue([{
          OBJECT_TYPE: 'CLAS', OBJECT_NAME: 'ZCL_FOO',
          SUCCESS: false, ERROR_COUNT: 1,
          ERRORS: [{ LINE: '10', TEXT: 'Some error' }],
          WARNINGS: [], INFOS: []
        }])
      }))
    };

    await inspectCommand.execute(
      ['--files', 'zcl_foo.clas.abap', '--json'],
      mockContext
    );

    const output = JSON.parse(consoleOutput.join(''));
    // Rule targets zcl_other, not zcl_foo — errors should remain
    expect(output[0].ERROR_COUNT).toBe(1);
    expect(output[0].ERRORS).toHaveLength(1);
  });

});

describe('Inspect Command - Object support boundaries', () => {
  let log, error, post, context;

  beforeEach(() => {
    jest.clearAllMocks();
    log = jest.spyOn(console, 'log').mockImplementation(() => {});
    error = jest.spyOn(console, 'error').mockImplementation(() => {});
    post = jest.fn().mockResolvedValue([]);
    context = {
      loadConfig: jest.fn(() => ({})),
      getInspectConfig: jest.fn(() => ({ variant: null, exclude: [], suppress: [] })),
      AbapHttp: jest.fn(() => ({ fetchCsrfToken: jest.fn().mockResolvedValue('token'), post }))
    };
  });

  afterEach(() => { log.mockRestore(); error.mockRestore(); process.exitCode = undefined; });

  test.each(['pinf', 'suso', 'msag', 'doma', 'dtel', 'ttyp', 'tabl'])
    ('skips %s XML in a mixed batch, including uppercase paths', async type => {
      await require('../../src/commands/inspect').execute([
        '--files', `src/zobject.${type}.xml,SRC/ZOTHER.${type.toUpperCase()}.XML,src/zkept.clas.abap`, '--json'
      ], context);
      expect(post).toHaveBeenCalledTimes(1);
      expect(post).toHaveBeenCalledWith('/sap/bc/z_abapgit_agent/inspect',
        expect.objectContaining({ files: ['ZKEPT.CLAS.ABAP'] }), { csrfToken: 'token' });
      expect(JSON.parse(log.mock.calls[0][0])).toEqual([]);
    });

  test('all XML-only inputs produce no inspection request', async () => {
    await require('../../src/commands/inspect').execute([
      '--files', 'src/ztable.tabl.xml,src/ztype.dtel.xml', '--json'
    ], context);
    expect(post).not.toHaveBeenCalled();
    expect(JSON.parse(log.mock.calls[0][0])).toEqual([]);
    // Current behavior still obtains a CSRF token; this is not a no-network guarantee.
  });

  test('forwards RAP identities without claiming native SCI coverage', async () => {
    await require('../../src/commands/inspect').execute([
      '--files', 'src/zrap.bdef.asbdef,src/zservice.srvd.srvdsrv,src/zrap.ddlx.asddlxs', '--json'
    ], context);
    expect(post).toHaveBeenCalledWith('/sap/bc/z_abapgit_agent/inspect',
      expect.objectContaining({ files: ['ZRAP.BDEF.ASBDEF', 'ZSERVICE.SRVD.SRVDSRV', 'ZRAP.DDLX.ASDDLXS'] }),
      { csrfToken: 'token' });
  });
});

describe('Chunking', () => {
  let consoleOutput;
  const originalConsoleLog = console.log;
  const originalConsoleError = console.error;

  beforeEach(() => {
    jest.resetModules();
    consoleOutput = [];
    console.log = (...args) => consoleOutput.push(args.join(' '));
    console.error = (...args) => consoleOutput.push(args.join(' '));
  });

  afterEach(() => {
    console.log = originalConsoleLog;
    console.error = originalConsoleError;
  });

  test('splits 25 files into 3 chunks of at most 10, making 3 POST requests', async () => {
    const inspectCommand = require('../../src/commands/inspect');

    const files = Array.from({ length: 25 }, (_, i) => `zcl_class_${i + 1}.clas.abap`);

    const mockPost = jest.fn().mockImplementation((url, data) =>
      Promise.resolve(
        data.files.map(name => ({
          OBJECT_TYPE: 'CLAS',
          OBJECT_NAME: name.replace('.CLAS.ABAP', ''),
          SUCCESS: true,
          ERROR_COUNT: 0,
          ERRORS: [],
          WARNINGS: []
        }))
      )
    );

    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      getInspectConfig: jest.fn(() => ({ variant: null, exclude: [], suppress: [] })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: mockPost
      }))
    };

    await inspectCommand.execute(['--files', files.join(','), '--json'], mockContext);

    // 25 files / 10 per chunk = 3 POST calls
    expect(mockPost).toHaveBeenCalledTimes(3);
    expect(mockPost.mock.calls[0][1].files).toHaveLength(10);
    expect(mockPost.mock.calls[1][1].files).toHaveLength(10);
    expect(mockPost.mock.calls[2][1].files).toHaveLength(5);

    // Combined result has all 25 objects
    const result = JSON.parse(consoleOutput.join(''));
    expect(result).toHaveLength(25);
  });
});

describe('Inspect Command - check ID hint display', () => {
  let consoleOutput;
  const originalConsoleLog = console.log;
  const originalConsoleError = console.error;

  beforeEach(() => {
    jest.resetModules();
    consoleOutput = [];
    console.log = (...args) => consoleOutput.push(args.join(' '));
    console.error = (...args) => consoleOutput.push(args.join(' '));
  });

  afterEach(() => {
    console.log = originalConsoleLog;
    console.error = originalConsoleError;
  });

  test('shows [check_class/check_code] and --doc hint for warning with check_code', async () => {
    const inspectCommand = require('../../src/commands/inspect');

    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      getInspectConfig: jest.fn(() => ({ variant: null, exclude: [], suppress: [] })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: jest.fn().mockResolvedValue([{
          OBJECT_TYPE: 'CLAS',
          OBJECT_NAME: 'ZCL_MY_CLASS',
          SUCCESS: true,
          ERROR_COUNT: 0,
          WARNING_COUNT: 1,
          ERRORS: [],
          WARNINGS: [{
            LINE: '10',
            TEXT: 'Unhandled exception',
            METHOD_NAME: 'MY_METHOD',
            CHECK_CLASS: 'CL_CI_TEST_EXCEPTION',
            CHECK_CODE: 'UNHANDLED_01'
          }],
          INFOS: []
        }])
      }))
    };

    await inspectCommand.execute(['--files', 'zcl_my_class.clas.abap'], mockContext);

    const output = consoleOutput.join('\n');
    expect(output).toContain('[CL_CI_TEST_EXCEPTION/UNHANDLED_01]');
    expect(output).toContain('→ abapgit-agent inspect --doc CL_CI_TEST_EXCEPTION/UNHANDLED_01');
  });

  test('does not show --doc hint for warning without check_code', async () => {
    const inspectCommand = require('../../src/commands/inspect');

    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      getInspectConfig: jest.fn(() => ({ variant: null, exclude: [], suppress: [] })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: jest.fn().mockResolvedValue([{
          OBJECT_TYPE: 'CLAS',
          OBJECT_NAME: 'ZCL_MY_CLASS',
          SUCCESS: true,
          ERROR_COUNT: 0,
          WARNING_COUNT: 1,
          ERRORS: [],
          WARNINGS: [{
            LINE: '10',
            TEXT: 'Some warning',
            METHOD_NAME: 'MY_METHOD'
          }],
          INFOS: []
        }])
      }))
    };

    await inspectCommand.execute(['--files', 'zcl_my_class.clas.abap'], mockContext);

    const output = consoleOutput.join('\n');
    expect(output).not.toContain('--doc');
    expect(output).not.toContain('[/');
  });

  test('shows [check_class/check_code] hint for errors too', async () => {
    const inspectCommand = require('../../src/commands/inspect');

    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      getInspectConfig: jest.fn(() => ({ variant: null, exclude: [], suppress: [] })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: jest.fn().mockResolvedValue([{
          OBJECT_TYPE: 'CLAS',
          OBJECT_NAME: 'ZCL_MY_CLASS',
          SUCCESS: false,
          ERROR_COUNT: 1,
          ERRORS: [{
            LINE: '5',
            COLUMN: '1',
            TEXT: 'Syntax error',
            METHOD_NAME: 'MY_METHOD',
            CHECK_CLASS: 'CL_CI_TEST_SYNTAX',
            CHECK_CODE: 'SYNTAX_01'
          }],
          WARNINGS: [],
          INFOS: []
        }])
      }))
    };

    await expect(
      inspectCommand.execute(['--files', 'zcl_my_class.clas.abap'], mockContext)
    ).rejects.toThrow('process.exit(1)');

    const output = consoleOutput.join('\n');
    expect(output).toContain('[CL_CI_TEST_SYNTAX/SYNTAX_01]');
    expect(output).toContain('→ abapgit-agent inspect --doc CL_CI_TEST_SYNTAX/SYNTAX_01');
  });
});

describe('Inspect Command - --doc mode', () => {
  let consoleOutput;
  const originalConsoleLog = console.log;
  const originalConsoleError = console.error;

  beforeEach(() => {
    jest.resetModules();
    consoleOutput = [];
    console.log = (...args) => consoleOutput.push(args.join(' '));
    console.error = (...args) => consoleOutput.push(args.join(' '));
  });

  afterEach(() => {
    console.log = originalConsoleLog;
    console.error = originalConsoleError;
  });

  test('--doc calls /sap/bc/z_abapgit_agent/insp_doc with check_class and check_code', async () => {
    const inspectCommand = require('../../src/commands/inspect');

    const mockPost = jest.fn().mockResolvedValue({
      TITLE: 'Unhandled exception',
      TEXT: 'The exception is not caught.'
    });

    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      getInspectConfig: jest.fn(() => ({ variant: null, exclude: [], suppress: [] })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: mockPost
      }))
    };

    await inspectCommand.execute(
      ['--doc', 'CL_CI_TEST_EXCEPTION/UNHANDLED_01'],
      mockContext
    );

    expect(mockPost).toHaveBeenCalledWith(
      '/sap/bc/z_abapgit_agent/insp_doc',
      { check_class: 'CL_CI_TEST_EXCEPTION', check_code: 'UNHANDLED_01' },
      expect.objectContaining({ csrfToken: 'token123' })
    );
  });

  test('--doc prints title and plain text', async () => {
    const inspectCommand = require('../../src/commands/inspect');

    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      getInspectConfig: jest.fn(() => ({ variant: null, exclude: [], suppress: [] })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: jest.fn().mockResolvedValue({
          TITLE: 'Unhandled exception',
          TEXT: 'The exception is not caught.'
        })
      }))
    };

    await inspectCommand.execute(
      ['--doc', 'CL_CI_TEST_EXCEPTION/UNHANDLED_01'],
      mockContext
    );

    const output = consoleOutput.join('\n');
    expect(output).toContain('Unhandled exception');
    expect(output).toContain('The exception is not caught.');
  });

  test('--doc strips HTML tags and ITF placeholders from text', async () => {
    const inspectCommand = require('../../src/commands/inspect');

    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      getInspectConfig: jest.fn(() => ({ variant: null, exclude: [], suppress: [] })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: jest.fn().mockResolvedValue({
          TITLE: 'Check doc',
          TEXT: '<AB>Bold text</AB> &WHAT_FOR& normal &lt;text&gt;'
        })
      }))
    };

    await inspectCommand.execute(
      ['--doc', 'CL_CI_TEST_FOO/FOO_01'],
      mockContext
    );

    const output = consoleOutput.join('\n');
    expect(output).not.toContain('<AB>');
    expect(output).not.toContain('&WHAT_FOR&');
    expect(output).not.toContain('&lt;');
    expect(output).toContain('Bold text');
    expect(output).toContain('<text>');
  });

  test('--doc shows "No documentation available." when text is empty', async () => {
    const inspectCommand = require('../../src/commands/inspect');

    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      getInspectConfig: jest.fn(() => ({ variant: null, exclude: [], suppress: [] })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: jest.fn().mockResolvedValue({ TITLE: '', TEXT: '' })
      }))
    };

    await inspectCommand.execute(
      ['--doc', 'CL_CI_TEST_FOO/FOO_01'],
      mockContext
    );

    const output = consoleOutput.join('\n');
    expect(output).toContain('No documentation available.');
  });

  test('--doc exits with error when argument is missing /', async () => {
    const inspectCommand = require('../../src/commands/inspect');

    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      getInspectConfig: jest.fn(() => ({ variant: null, exclude: [], suppress: [] })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: jest.fn()
      }))
    };

    await expect(
      inspectCommand.execute(['--doc', 'INVALID_NO_SLASH'], mockContext)
    ).rejects.toThrow('process.exit(1)');

    const output = consoleOutput.join('\n');
    expect(output).toContain('--doc requires');
  });
});

// ─────────────────────────────────────────────────────────────────────────────
// JUnit "warnings" mode — option A
//
// When the project config sets `inspect.warnings = "info"` (default), a class
// with only warnings should produce a JUnit XML where `failures="0"` so that
// Jenkins keeps the build GREEN. When `inspect.warnings = "failure"` (legacy
// opt-in), warnings continue to be `<failure type="Warning">` elements and
// the build is marked UNSTABLE.
// ─────────────────────────────────────────────────────────────────────────────
describe('buildInspectJUnit — warnings mode', () => {
  // Reset module-level fs/path mocks so the require below picks up cleanly.
  beforeEach(() => {
    jest.resetModules();
  });

  function build(warningsMode) {
    const inspect = require('../../src/commands/inspect');
    const results = [
      {
        OBJECT_TYPE: 'CLAS',
        OBJECT_NAME: 'ZCL_FOO',
        ERROR_COUNT: 0,
        ERRORS: [],
        WARNINGS: [
          {
            LINE: 12,
            MESSAGE: 'ABAP Doc comment is in the wrong position.',
            CHECK_CLASS: 'CL_CI_TEST_SYNTAX_CHECK',
            CHECK_CODE: 'MESSAGEGDT'
          },
          {
            LINE: 30,
            MESSAGE: 'ABAP Doc comment is in the wrong position.',
            CHECK_CLASS: 'CL_CI_TEST_SYNTAX_CHECK',
            CHECK_CODE: 'MESSAGEGDT'
          }
        ]
      }
    ];
    return inspect._buildInspectJUnit(results, { warnings: warningsMode });
  }

  test("default 'info' mode produces failures=\"0\" when only warnings present", () => {
    const xml = build('info');
    expect(xml).toMatch(/<testsuite[^>]+failures="0"/);
    expect(xml).not.toContain('<failure type="Warning"');
    // Aggregated <system-out> testcase carries warning text
    expect(xml).toContain('<system-out>');
    expect(xml).toContain('Warnings (2)');
    expect(xml).toContain('ABAP Doc comment is in the wrong position');
  });

  test("'failure' mode keeps legacy <failure type=\"Warning\"> per warning", () => {
    const xml = build('failure');
    // failures="2" — one per warning
    expect(xml).toMatch(/<testsuite[^>]+failures="2"/);
    const failureCount = (xml.match(/<failure type="Warning"/g) || []).length;
    expect(failureCount).toBe(2);
    // No aggregated system-out in legacy mode
    expect(xml).not.toContain('<system-out>');
  });

  test("'info' mode still emits <failure type=\"SyntaxError\"> for actual errors", () => {
    const inspect = require('../../src/commands/inspect');
    const xml = inspect._buildInspectJUnit([{
      OBJECT_TYPE: 'CLAS', OBJECT_NAME: 'ZCL_FOO',
      ERROR_COUNT: 1,
      ERRORS: [{ LINE: 5, COLUMN: 1, TEXT: 'syntax error' }],
      WARNINGS: [{ LINE: 7, MESSAGE: 'minor warning' }]
    }], { warnings: 'info' });
    expect(xml).toContain('<failure type="SyntaxError"');
    expect(xml).not.toContain('<failure type="Warning"');
    // failures=1 (only the error counts), not 2
    expect(xml).toMatch(/<testsuite[^>]+failures="1"/);
  });

  test("class with neither errors nor warnings emits a single passed testcase", () => {
    const inspect = require('../../src/commands/inspect');
    const xml = inspect._buildInspectJUnit([{
      OBJECT_TYPE: 'CLAS', OBJECT_NAME: 'ZCL_CLEAN',
      ERROR_COUNT: 0, ERRORS: [], WARNINGS: []
    }], { warnings: 'info' });
    expect(xml).toMatch(/<testsuite[^>]+tests="1"\s+failures="0"/);
    expect(xml).toContain('Syntax check');
    expect(xml).not.toContain('<failure');
    expect(xml).not.toContain('<system-out>');
  });

  test("default (no options arg) behaves like 'info' mode", () => {
    const inspect = require('../../src/commands/inspect');
    const xml = inspect._buildInspectJUnit([{
      OBJECT_TYPE: 'CLAS', OBJECT_NAME: 'ZCL_FOO',
      ERROR_COUNT: 0, ERRORS: [],
      WARNINGS: [{ LINE: 12, MESSAGE: 'minor' }]
    }]);
    expect(xml).toMatch(/<testsuite[^>]+failures="0"/);
    expect(xml).not.toContain('<failure type="Warning"');
  });
});

// ─────────────────────────────────────────────────────────────────────────────
// getInspectConfig — `warnings` field
// ─────────────────────────────────────────────────────────────────────────────
describe('getInspectConfig — warnings field', () => {
  beforeEach(() => {
    jest.resetModules();
  });

  test("defaults to 'info' when no config", () => {
    const fs = require('fs');
    fs.existsSync.mockReturnValue(false);
    const { getInspectConfig } = require('../../src/config');
    expect(getInspectConfig().warnings).toBe('info');
  });

  test("defaults to 'info' when inspect section missing", () => {
    const fs = require('fs');
    fs.existsSync.mockImplementation((p) => p.includes('abapgit-agent.json'));
    fs.readFileSync.mockReturnValue(JSON.stringify({ project: {} }));
    const { getInspectConfig } = require('../../src/config');
    expect(getInspectConfig().warnings).toBe('info');
  });

  test("'failure' is honoured", () => {
    const fs = require('fs');
    fs.existsSync.mockImplementation((p) => p.includes('abapgit-agent.json'));
    fs.readFileSync.mockReturnValue(JSON.stringify({
      inspect: { warnings: 'failure' }
    }));
    const { getInspectConfig } = require('../../src/config');
    expect(getInspectConfig().warnings).toBe('failure');
  });

  test("invalid value falls back to 'info'", () => {
    const fs = require('fs');
    fs.existsSync.mockImplementation((p) => p.includes('abapgit-agent.json'));
    fs.readFileSync.mockReturnValue(JSON.stringify({
      inspect: { warnings: 'whatever' }
    }));
    const { getInspectConfig } = require('../../src/config');
    expect(getInspectConfig().warnings).toBe('info');
  });
});
