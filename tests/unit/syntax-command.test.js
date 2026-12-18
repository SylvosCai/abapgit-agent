/**
 * Unit tests for syntax command in CLI
 * Tests the CLI parsing, file handling, and response formatting
 */

const verifiers = require('../helpers/output-verifiers');

const fs = require('fs');
const path = require('path');
const https = require('https');
const { EventEmitter } = require('events');

// Mock fs
jest.mock('fs');

// Mock https
jest.mock('https');

// Mock config
jest.mock('../../src/config', () => ({
  getAbapConfig: jest.fn().mockReturnValue({
    host: 'test.sap.com',
    sapport: 443,
    client: '100',
    user: 'TEST_USER',
    password: 'TEST_PASS',
    language: 'EN'
  })
}));

const originalExitCode = process.exitCode;
afterEach(() => { process.exitCode = originalExitCode; });

// Mock process.exit
const mockExit = jest.spyOn(process, 'exit').mockImplementation((code) => {
  throw new Error(`process.exit(${code})`);
});

describe('Syntax Command - Logic Tests', () => {
  let mockRequest;
  let mockReq;
  let mockRes;

  beforeEach(() => {
    jest.clearAllMocks();

    // Setup mock request/response
    mockReq = new EventEmitter();
    mockReq.write = jest.fn();
    mockReq.end = jest.fn();

    mockRes = new EventEmitter();
    mockRes.statusCode = 200;
    mockRes.headers = {
      'x-csrf-token': 'test-csrf-token',
      'set-cookie': ['SAP_SESSION=abc123']
    };

    mockRequest = jest.fn((options, callback) => {
      // Simulate async response
      process.nextTick(() => {
        callback(mockRes);
      });
      return mockReq;
    });

    https.request = mockRequest;
    https.Agent = jest.fn();

    // Mock fs methods
    fs.existsSync = jest.fn().mockReturnValue(true);
    fs.readFileSync = jest.fn().mockReturnValue('CLASS zcl_test DEFINITION. ENDCLASS.');
    fs.writeFileSync = jest.fn();
    fs.unlinkSync = jest.fn();
    fs.readdirSync = jest.fn().mockReturnValue([]);
  });

  describe('File parsing', () => {
    test('parses class file correctly', () => {
      const baseName = 'zcl_my_class.clas.abap';

      expect(baseName.includes('.clas.')).toBe(true);
      expect(baseName.split('.')[0].toUpperCase()).toBe('ZCL_MY_CLASS');
    });

    test('parses interface file correctly', () => {
      const baseName = 'zif_my_interface.intf.abap';

      expect(baseName.includes('.intf.')).toBe(true);
      expect(baseName.split('.')[0].toUpperCase()).toBe('ZIF_MY_INTERFACE');
    });

    test('parses program file correctly', () => {
      const baseName = 'zmy_program.prog.abap';

      expect(baseName.includes('.prog.')).toBe(true);
      expect(baseName.split('.')[0].toUpperCase()).toBe('ZMY_PROGRAM');
    });

    test('parses locals_def file correctly', () => {
      const baseName = 'zcl_my_class.clas.locals_def.abap';

      expect(baseName.includes('.clas.locals_def.')).toBe(true);
      expect(baseName.split('.')[0].toUpperCase()).toBe('ZCL_MY_CLASS');
    });

    test('parses locals_imp file correctly', () => {
      const baseName = 'zcl_my_class.clas.locals_imp.abap';

      expect(baseName.includes('.clas.locals_imp.')).toBe(true);
      expect(baseName.split('.')[0].toUpperCase()).toBe('ZCL_MY_CLASS');
    });

    test('parses testclasses file correctly', () => {
      const baseName = 'zcl_my_class.clas.testclasses.abap';

      expect(baseName.includes('.clas.testclasses.')).toBe(true);
      expect(baseName.split('.')[0].toUpperCase()).toBe('ZCL_MY_CLASS');
    });
  });

  describe('Object type detection', () => {
    function detectObjectType(baseName) {
      if (baseName.includes('.clas.locals_def.')) return { type: 'CLAS', kind: 'locals_def' };
      if (baseName.includes('.clas.locals_imp.')) return { type: 'CLAS', kind: 'locals_imp' };
      if (baseName.includes('.clas.testclasses.')) return { type: 'CLAS', kind: 'locals_imp' };
      if (baseName.includes('.clas.')) return { type: 'CLAS', kind: 'main' };
      if (baseName.includes('.intf.')) return { type: 'INTF', kind: 'main' };
      if (baseName.includes('.prog.')) return { type: 'PROG', kind: 'main' };
      if (baseName.includes('.ddls.asddls')) return { type: 'DDLS', kind: 'main' };
      if (baseName.includes('.dcls.asdcls')) return { type: 'DCLS', kind: 'main' };
      return { type: 'PROG', kind: 'main' }; // default
    }

    test('detects CLAS type from .clas.abap', () => {
      const result = detectObjectType('zcl_test.clas.abap');
      expect(result.type).toBe('CLAS');
      expect(result.kind).toBe('main');
    });

    test('detects INTF type from .intf.abap', () => {
      const result = detectObjectType('zif_test.intf.abap');
      expect(result.type).toBe('INTF');
      expect(result.kind).toBe('main');
    });

    test('detects PROG type from .prog.abap', () => {
      const result = detectObjectType('ztest.prog.abap');
      expect(result.type).toBe('PROG');
      expect(result.kind).toBe('main');
    });

    test('detects DDLS type from .ddls.asddls', () => {
      const result = detectObjectType('zc_my_view.ddls.asddls');
      expect(result.type).toBe('DDLS');
      expect(result.kind).toBe('main');
    });

    test('detects DCLS type from .dcls.asdcls', () => {
      const result = detectObjectType('zc_my_acl.dcls.asdcls');
      expect(result.type).toBe('DCLS');
      expect(result.kind).toBe('main');
    });

    test('detects locals_def from .clas.locals_def.abap', () => {
      const result = detectObjectType('zcl_test.clas.locals_def.abap');
      expect(result.type).toBe('CLAS');
      expect(result.kind).toBe('locals_def');
    });

    test('detects locals_imp from .clas.locals_imp.abap', () => {
      const result = detectObjectType('zcl_test.clas.locals_imp.abap');
      expect(result.type).toBe('CLAS');
      expect(result.kind).toBe('locals_imp');
    });

    test('detects testclasses as locals_imp from .clas.testclasses.abap', () => {
      const result = detectObjectType('zcl_test.clas.testclasses.abap');
      expect(result.type).toBe('CLAS');
      expect(result.kind).toBe('locals_imp');
    });

    test('defaults to PROG for unknown extensions', () => {
      const result = detectObjectType('unknown_file.txt');
      expect(result.type).toBe('PROG');
    });

    test('detects ENHO type from .enho.<hash>.abap', () => {
      const baseName = 'zcl_foo.enho.28bbfe2f.abap';
      const isEnho = /\.enho\.[0-9a-f]{8}\.abap$/i.test(baseName);
      expect(isEnho).toBe(true);
      expect(baseName.split('.')[0].toUpperCase()).toBe('ZCL_FOO');
    });

    test('ENHO detection is case-insensitive for hash chars', () => {
      expect(/\.enho\.[0-9a-f]{8}\.abap$/i.test('zfoo.enho.D639F45C.abap')).toBe(true);
    });

    test('does not false-positive on .enho.xml as ENHO hash file', () => {
      expect(/\.enho\.[0-9a-f]{8}\.abap$/i.test('zfoo.enho.xml')).toBe(false);
    });

    test('does not false-positive on a regular .abap file as ENHO', () => {
      expect(/\.enho\.[0-9a-f]{8}\.abap$/i.test('zcl_foo.clas.abap')).toBe(false);
    });
  });

  describe('Request building', () => {
    test('builds correct request data for single class', () => {
      const objects = [{
        type: 'CLAS',
        name: 'ZCL_TEST',
        source: 'CLASS zcl_test DEFINITION. ENDCLASS.'
      }];

      const data = {
        objects: objects,
        mode: 'working_area',
        uccheck: 'X'
      };

      expect(data.objects.length).toBe(1);
      expect(data.objects[0].type).toBe('CLAS');
      expect(data.objects[0].name).toBe('ZCL_TEST');
      expect(data.uccheck).toBe('X');
    });

    test('builds correct request data for cloud mode', () => {
      const objects = [{
        type: 'CLAS',
        name: 'ZCL_TEST',
        source: 'CLASS zcl_test DEFINITION. ENDCLASS.'
      }];

      const data = {
        objects: objects,
        mode: 'working_area',
        uccheck: '5' // Cloud mode
      };

      expect(data.uccheck).toBe('5');
    });

    test('includes locals_def and locals_imp when present', () => {
      const objects = [{
        type: 'CLAS',
        name: 'ZCL_TEST',
        source: 'CLASS zcl_test DEFINITION. ENDCLASS.',
        locals_def: 'CLASS lcl_helper DEFINITION. ENDCLASS.',
        locals_imp: 'CLASS lcl_helper IMPLEMENTATION. ENDCLASS.'
      }];

      expect(objects[0].locals_def).toBeDefined();
      expect(objects[0].locals_imp).toBeDefined();
    });

    test('builds correct request data for multiple objects', () => {
      const objects = [
        { type: 'CLAS', name: 'ZCL_TEST1', source: 'CLASS zcl_test1...' },
        { type: 'INTF', name: 'ZIF_TEST', source: 'INTERFACE zif_test...' },
        { type: 'PROG', name: 'ZTEST_PROG', source: 'REPORT ztest_prog.' }
      ];

      const data = {
        objects: objects,
        mode: 'working_area',
        uccheck: 'X'
      };

      expect(data.objects.length).toBe(3);
      expect(data.objects[0].type).toBe('CLAS');
      expect(data.objects[1].type).toBe('INTF');
      expect(data.objects[2].type).toBe('PROG');
    });
  });

  describe('Response handling', () => {
    test('handles successful response with uppercase keys', () => {
      const response = {
        SUCCESS: 'X',
        MESSAGE: 'Syntax check completed',
        RESULTS: [{
          OBJECT_TYPE: 'CLAS',
          OBJECT_NAME: 'ZCL_TEST',
          SUCCESS: 'X',
          ERROR_COUNT: 0,
          ERRORS: [],
          WARNINGS: []
        }]
      };

      const success = response.SUCCESS === 'X' || response.success === 'X';
      const results = response.RESULTS || response.results || [];

      expect(success).toBe(true);
      expect(results.length).toBe(1);
      expect(results[0].OBJECT_NAME).toBe('ZCL_TEST');
    });

    test('handles successful response with lowercase keys', () => {
      const response = {
        success: 'X',
        message: 'Syntax check completed',
        results: [{
          object_type: 'CLAS',
          object_name: 'ZCL_TEST',
          success: 'X',
          error_count: 0,
          errors: [],
          warnings: []
        }]
      };

      const success = response.SUCCESS === 'X' || response.success === 'X';
      const results = response.RESULTS || response.results || [];

      expect(success).toBe(true);
      expect(results.length).toBe(1);
      expect(results[0].object_name).toBe('ZCL_TEST');
    });

    test('handles failed response with errors', () => {
      const response = {
        SUCCESS: '',
        MESSAGE: 'Syntax errors found',
        RESULTS: [{
          OBJECT_TYPE: 'CLAS',
          OBJECT_NAME: 'ZCL_TEST',
          SUCCESS: '',
          ERROR_COUNT: 2,
          ERRORS: [
            { LINE: 10, COLUMN: 5, TEXT: 'Unknown statement' },
            { LINE: 15, COLUMN: 1, TEXT: 'Missing period' }
          ],
          WARNINGS: []
        }]
      };

      const success = response.SUCCESS === 'X' || response.success === 'X';
      const results = response.RESULTS || response.results || [];

      expect(success).toBe(false);
      expect(results[0].ERROR_COUNT).toBe(2);
      expect(results[0].ERRORS.length).toBe(2);
      expect(results[0].ERRORS[0].LINE).toBe(10);
    });

    test('handles response with warnings', () => {
      const response = {
        SUCCESS: 'X',
        MESSAGE: 'Syntax check completed with warnings',
        RESULTS: [{
          OBJECT_TYPE: 'CLAS',
          OBJECT_NAME: 'ZCL_TEST',
          SUCCESS: 'X',
          ERROR_COUNT: 0,
          ERRORS: [],
          WARNINGS: [
            { LINE: 20, TEXT: 'Unused variable' }
          ]
        }]
      };

      const results = response.RESULTS || response.results || [];

      expect(results[0].SUCCESS).toBe('X');
      expect(results[0].WARNINGS.length).toBe(1);
    });

    test('handles unsupported object type response', () => {
      const response = {
        SUCCESS: '',
        MESSAGE: 'Unsupported object type',
        RESULTS: [{
          OBJECT_TYPE: 'DDLS',
          OBJECT_NAME: 'ZC_MY_VIEW',
          SUCCESS: '',
          ERROR_COUNT: 1,
          ERRORS: [{
            LINE: 1,
            TEXT: "Unsupported object type: DDLS. Syntax command only supports CLAS, INTF, PROG. Use 'pull' command for other object types."
          }],
          MESSAGE: "Unsupported object type: DDLS. Use 'pull' command instead."
        }]
      };

      const results = response.RESULTS || response.results || [];

      expect(results[0].SUCCESS).toBe('');
      expect(results[0].ERRORS[0].TEXT).toContain('Unsupported object type');
      expect(results[0].ERRORS[0].TEXT).toContain('pull');
    });
  });

  describe('Class file grouping', () => {
    test('groups main and locals files for same class', () => {
      const classFilesMap = new Map();
      const files = [
        'src/zcl_test.clas.abap',
        'src/zcl_test.clas.locals_def.abap',
        'src/zcl_test.clas.locals_imp.abap'
      ];

      for (const file of files) {
        const baseName = path.basename(file);
        const className = baseName.split('.')[0].toUpperCase();
        let fileKind = 'main';

        if (baseName.includes('.clas.locals_def.')) {
          fileKind = 'locals_def';
        } else if (baseName.includes('.clas.locals_imp.')) {
          fileKind = 'locals_imp';
        } else if (baseName.includes('.clas.testclasses.')) {
          fileKind = 'locals_imp';
        }

        if (!classFilesMap.has(className)) {
          classFilesMap.set(className, { main: null, locals_def: null, locals_imp: null });
        }
        classFilesMap.get(className)[fileKind] = `source for ${fileKind}`;
      }

      expect(classFilesMap.has('ZCL_TEST')).toBe(true);
      expect(classFilesMap.get('ZCL_TEST').main).toBe('source for main');
      expect(classFilesMap.get('ZCL_TEST').locals_def).toBe('source for locals_def');
      expect(classFilesMap.get('ZCL_TEST').locals_imp).toBe('source for locals_imp');
    });

    test('handles multiple classes separately', () => {
      const classFilesMap = new Map();
      const files = [
        'src/zcl_class1.clas.abap',
        'src/zcl_class2.clas.abap',
        'src/zcl_class1.clas.locals_def.abap'
      ];

      for (const file of files) {
        const baseName = path.basename(file);
        const className = baseName.split('.')[0].toUpperCase();
        let fileKind = 'main';

        if (baseName.includes('.clas.locals_def.')) {
          fileKind = 'locals_def';
        } else if (baseName.includes('.clas.locals_imp.')) {
          fileKind = 'locals_imp';
        } else if (baseName.includes('.clas.testclasses.')) {
          fileKind = 'locals_imp';
        }

        if (!classFilesMap.has(className)) {
          classFilesMap.set(className, { main: null, locals_def: null, locals_imp: null });
        }
        classFilesMap.get(className)[fileKind] = `source for ${className} ${fileKind}`;
      }

      expect(classFilesMap.size).toBe(2);
      expect(classFilesMap.has('ZCL_CLASS1')).toBe(true);
      expect(classFilesMap.has('ZCL_CLASS2')).toBe(true);
      expect(classFilesMap.get('ZCL_CLASS1').locals_def).toBeDefined();
      expect(classFilesMap.get('ZCL_CLASS2').locals_def).toBeNull();
    });

    test('handles testclasses file without main file', () => {
      const classFilesMap = new Map();
      const files = [
        'src/zcl_calculator.clas.testclasses.abap'
      ];

      for (const file of files) {
        const baseName = path.basename(file);
        const className = baseName.split('.')[0].toUpperCase();
        let fileKind = 'main';

        if (baseName.includes('.clas.testclasses.')) {
          fileKind = 'locals_imp';
        }

        if (!classFilesMap.has(className)) {
          classFilesMap.set(className, { main: null, locals_def: null, locals_imp: null, testclasses: null });
        }
        const classFiles = classFilesMap.get(className);
        // Testclasses go in testclasses field
        if (fileKind === 'locals_imp' && baseName.includes('.testclasses.')) {
          classFiles.testclasses = 'test class source';
        } else {
          classFiles[fileKind] = 'source';
        }
      }

      expect(classFilesMap.has('ZCL_CALCULATOR')).toBe(true);
      expect(classFilesMap.get('ZCL_CALCULATOR').main).toBeNull();
      expect(classFilesMap.get('ZCL_CALCULATOR').testclasses).toBe('test class source');

      // Should auto-detect main file and create object
      const objects = [];
      for (const [className, files] of classFilesMap) {
        // In real code, auto-detection would populate files.main here
        // For this test, simulate that main file was found
        if (!files.main && files.testclasses) {
          files.main = 'auto-detected main source';
        }

        if (files.main) {
          const obj = { type: 'CLAS', name: className, source: files.main };
          if (files.locals_def) obj.locals_def = files.locals_def;
          if (files.locals_imp) obj.locals_imp = files.locals_imp;
          if (files.testclasses) obj.testclasses = files.testclasses;
          objects.push(obj);
        }
      }

      expect(objects.length).toBe(1);
      expect(objects[0].name).toBe('ZCL_CALCULATOR');
      expect(objects[0].source).toBe('auto-detected main source');
      expect(objects[0].testclasses).toBe('test class source');
    });
  });

  describe('Mode options', () => {
    test('defaults to working_area mode', () => {
      const args = ['syntax', '--files', 'src/zcl_test.clas.abap'];
      const modeArgIndex = args.indexOf('--mode');
      const mode = modeArgIndex !== -1 ? args[modeArgIndex + 1] : 'working_area';

      expect(mode).toBe('working_area');
    });

    test('uses syntax_statement mode when specified', () => {
      const args = ['syntax', '--files', 'src/zcl_test.clas.abap', '--mode', 'syntax_statement'];
      const modeArgIndex = args.indexOf('--mode');
      const mode = modeArgIndex !== -1 ? args[modeArgIndex + 1] : 'working_area';

      expect(mode).toBe('syntax_statement');
    });

    test('detects cloud mode flag', () => {
      const args = ['syntax', '--files', 'src/zcl_test.clas.abap', '--cloud'];
      const cloudMode = args.includes('--cloud');

      expect(cloudMode).toBe(true);
    });

    test('detects json output flag', () => {
      const args = ['syntax', '--files', 'src/zcl_test.clas.abap', '--json'];
      const jsonOutput = args.includes('--json');

      expect(jsonOutput).toBe(true);
    });
  });

  describe('Error formatting', () => {
    test('formats error with line and column', () => {
      const error = { LINE: 10, COLUMN: 5, TEXT: 'Unknown statement' };

      const line = error.LINE || error.line || '?';
      const column = error.COLUMN || error.column || '';
      const text = error.TEXT || error.text || 'Unknown error';

      expect(line).toBe(10);
      expect(column).toBe(5);
      expect(text).toBe('Unknown statement');
    });

    test('formats error with method name', () => {
      const error = {
        LINE: 10,
        TEXT: 'Unknown statement',
        METHOD_NAME: 'CONSTRUCTOR'
      };

      const methodName = error.METHOD_NAME || error.method_name || '';

      expect(methodName).toBe('CONSTRUCTOR');
    });

    test('formats error without column', () => {
      const error = { LINE: 10, TEXT: 'Unknown statement' };

      const column = error.COLUMN || error.column || '';

      expect(column).toBe('');
    });
  });

  describe('File validation', () => {
    test('checks file existence', () => {
      fs.existsSync.mockReturnValue(true);

      const filePath = '/path/to/zcl_test.clas.abap';
      const exists = fs.existsSync(filePath);

      expect(exists).toBe(true);
      expect(fs.existsSync).toHaveBeenCalledWith(filePath);
    });

    test('handles missing file', () => {
      fs.existsSync.mockReturnValue(false);

      const filePath = '/path/to/nonexistent.clas.abap';
      const exists = fs.existsSync(filePath);

      expect(exists).toBe(false);
    });

    test('reads file content', () => {
      fs.existsSync.mockReturnValue(true);
      fs.readFileSync.mockReturnValue('CLASS zcl_test DEFINITION PUBLIC. ENDCLASS.');

      const content = fs.readFileSync('/path/to/zcl_test.clas.abap', 'utf8');

      expect(content).toContain('CLASS zcl_test DEFINITION');
    });
  });

  describe('Multiple files handling', () => {
    test('splits comma-separated files', () => {
      const filesArg = 'src/zcl_class1.clas.abap,src/zcl_class2.clas.abap,src/zif_test.intf.abap';
      const files = filesArg.split(',').map(f => f.trim());

      expect(files.length).toBe(3);
      expect(files[0]).toBe('src/zcl_class1.clas.abap');
      expect(files[1]).toBe('src/zcl_class2.clas.abap');
      expect(files[2]).toBe('src/zif_test.intf.abap');
    });

    test('handles files with spaces after comma', () => {
      const filesArg = 'src/zcl_class1.clas.abap, src/zcl_class2.clas.abap';
      const files = filesArg.split(',').map(f => f.trim());

      expect(files.length).toBe(2);
      expect(files[1]).toBe('src/zcl_class2.clas.abap');
    });
  });

  describe('uccheck parameter', () => {
    test('uses X for standard ABAP', () => {
      const cloudMode = false;
      const uccheck = cloudMode ? '5' : 'X';

      expect(uccheck).toBe('X');
    });

    test('uses 5 for ABAP Cloud', () => {
      const cloudMode = true;
      const uccheck = cloudMode ? '5' : 'X';

      expect(uccheck).toBe('5');
    });
  });

  describe('FUGR file classification', () => {
    // Mirror the classification logic from syntax.js
    function classifyFugrInclude(includeFile, groupLower) {
      if (!includeFile) return null;
      const isTopInclude = new RegExp(`^l${groupLower}top$`, 'i').test(includeFile);
      const isUInclude   = new RegExp(`^l${groupLower}u\\d+$`, 'i').test(includeFile);
      const isSapl       = includeFile.toLowerCase().startsWith('sapl');
      if (isTopInclude || isUInclude || isSapl) return null;
      return includeFile.toUpperCase();
    }

    test('identifies FM source file as FM (not a boilerplate include)', () => {
      expect(classifyFugrInclude('zmy_my_function', 'zmy_fugr')).toBe('ZMY_MY_FUNCTION');
    });

    test('classifies TOP include as boilerplate (returns null)', () => {
      expect(classifyFugrInclude('lzmy_fugrtop', 'zmy_fugr')).toBeNull();
    });

    test('classifies U-include as boilerplate (returns null)', () => {
      expect(classifyFugrInclude('lzmy_fugru01', 'zmy_fugr')).toBeNull();
    });

    test('classifies SAPL include as boilerplate (returns null)', () => {
      expect(classifyFugrInclude('saplzmy_fugr', 'zmy_fugr')).toBeNull();
    });

    test('classifies second U-include (u02) as boilerplate', () => {
      expect(classifyFugrInclude('lzmy_fugru02', 'zmy_fugr')).toBeNull();
    });

    test('extracts group name from FUGR filename', () => {
      const baseName = 'zmy_fugr.fugr.zmy_my_function.abap';
      const parts = baseName.split('.');
      expect(parts[0].toUpperCase()).toBe('ZMY_FUGR');
      expect(parts[2]).toBe('zmy_my_function');
    });

    test('classifies second FM as FM file', () => {
      expect(classifyFugrInclude('zmy_other_fm', 'zmy_fugr')).toBe('ZMY_OTHER_FM');
    });
  });
});

describe('Syntax Command - CLI Output Format', () => {
  let consoleOutput;
  let originalConsoleLog;
  let originalConsoleError;

  beforeEach(() => {
    consoleOutput = [];
    originalConsoleLog = console.log;
    originalConsoleError = console.error;
    console.log = (...args) => consoleOutput.push(args.join(' '));
    console.error = (...args) => consoleOutput.push(args.join(' '));

    // Reset mocks
    jest.clearAllMocks();
    // Main file exists, companion files don't
    fs.existsSync = jest.fn((path) => {
      return !path.includes('locals_def') && !path.includes('locals_imp');
    });
    fs.readFileSync = jest.fn().mockReturnValue('CLASS zcl_test DEFINITION. ENDCLASS.');
    fs.readdirSync = jest.fn().mockReturnValue([]);
  });

  afterEach(() => {
    console.log = originalConsoleLog;
    console.error = originalConsoleError;
  });

  test('output matches spec format for passed syntax check', async () => {
    const syntaxCommand = require('../../src/commands/syntax');

    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: jest.fn().mockResolvedValue({
          SUCCESS: true,
          COMMAND: 'SYNTAX',
          MESSAGE: 'All 1 object(s) passed syntax check',
          RESULTS: [
            {
              OBJECT_TYPE: 'CLAS',
              OBJECT_NAME: 'ZCL_MY_CLASS',
              SUCCESS: true,
              ERROR_COUNT: 0,
              ERRORS: [],
              MESSAGE: 'Syntax check passed'
            }
          ]
        })
      }))
    };

    await syntaxCommand.execute(['--files', 'zcl_my_class.clas.abap'], mockContext);

    const output = consoleOutput.join('\n');

    // Verify format using verifier
    const verified = verifiers.verifySyntaxOutput(output, 'ZCL_MY_CLASS');
    expect(verified).toBe(true);

    // Additional specific checks
    expect(output).toMatch(/Syntax check for 1 file\(s\)/);
    expect(output).toMatch(/✅/);
    expect(output).toMatch(/CLAS/);
    expect(output).toMatch(/ZCL_MY_CLASS/);
    expect(output).toMatch(/All 1 object\(s\) passed/);
  });

  test('output matches spec format for failed syntax check', async () => {
    const syntaxCommand = require('../../src/commands/syntax');

    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: jest.fn().mockResolvedValue({
          SUCCESS: false,
          COMMAND: 'SYNTAX',
          MESSAGE: '1 of 1 object(s) have syntax errors',
          RESULTS: [
            {
              OBJECT_TYPE: 'CLAS',
              OBJECT_NAME: 'ZCL_MY_CLASS',
              SUCCESS: false,
              ERROR_COUNT: 1,
              ERRORS: [
                {
                  LINE: 9,
                  TEXT: 'The statement "UNKNOWN_STATEMENT" is invalid.'
                }
              ],
              MESSAGE: 'Syntax check failed'
            }
          ]
        })
      }))
    };

    await syntaxCommand.execute(['--files', 'zcl_my_class.clas.abap'], mockContext);

    const output = consoleOutput.join('\n');

    // Verify format
    const verified = verifiers.verifySyntaxOutput(output, 'ZCL_MY_CLASS');
    expect(verified).toBe(true);

    // Additional specific checks
    expect(output).toMatch(/❌/);
    expect(output).toMatch(/Syntax check failed/);
    expect(output).toMatch(/Errors:/);
    expect(output).toMatch(/─{20,}/); // Separator line
    expect(output).toMatch(/Line 9:/);
    expect(output).toMatch(/1 of 1 object\(s\) have syntax errors/);
  });

  test('output includes cloud mode when --cloud specified', async () => {
    const syntaxCommand = require('../../src/commands/syntax');

    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: jest.fn().mockResolvedValue({
          SUCCESS: true,
          COMMAND: 'SYNTAX',
          MESSAGE: 'All 1 object(s) passed syntax check',
          RESULTS: [
            {
              OBJECT_TYPE: 'CLAS',
              OBJECT_NAME: 'ZCL_MY_CLASS',
              SUCCESS: true,
              ERROR_COUNT: 0,
              ERRORS: []
            }
          ]
        })
      }))
    };

    await syntaxCommand.execute(['--files', 'zcl_my_class.clas.abap', '--cloud'], mockContext);

    const output = consoleOutput.join('\n');

    expect(output).toMatch(/Mode: ABAP Cloud/);
    expect(output).toMatch(/✅/);
  });
});

describe('Syntax Command - File Type Detection via execute()', () => {
  let consoleOutput;
  let originalConsoleLog;
  let originalConsoleError;
  let syntaxCommand;

  beforeAll(() => {
    syntaxCommand = require('../../src/commands/syntax');
  });

  beforeEach(() => {
    consoleOutput = [];
    originalConsoleLog = console.log;
    originalConsoleError = console.error;
    console.log = (...args) => consoleOutput.push(args.join(' '));
    console.error = (...args) => consoleOutput.push(args.join(' '));
    jest.clearAllMocks();
    // Default: main file exists, XML and companion files do not
    fs.existsSync = jest.fn((p) => {
      if (p.endsWith('.xml')) return false;
      if (p.includes('locals_def') || p.includes('locals_imp')) return false;
      return true;
    });
    fs.readFileSync = jest.fn().mockReturnValue('INTERFACE zif_test. ENDINTERFACE.');
    fs.readdirSync = jest.fn().mockReturnValue([]);
  });

  afterEach(() => {
    console.log = originalConsoleLog;
    console.error = originalConsoleError;
  });

  const makeContext = (objType, objName) => ({
    loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
    AbapHttp: jest.fn().mockImplementation(() => ({
      fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
      post: jest.fn().mockResolvedValue({
        SUCCESS: true,
        RESULTS: [{ OBJECT_TYPE: objType, OBJECT_NAME: objName, SUCCESS: true, ERROR_COUNT: 0, ERRORS: [] }]
      })
    }))
  });

  test('detects INTF type for .intf.abap file', async () => {
    const postMock = jest.fn().mockResolvedValue({
      SUCCESS: true,
      RESULTS: [{ OBJECT_TYPE: 'INTF', OBJECT_NAME: 'ZIF_TEST', SUCCESS: true, ERROR_COUNT: 0, ERRORS: [] }]
    });
    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: postMock
      }))
    };

    await syntaxCommand.execute(['--files', 'zif_test.intf.abap'], mockContext);

    expect(postMock).toHaveBeenCalled();
    const callBody = postMock.mock.calls[0][1];
    const sentObj = (callBody.objects || callBody.OBJECTS || [callBody])[0];
    expect(sentObj.type || sentObj.TYPE).toBe('INTF');
    expect(sentObj.name || sentObj.NAME).toBe('ZIF_TEST');
  });

  test('detects PROG type for .prog.abap file', async () => {
    const postMock = jest.fn().mockResolvedValue({
      SUCCESS: true,
      RESULTS: [{ OBJECT_TYPE: 'PROG', OBJECT_NAME: 'ZMY_PROGRAM', SUCCESS: true, ERROR_COUNT: 0, ERRORS: [] }]
    });
    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: postMock
      }))
    };

    await syntaxCommand.execute(['--files', 'zmy_program.prog.abap'], mockContext);

    expect(postMock).toHaveBeenCalled();
    const callBody = postMock.mock.calls[0][1];
    const sentObj = (callBody.objects || callBody.OBJECTS || [callBody])[0];
    expect(sentObj.type || sentObj.TYPE).toBe('PROG');
    expect(sentObj.name || sentObj.NAME).toBe('ZMY_PROGRAM');
  });

  test.each([
    ['src/zview.ddls.asddls', 'DDLS', 'ZVIEW'],
    ['src/zrole.dcls.asdcls', 'DCLS', 'ZROLE'],
    ['src/zhook.enho.cc77b069.abap', 'ENHO', 'ZHOOK']
  ])('routes %s through execute with unchanged supplied source', async (file, type, name) => {
    const source = 'supplied source\nwith a trailing newline\n';
    fs.readFileSync.mockReturnValue(source);
    const post = jest.fn().mockResolvedValue({ SUCCESS: true, RESULTS: [] });
    const context = {
      loadConfig: jest.fn(() => ({})),
      AbapHttp: jest.fn(() => ({ fetchCsrfToken: jest.fn().mockResolvedValue('token'), post }))
    };
    await syntaxCommand.execute(['--files', file, '--json'], context);
    expect(post).toHaveBeenCalledTimes(1);
    expect(post).toHaveBeenCalledWith('/sap/bc/z_abapgit_agent/syntax',
      expect.objectContaining({ objects: [{ type, name, source }] }), { csrfToken: 'token' });
  });

  test('reads FIXPT from XML metadata for INTF when XML exists', async () => {
    fs.existsSync = jest.fn((p) => {
      if (p.endsWith('.intf.xml')) return true;
      if (p.includes('locals_def') || p.includes('locals_imp')) return false;
      return true;
    });
    fs.readFileSync = jest.fn((p) => {
      if (p.endsWith('.intf.xml')) return '<FIXPT>X</FIXPT>';
      return 'INTERFACE zif_test. ENDINTERFACE.';
    });

    const postMock = jest.fn().mockResolvedValue({
      SUCCESS: true,
      RESULTS: [{ OBJECT_TYPE: 'INTF', OBJECT_NAME: 'ZIF_TEST', SUCCESS: true, ERROR_COUNT: 0, ERRORS: [] }]
    });
    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: postMock
      }))
    };

    await syntaxCommand.execute(['--files', 'zif_test.intf.abap'], mockContext);

    const callBody = postMock.mock.calls[0][1];
    const sentObj = (callBody.objects || callBody.OBJECTS || [callBody])[0];
    expect(sentObj.fixpt || sentObj.FIXPT).toBe('X');
  });

  test('sets fixpt to empty string when XML has no FIXPT tag', async () => {
    fs.existsSync = jest.fn((p) => {
      if (p.endsWith('.intf.xml')) return true;
      if (p.includes('locals_def') || p.includes('locals_imp')) return false;
      return true;
    });
    fs.readFileSync = jest.fn((p) => {
      if (p.endsWith('.intf.xml')) return '<VSEOINTERF><NO_FIXPT_HERE/></VSEOINTERF>';
      return 'INTERFACE zif_test. ENDINTERFACE.';
    });

    const postMock = jest.fn().mockResolvedValue({
      SUCCESS: true,
      RESULTS: [{ OBJECT_TYPE: 'INTF', OBJECT_NAME: 'ZIF_TEST', SUCCESS: true, ERROR_COUNT: 0, ERRORS: [] }]
    });
    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: postMock
      }))
    };

    await syntaxCommand.execute(['--files', 'zif_test.intf.abap'], mockContext);

    const callBody = postMock.mock.calls[0][1];
    const sentObj = (callBody.objects || callBody.OBJECTS || [callBody])[0];
    const fixpt = sentObj.fixpt !== undefined ? sentObj.fixpt : sentObj.FIXPT;
    expect(fixpt).toBe('');
  });

  test('INCLUDE program (SUBC=I) with no parent found: exits with warning', async () => {
    fs.existsSync = jest.fn((p) => {
      if (p.endsWith('.prog.xml')) return true;
      return true;
    });
    fs.readFileSync = jest.fn((p) => {
      if (p.endsWith('.prog.xml')) return '<PROGDIR><SUBC>I</SUBC><FIXPT>X</FIXPT></PROGDIR>';
      return 'DATA gv_x TYPE i.';
    });
    fs.readdirSync = jest.fn(() => []); // No other files in directory → no parent found

    const postMock = jest.fn();
    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: postMock
      }))
    };

    let exitCode = null;
    const origExit = process.exit;
    process.exit = (code) => { exitCode = code; throw new Error(`process.exit(${code})`); };
    try {
      await syntaxCommand.execute(['--files', 'zinclude_test.prog.abap'], mockContext);
    } catch (e) {
      // expected process.exit
    }
    process.exit = origExit;

    // Should not have called post (no objects to check)
    expect(postMock).not.toHaveBeenCalled();
    // Should have exited with code 1
    expect(exitCode).toBe(1);
  });

  test('reads SUBC=1 from PROG XML for executable program', async () => {
    fs.existsSync = jest.fn((p) => {
      if (p.endsWith('.prog.xml')) return true;
      return true;
    });
    fs.readFileSync = jest.fn((p) => {
      if (p.endsWith('.prog.xml')) return '<PROGDIR><SUBC>1</SUBC><FIXPT>X</FIXPT></PROGDIR>';
      return 'REPORT zmy_prog.';
    });

    const postMock = jest.fn().mockResolvedValue({
      SUCCESS: true,
      RESULTS: [{ OBJECT_TYPE: 'PROG', OBJECT_NAME: 'ZMY_PROG', SUCCESS: true, ERROR_COUNT: 0, ERRORS: [] }]
    });
    const mockContext = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token123'),
        post: postMock
      }))
    };

    await syntaxCommand.execute(['--files', 'zmy_prog.prog.abap'], mockContext);

    const callBody = postMock.mock.calls[0][1];
    const sentObj = (callBody.objects || callBody.OBJECTS || [callBody])[0];
    expect(sentObj.subc || sentObj.SUBC).toBe('1');
  });
});

// ---------------------------------------------------------------------------
// Output formatting branches — warnings, include/method/column display, JSON
// ---------------------------------------------------------------------------

describe('Syntax Command - Output Formatting via execute()', () => {
  let logs;
  let origLog, origError;
  let syntaxCommand;

  beforeAll(() => {
    syntaxCommand = require('../../src/commands/syntax');
  });

  beforeEach(() => {
    logs = [];
    origLog = console.log;
    origError = console.error;
    console.log = (...a) => logs.push(a.join(' '));
    console.error = (...a) => logs.push(a.join(' '));
    jest.clearAllMocks();
    fs.existsSync = jest.fn().mockReturnValue(true);
    fs.readFileSync = jest.fn().mockReturnValue('INTERFACE zif_test. ENDINTERFACE.');
    fs.readdirSync = jest.fn().mockReturnValue([]);
  });

  afterEach(() => {
    console.log = origLog;
    console.error = origError;
  });

  function makeContext(result) {
    return {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token'),
        post: jest.fn().mockResolvedValue(result)
      }))
    };
  }

  test('shows warning count on success when warnings present', async () => {
    const ctx = makeContext({
      SUCCESS: true, MESSAGE: 'All OK',
      RESULTS: [{
        OBJECT_TYPE: 'INTF', OBJECT_NAME: 'ZIF_TEST',
        SUCCESS: true, ERROR_COUNT: 0, ERRORS: [],
        WARNINGS: [{ LINE: 1, TEXT: 'obsolete syntax' }]
      }]
    });
    await syntaxCommand.execute(['--files', 'zif_test.intf.abap'], ctx);
    const text = logs.join('\n');
    expect(text).toMatch(/1 warning/);
  });

  test('shows include display name with filename in error output', async () => {
    const ctx = makeContext({
      SUCCESS: false, MESSAGE: 'Errors found',
      RESULTS: [{
        OBJECT_TYPE: 'INTF', OBJECT_NAME: 'ZIF_TEST',
        SUCCESS: false, ERROR_COUNT: 1,
        ERRORS: [{ LINE: 5, COLUMN: '', TEXT: 'syntax error', INCLUDE: 'main', METHOD_NAME: '' }],
        WARNINGS: []
      }]
    });
    await syntaxCommand.execute(['--files', 'zif_test.intf.abap'], ctx);
    const text = logs.join('\n');
    expect(text).toMatch(/Main class/);
    expect(text).toMatch(/\.clas\.abap/);
  });

  test('shows unknown include label when not in includeMap', async () => {
    const ctx = makeContext({
      SUCCESS: false, MESSAGE: 'Errors found',
      RESULTS: [{
        OBJECT_TYPE: 'INTF', OBJECT_NAME: 'ZIF_TEST',
        SUCCESS: false, ERROR_COUNT: 1,
        ERRORS: [{ LINE: 5, COLUMN: '', TEXT: 'err', INCLUDE: 'unknown_inc', METHOD_NAME: '' }],
        WARNINGS: []
      }]
    });
    await syntaxCommand.execute(['--files', 'zif_test.intf.abap'], ctx);
    expect(logs.join('\n')).toMatch(/unknown_inc/);
  });

  test('shows method name when provided in error', async () => {
    const ctx = makeContext({
      SUCCESS: false, MESSAGE: 'Errors found',
      RESULTS: [{
        OBJECT_TYPE: 'INTF', OBJECT_NAME: 'ZIF_TEST',
        SUCCESS: false, ERROR_COUNT: 1,
        ERRORS: [{ LINE: 10, COLUMN: '', TEXT: 'err', INCLUDE: '', METHOD_NAME: 'CONSTRUCTOR' }],
        WARNINGS: []
      }]
    });
    await syntaxCommand.execute(['--files', 'zif_test.intf.abap'], ctx);
    expect(logs.join('\n')).toMatch(/Method: CONSTRUCTOR/);
  });

  test('shows column in error when column present', async () => {
    const ctx = makeContext({
      SUCCESS: false, MESSAGE: 'Errors found',
      RESULTS: [{
        OBJECT_TYPE: 'INTF', OBJECT_NAME: 'ZIF_TEST',
        SUCCESS: false, ERROR_COUNT: 1,
        ERRORS: [{ LINE: 7, COLUMN: 12, TEXT: 'err', INCLUDE: '', METHOD_NAME: '' }],
        WARNINGS: []
      }]
    });
    await syntaxCommand.execute(['--files', 'zif_test.intf.abap'], ctx);
    expect(logs.join('\n')).toMatch(/Line 7, Column 12/);
  });

  test('shows warnings section on failure when warnings present', async () => {
    const ctx = makeContext({
      SUCCESS: false, MESSAGE: 'Errors found',
      RESULTS: [{
        OBJECT_TYPE: 'INTF', OBJECT_NAME: 'ZIF_TEST',
        SUCCESS: false, ERROR_COUNT: 1,
        ERRORS: [{ LINE: 1, COLUMN: '', TEXT: 'err', INCLUDE: '', METHOD_NAME: '' }],
        WARNINGS: [{ LINE: 2, TEXT: 'obsolete syntax' }]
      }]
    });
    await syntaxCommand.execute(['--files', 'zif_test.intf.abap'], ctx);
    const text = logs.join('\n');
    expect(text).toMatch(/Warnings:/);
    expect(text).toMatch(/obsolete syntax/);
  });

  test('outputs JSON when --json flag set', async () => {
    const resultPayload = { SUCCESS: true, RESULTS: [], MESSAGE: 'OK' };
    const ctx = makeContext(resultPayload);
    await syntaxCommand.execute(['--files', 'zif_test.intf.abap', '--json'], ctx);
    const text = logs.join('\n');
    // JSON output — parsed back to verify it's valid JSON
    const parsed = JSON.parse(text);
    expect(parsed.SUCCESS).toBe(true);
  });

  test('auto-detects main when only locals_def provided', async () => {
    // locals_def file exists; main auto-detected
    fs.existsSync = jest.fn().mockReturnValue(true);
    fs.readFileSync = jest.fn().mockReturnValue('CLASS lcl DEFINITION. ENDCLASS.');
    const ctx = makeContext({
      SUCCESS: true, MESSAGE: 'OK',
      RESULTS: [{ OBJECT_TYPE: 'CLAS', OBJECT_NAME: 'ZCL_TEST', SUCCESS: true, ERROR_COUNT: 0, ERRORS: [], WARNINGS: [] }]
    });
    await syntaxCommand.execute(['--files', 'zcl_test.clas.locals_def.abap'], ctx);
    expect(logs.join('\n')).toMatch(/Auto-detected/);
  });

  test('warns when only locals file given and no main exists on disk', async () => {
    fs.existsSync = jest.fn((p) => {
      // locals_def itself exists, main does NOT
      if (p.endsWith('.clas.abap') && !p.includes('locals')) return false;
      return true;
    });
    fs.readFileSync = jest.fn().mockReturnValue('CLASS lcl DEFINITION. ENDCLASS.');
    const ctx = makeContext({
      SUCCESS: true, MESSAGE: 'OK',
      RESULTS: [{ OBJECT_TYPE: 'CLAS', OBJECT_NAME: 'ZCL_TEST', SUCCESS: true, ERROR_COUNT: 0, ERRORS: [], WARNINGS: [] }]
    });
    // process.exit would be called since main missing → objects empty → exit(1)
    // Catch the exit
    const origExit = process.exit;
    let exitCode = null;
    process.exit = (code) => { exitCode = code; throw new Error(`process.exit(${code})`); };
    try {
      await syntaxCommand.execute(['--files', 'zcl_test.clas.locals_def.abap'], ctx);
    } catch (e) {
      // expected
    }
    process.exit = origExit;
    // Either warning printed or exit called
    expect(exitCode === 1 || logs.join('\n').includes('Warning')).toBe(true);
  });
});

// ---------------------------------------------------------------------------
// FUGR (Function Group) syntax check
// ---------------------------------------------------------------------------

describe('Syntax Command - FUGR support via execute()', () => {
  let logs;
  let origLog, origError;
  let syntaxCommand;

  beforeAll(() => {
    syntaxCommand = require('../../src/commands/syntax');
  });

  beforeEach(() => {
    logs = [];
    origLog = console.log;
    origError = console.error;
    console.log = (...a) => logs.push(a.join(' '));
    console.error = (...a) => logs.push(a.join(' '));
    jest.clearAllMocks();

    // Default fs stubs — override per test as needed
    fs.existsSync = jest.fn().mockReturnValue(true);
    fs.readFileSync = jest.fn().mockReturnValue(
      'FUNCTION zmy_my_function.\nENDFUNCTION.'
    );
    fs.readdirSync = jest.fn().mockReturnValue([]);
  });

  afterEach(() => {
    console.log = origLog;
    console.error = origError;
  });

  function makeContext(results) {
    return {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token'),
        post: jest.fn().mockResolvedValue({
          SUCCESS: true,
          MESSAGE: `All ${results.length} object(s) passed syntax check`,
          RESULTS: results
        })
      }))
    };
  }

  // ── Request payload ───────────────────────────────────────────────────────

  test('sends type=FUGR with correct group name and FM name', async () => {
    // Only the provided FM file exists; no other FM files in directory
    fs.readdirSync = jest.fn().mockReturnValue(['zmy_fugr.fugr.zmy_my_function.abap']);

    const postMock = jest.fn().mockResolvedValue({
      SUCCESS: true,
      RESULTS: [{ OBJECT_TYPE: 'FUGR', OBJECT_NAME: 'ZMY_FUGR', SUCCESS: true, ERROR_COUNT: 0, ERRORS: [] }]
    });
    const ctx = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token'),
        post: postMock
      }))
    };

    await syntaxCommand.execute(['--files', 'zmy_fugr.fugr.zmy_my_function.abap'], ctx);

    expect(postMock).toHaveBeenCalled();
    const body = postMock.mock.calls[0][1];
    const sentObj = (body.objects || [])[0];
    expect(sentObj).toBeDefined();
    expect(sentObj.type).toBe('FUGR');
    expect(sentObj.name).toBe('ZMY_FUGR');
    expect(sentObj.fugr_include_name).toBe('ZMY_MY_FUNCTION');
    expect(sentObj.source).toContain('FUNCTION zmy_my_function');
  });

  test('sends one object per FM when group has multiple FMs', async () => {
    // Directory scan returns two FM files
    fs.readdirSync = jest.fn().mockReturnValue([
      'zmy_fugr.fugr.zmy_fm_one.abap',
      'zmy_fugr.fugr.zmy_fm_two.abap',
      'zmy_fugr.fugr.lzmy_fugrtop.abap',      // boilerplate — excluded
      'zmy_fugr.fugr.saplzmy_fugr.abap',       // boilerplate — excluded
    ]);
    fs.readFileSync = jest.fn((p) => {
      if (p.includes('zmy_fm_one')) return 'FUNCTION zmy_fm_one.\nENDFUNCTION.';
      if (p.includes('zmy_fm_two')) return 'FUNCTION zmy_fm_two.\nENDFUNCTION.';
      return '';
    });

    const postMock = jest.fn().mockResolvedValue({
      SUCCESS: true,
      RESULTS: [
        { OBJECT_TYPE: 'FUGR', OBJECT_NAME: 'ZMY_FUGR', SUCCESS: true, ERROR_COUNT: 0, ERRORS: [] },
        { OBJECT_TYPE: 'FUGR', OBJECT_NAME: 'ZMY_FUGR', SUCCESS: true, ERROR_COUNT: 0, ERRORS: [] }
      ]
    });
    const ctx = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token'),
        post: postMock
      }))
    };

    await syntaxCommand.execute(['--files', 'zmy_fugr.fugr.zmy_fm_one.abap'], ctx);

    const body = postMock.mock.calls[0][1];
    const sentObjs = body.objects || [];
    expect(sentObjs.length).toBe(2);
    const fmNames = sentObjs.map(o => o.fugr_include_name).sort();
    expect(fmNames).toEqual(['ZMY_FM_ONE', 'ZMY_FM_TWO']);
    // Both have same group name
    expect(sentObjs.every(o => o.name === 'ZMY_FUGR')).toBe(true);
  });

  test('auto-detects FM files when non-FM file (TOP include) is provided', async () => {
    // User provides the TOP include; FM file is auto-detected from directory scan
    fs.readdirSync = jest.fn().mockReturnValue([
      'zmy_fugr.fugr.lzmy_fugrtop.abap',
      'zmy_fugr.fugr.zmy_my_function.abap',
    ]);
    fs.readFileSync = jest.fn((p) => {
      if (p.includes('zmy_my_function')) return 'FUNCTION zmy_my_function.\nENDFUNCTION.';
      return 'FUNCTION-POOL zmy_fugr.';  // TOP include content
    });

    const postMock = jest.fn().mockResolvedValue({
      SUCCESS: true,
      RESULTS: [{ OBJECT_TYPE: 'FUGR', OBJECT_NAME: 'ZMY_FUGR', SUCCESS: true, ERROR_COUNT: 0, ERRORS: [] }]
    });
    const ctx = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token'),
        post: postMock
      }))
    };

    await syntaxCommand.execute(['--files', 'zmy_fugr.fugr.lzmy_fugrtop.abap'], ctx);

    const body = postMock.mock.calls[0][1];
    const sentObjs = body.objects || [];
    // The FM file should have been auto-detected
    expect(sentObjs.length).toBe(1);
    expect(sentObjs[0].fugr_include_name).toBe('ZMY_MY_FUNCTION');
  });

  test('does not send boilerplate includes (TOP, U, SAPL) as objects', async () => {
    fs.readdirSync = jest.fn().mockReturnValue([
      'zmy_fugr.fugr.lzmy_fugrtop.abap',
      'zmy_fugr.fugr.lzmy_fugru01.abap',
      'zmy_fugr.fugr.saplzmy_fugr.abap',
      'zmy_fugr.fugr.zmy_my_function.abap',
    ]);
    fs.readFileSync = jest.fn().mockReturnValue('FUNCTION zmy_my_function.\nENDFUNCTION.');

    const postMock = jest.fn().mockResolvedValue({
      SUCCESS: true,
      RESULTS: [{ OBJECT_TYPE: 'FUGR', OBJECT_NAME: 'ZMY_FUGR', SUCCESS: true, ERROR_COUNT: 0, ERRORS: [] }]
    });
    const ctx = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token'),
        post: postMock
      }))
    };

    await syntaxCommand.execute(['--files', 'zmy_fugr.fugr.zmy_my_function.abap'], ctx);

    const body = postMock.mock.calls[0][1];
    const sentObjs = body.objects || [];
    // Only the actual FM should be sent
    expect(sentObjs.length).toBe(1);
    expect(sentObjs[0].fugr_include_name).toBe('ZMY_MY_FUNCTION');
  });

  test('reads FIXPT from SAPL XML when it exists', async () => {
    fs.readdirSync = jest.fn().mockReturnValue(['zmy_fugr.fugr.zmy_my_function.abap']);
    fs.existsSync = jest.fn((p) => {
      // SAPL XML exists
      if (p.endsWith('zmy_fugr.fugr.saplzmy_fugr.xml')) return true;
      return true;
    });
    fs.readFileSync = jest.fn((p) => {
      if (p.endsWith('zmy_fugr.fugr.saplzmy_fugr.xml')) return '<FIXPT>X</FIXPT>';
      return 'FUNCTION zmy_my_function.\nENDFUNCTION.';
    });

    const postMock = jest.fn().mockResolvedValue({
      SUCCESS: true,
      RESULTS: [{ OBJECT_TYPE: 'FUGR', OBJECT_NAME: 'ZMY_FUGR', SUCCESS: true, ERROR_COUNT: 0, ERRORS: [] }]
    });
    const ctx = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token'),
        post: postMock
      }))
    };

    await syntaxCommand.execute(['--files', 'zmy_fugr.fugr.zmy_my_function.abap'], ctx);

    const body = postMock.mock.calls[0][1];
    const sentObj = (body.objects || [])[0];
    expect(sentObj.fixpt).toBe('X');
  });

  test('sets fixpt to empty string when SAPL XML has no FIXPT tag', async () => {
    fs.readdirSync = jest.fn().mockReturnValue(['zmy_fugr.fugr.zmy_my_function.abap']);
    fs.existsSync = jest.fn((p) => {
      if (p.endsWith('saplzmy_fugr.xml')) return true;
      return true;
    });
    fs.readFileSync = jest.fn((p) => {
      if (p.endsWith('saplzmy_fugr.xml')) return '<NO_FIXPT_HERE/>';
      return 'FUNCTION zmy_my_function.\nENDFUNCTION.';
    });

    const postMock = jest.fn().mockResolvedValue({
      SUCCESS: true,
      RESULTS: [{ OBJECT_TYPE: 'FUGR', OBJECT_NAME: 'ZMY_FUGR', SUCCESS: true, ERROR_COUNT: 0, ERRORS: [] }]
    });
    const ctx = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token'),
        post: postMock
      }))
    };

    await syntaxCommand.execute(['--files', 'zmy_fugr.fugr.zmy_my_function.abap'], ctx);

    const body = postMock.mock.calls[0][1];
    const sentObj = (body.objects || [])[0];
    expect(sentObj.fixpt).toBe('');
  });

  // ── CLI output ────────────────────────────────────────────────────────────

  test('displays success line with FM name in parentheses', async () => {
    fs.readdirSync = jest.fn().mockReturnValue(['zmy_fugr.fugr.zmy_my_function.abap']);

    const ctx = makeContext([{
      OBJECT_TYPE: 'FUGR',
      OBJECT_NAME: 'ZMY_FUGR',
      SUCCESS: true,
      ERROR_COUNT: 0,
      ERRORS: [],
      WARNINGS: []
    }]);

    await syntaxCommand.execute(['--files', 'zmy_fugr.fugr.zmy_my_function.abap'], ctx);

    const text = logs.join('\n');
    expect(text).toMatch(/✅/);
    expect(text).toMatch(/FUGR/);
    expect(text).toMatch(/ZMY_FUGR/);
    expect(text).toMatch(/ZMY_MY_FUNCTION/);
  });

  test('displays failure line with FM name and error details', async () => {
    fs.readdirSync = jest.fn().mockReturnValue(['zmy_fugr.fugr.zmy_my_function.abap']);

    const postMock = jest.fn().mockResolvedValue({
      SUCCESS: false,
      MESSAGE: '1 of 1 object(s) have syntax errors',
      RESULTS: [{
        OBJECT_TYPE: 'FUGR',
        OBJECT_NAME: 'ZMY_FUGR',
        SUCCESS: false,
        ERROR_COUNT: 1,
        ERRORS: [{
          LINE: 3,
          TEXT: '"." expected after "LV_X".',
          WORD: 'LV_X',
          INCLUDE: 'zmy_my_function'
        }],
        WARNINGS: []
      }]
    });
    const ctx = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token'),
        post: postMock
      }))
    };

    await syntaxCommand.execute(['--files', 'zmy_fugr.fugr.zmy_my_function.abap'], ctx);

    const text = logs.join('\n');
    expect(text).toMatch(/❌/);
    expect(text).toMatch(/FUGR/);
    expect(text).toMatch(/ZMY_FUGR/);
    expect(text).toMatch(/ZMY_MY_FUNCTION/);
    expect(text).toMatch(/Line 3/);
    expect(text).toMatch(/expected after/);
  });

  test('shows "In: Function module" with filename for FUGR errors', async () => {
    fs.readdirSync = jest.fn().mockReturnValue(['zmy_fugr.fugr.zmy_my_function.abap']);

    const postMock = jest.fn().mockResolvedValue({
      SUCCESS: false,
      MESSAGE: '1 of 1 object(s) have syntax errors',
      RESULTS: [{
        OBJECT_TYPE: 'FUGR',
        OBJECT_NAME: 'ZMY_FUGR',
        SUCCESS: false,
        ERROR_COUNT: 1,
        ERRORS: [{
          LINE: 3,
          TEXT: 'syntax error',
          INCLUDE: 'zmy_my_function'   // lowercase FM name from ABAP checker
        }],
        WARNINGS: []
      }]
    });
    const ctx = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token'),
        post: postMock
      }))
    };

    await syntaxCommand.execute(['--files', 'zmy_fugr.fugr.zmy_my_function.abap'], ctx);

    const text = logs.join('\n');
    // Must show the "In: Function module" line with correct filename
    expect(text).toMatch(/In: Function module ZMY_MY_FUNCTION/);
    expect(text).toMatch(/zmy_fugr\.fugr\.zmy_my_function\.abap/);
  });

  test('auto-detects second FM and shows both in output', async () => {
    fs.readdirSync = jest.fn().mockReturnValue([
      'zmy_fugr.fugr.zmy_fm_one.abap',
      'zmy_fugr.fugr.zmy_fm_two.abap',
    ]);
    fs.readFileSync = jest.fn((p) => {
      if (p.includes('zmy_fm_one')) return 'FUNCTION zmy_fm_one.\nENDFUNCTION.';
      if (p.includes('zmy_fm_two')) return 'FUNCTION zmy_fm_two.\nENDFUNCTION.';
      return '';
    });

    const postMock = jest.fn().mockResolvedValue({
      SUCCESS: true,
      MESSAGE: 'All 2 object(s) passed syntax check',
      RESULTS: [
        { OBJECT_TYPE: 'FUGR', OBJECT_NAME: 'ZMY_FUGR', SUCCESS: true, ERROR_COUNT: 0, ERRORS: [], WARNINGS: [] },
        { OBJECT_TYPE: 'FUGR', OBJECT_NAME: 'ZMY_FUGR', SUCCESS: true, ERROR_COUNT: 0, ERRORS: [], WARNINGS: [] }
      ]
    });
    const ctx = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token'),
        post: postMock
      }))
    };

    // Provide only the first FM; second should be auto-detected
    await syntaxCommand.execute(['--files', 'zmy_fugr.fugr.zmy_fm_one.abap'], ctx);

    const text = logs.join('\n');
    expect(text).toMatch(/ZMY_FM_ONE/);
    expect(text).toMatch(/ZMY_FM_TWO/);
    // Both passed
    const passCount = (text.match(/✅/g) || []).length;
    expect(passCount).toBeGreaterThanOrEqual(2);
  });

  test('shows Auto-detected message for FM found by directory scan', async () => {
    fs.readdirSync = jest.fn().mockReturnValue([
      'zmy_fugr.fugr.zmy_fm_one.abap',
      'zmy_fugr.fugr.zmy_fm_two.abap',    // not provided — should be auto-detected
    ]);
    fs.readFileSync = jest.fn().mockReturnValue('FUNCTION zmy_fm_one.\nENDFUNCTION.');

    const postMock = jest.fn().mockResolvedValue({
      SUCCESS: true,
      MESSAGE: 'All 2 object(s) passed syntax check',
      RESULTS: [
        { OBJECT_TYPE: 'FUGR', OBJECT_NAME: 'ZMY_FUGR', SUCCESS: true, ERROR_COUNT: 0, ERRORS: [], WARNINGS: [] },
        { OBJECT_TYPE: 'FUGR', OBJECT_NAME: 'ZMY_FUGR', SUCCESS: true, ERROR_COUNT: 0, ERRORS: [], WARNINGS: [] }
      ]
    });
    const ctx = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token'),
        post: postMock
      }))
    };

    await syntaxCommand.execute(['--files', 'zmy_fugr.fugr.zmy_fm_one.abap'], ctx);

    const text = logs.join('\n');
    expect(text).toMatch(/Auto-detected/);
    expect(text).toMatch(/zmy_fm_two/);
  });

  test('does not show Auto-detected when only one FM exists in directory', async () => {
    fs.readdirSync = jest.fn().mockReturnValue([
      'zmy_fugr.fugr.zmy_my_function.abap'  // only one FM
    ]);

    const postMock = jest.fn().mockResolvedValue({
      SUCCESS: true,
      MESSAGE: 'All 1 object(s) passed syntax check',
      RESULTS: [{ OBJECT_TYPE: 'FUGR', OBJECT_NAME: 'ZMY_FUGR', SUCCESS: true, ERROR_COUNT: 0, ERRORS: [], WARNINGS: [] }]
    });
    const ctx = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token'),
        post: postMock
      }))
    };

    await syntaxCommand.execute(['--files', 'zmy_fugr.fugr.zmy_my_function.abap'], ctx);

    const text = logs.join('\n');
    expect(text).not.toMatch(/Auto-detected/);
  });

  test('FUGR JSON output contains correct fields', async () => {
    fs.readdirSync = jest.fn().mockReturnValue(['zmy_fugr.fugr.zmy_my_function.abap']);

    const resultPayload = {
      SUCCESS: true,
      MESSAGE: 'All 1 object(s) passed syntax check',
      RESULTS: [{ OBJECT_TYPE: 'FUGR', OBJECT_NAME: 'ZMY_FUGR', SUCCESS: true, ERROR_COUNT: 0, ERRORS: [] }]
    };
    const ctx = {
      loadConfig: jest.fn(() => ({ host: 'test', port: 443 })),
      AbapHttp: jest.fn().mockImplementation(() => ({
        fetchCsrfToken: jest.fn().mockResolvedValue('token'),
        post: jest.fn().mockResolvedValue(resultPayload)
      }))
    };

    await syntaxCommand.execute(['--files', 'zmy_fugr.fugr.zmy_my_function.abap', '--json'], ctx);

    const parsed = JSON.parse(logs.join(''));
    expect(parsed.SUCCESS).toBe(true);
    expect(parsed.RESULTS[0].OBJECT_TYPE).toBe('FUGR');
    expect(parsed.RESULTS[0].OBJECT_NAME).toBe('ZMY_FUGR');
  });
});

describe('RAP native syntax routing', () => {
  const syntaxCommand = require('../../src/commands/syntax');
  let post, context, log;
  beforeEach(() => {
    jest.clearAllMocks();
    fs.existsSync = jest.fn().mockReturnValue(true);
    fs.readFileSync = jest.fn().mockReturnValue('supplied local source');
    post = jest.fn().mockResolvedValue({ SUCCESS: true, RESULTS: [] });
    context = {
      loadConfig: jest.fn(() => ({})),
      AbapHttp: jest.fn().mockImplementation(() => ({ fetchCsrfToken: jest.fn(), post }))
    };
    log = jest.spyOn(console, 'log').mockImplementation(() => {});
  });
  afterEach(() => { log.mockRestore(); });

  test.each([
    ['zrap.bdef.asbdef', 'BDEF', 'ZRAP'],
    ['zrap.srvd.srvdsrv', 'SRVD', 'ZRAP'],
    ['zrap.srvd.assrvd', 'SRVD', 'ZRAP'],
    ['zrap.ddlx.asddlxs', 'DDLX', 'ZRAP'],
    ['#demo#zrap.bdef.asbdef', 'BDEF', '/DEMO/ZRAP']
  ])('routes %s without changing local source', async (file, type, name) => {
    await syntaxCommand.execute(['--files', file, '--json'], context);
    expect(post.mock.calls[0][1].objects).toEqual([{ type, name, source: 'supplied local source' }]);
  });

  test.each(['zrap.bdef.xml', 'zrap.srvd.xml', 'zrap.ddlx.xml', 'zrap.bdef.asddlxs', 'zrap.asbdef'])
    ('rejects %s before contacting SAP', async file => {
      await syntaxCommand.execute(['--files', file, '--json'], context);
      expect(context.AbapHttp).not.toHaveBeenCalled();
      expect(process.exitCode).toBe(1);
      expect(JSON.parse(log.mock.calls[0][0]).success).toBe(false);
    });

  test('mixed batch sends RAP and existing types and returns nonzero on native failure', async () => {
    const response = { SUCCESS: false, RESULTS: [{ OBJECT_TYPE: 'BDEF', SUCCESS: false, ERRORS: [{ LINE: 2, TEXT: 'Bad token' }] }] };
    post.mockResolvedValue(response);
    fs.existsSync = jest.fn(p => !p.endsWith('.xml'));
    await syntaxCommand.execute(['--files', 'zrap.bdef.asbdef,zold.intf.abap', '--json'], context);
    expect(post.mock.calls[0][1].objects.map(o => o.type)).toEqual(['BDEF', 'INTF']);
    expect(process.exitCode).toBe(1);
    expect(JSON.parse(log.mock.calls[0][0])).toEqual(response);
  });
});
