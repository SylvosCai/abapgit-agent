'use strict';

const fs = require('fs');
const path = require('path');

const { root, section, table, commandColumns, entries } = require('../helpers/object-command-support');

// This checks documentation against handler inventory, not SAP execution.
function handlerTypes(prefix) {
  return fs.readdirSync(path.join(root, 'abap'))
    .filter(file => new RegExp(`^zcl_abgagt_${prefix}_[a-z0-9]{4}\\.clas\\.abap$`).test(file))
    .map(file => file.slice(`zcl_abgagt_${prefix}_`.length, -'.clas.abap'.length).toUpperCase())
    .sort();
}

const registry = fs.readFileSync(path.join(root, 'src/commands/index.js'), 'utf8');
const commandNames = [...registry.matchAll(/^\s*(\w+):\s*require\(/gm)].map(match => match[1]);

describe('Object-command support documentation', () => {
  test('reads the real document even when commands mock path resolution', () => {
    jest.doMock('path', () => ({ ...jest.requireActual('path'), resolve: () => '/mocked-command-root' }));
    try {
      jest.isolateModules(() => {
        const helper = require('../helpers/object-command-support');
        expect(helper.root).toBe(root);
        expect(helper.entries).toEqual(entries);
      });
    } finally {
      jest.dontMock('path');
    }
  });

  test('has one matrix with every object command, unique types and valid symbols', () => {
    expect(section).toBeDefined();
    const document = fs.readFileSync(path.join(root, 'docs/reference/object-command-support.md'), 'utf8');
    expect(document.match(/^\|[- :|]+\|$/gm)).toHaveLength(1);
    expect(table[0].startsWith('| Type | Description |')).toBe(true);
    expect(commandColumns).toEqual([
      'view', 'syntax', 'lint', 'inspect', 'where', 'preview', 'unit', 'run',
      'import', 'pull', 'drop', 'list', 'tree'
    ]);
    for (const command of commandColumns) expect(commandNames).toContain(command);
    expect(entries.length).toBeGreaterThan(0);
    expect(new Set(entries.map(entry => entry.type)).size).toBe(entries.length);
    for (const entry of entries) {
      expect(entry.cells).toHaveLength(commandColumns.length + 2);
      expect(entry.type).toMatch(/^[A-Z0-9]{4}$/);
      expect(entry.cells[1]).not.toBe('');
      expect(new Set(entry.commands).size).toBe(entry.commands.length);
      for (const command of entry.commands) expect(commandNames).toContain(command);
      for (const cell of entry.cells.slice(2)) expect(['✅', '❌', '➖']).toContain(cell);
      for (const command of ['import', 'pull', 'list']) expect(entry.commands).toContain(command);
      expect(entry.commands.includes('drop')).toBe(entry.type !== 'DTEL');
      expect(entry.cells[commandColumns.indexOf('tree') + 2]).toBe('➖');
    }
  });

  test.each([['view', 'viewer'], ['syntax', 'syntax_chk']])
    ('documents exactly the dedicated %s handler types', (command, prefix) => {
      const handlers = handlerTypes(prefix);
      expect(handlers.length).toBeGreaterThan(0);
      expect(entries.filter(entry => entry.commands.includes(command)).map(entry => entry.type).sort())
        .toEqual(handlers);
    });
});
