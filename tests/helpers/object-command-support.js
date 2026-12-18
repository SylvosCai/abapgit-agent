'use strict';

// Read the real document even in command suites that mock filesystem access.
const fs = jest.requireActual('fs');
const path = jest.requireActual('path');
const root = path.resolve(__dirname, '../..');
const document = fs.readFileSync(path.join(root, 'docs/reference/object-command-support.md'), 'utf8');
const section = document.split('## Supported Object Types\n')[1]?.split('\n## ')[0];
const table = (section || '').split('\n').filter(line => line.startsWith('|'));
const commandColumns = (table[0] || '').split('|').slice(3, -1)
  .map(cell => cell.trim().match(/^\[([a-z]+)\]\(/)?.[1]);
const entries = table.slice(2).map(row => {
  const cells = row.split('|').slice(1, -1).map(cell => cell.trim());
  return {
    cells,
    type: cells[0].replace(/`/g, ''),
    commands: commandColumns.filter((command, index) => cells[index + 2] === '✅')
  };
});

// Representative file formats only; command support comes from the document.
function representativeFile(type) {
  const suffix = {
    CLAS: 'clas.abap', INTF: 'intf.abap', PROG: 'prog.abap', FUGR: 'fugr.abap',
    ENHO: 'enho.cc77b069.abap', DDLS: 'ddls.asddls', DCLS: 'dcls.asdcls',
    BDEF: 'bdef.asbdef', DDLX: 'ddlx.asddlxs', SRVD: 'srvd.srvdsrv'
  }[type] || `${type.toLowerCase()}.xml`;
  return `src/zobject.${suffix}`;
}

module.exports = { root, section, table, commandColumns, entries, representativeFile };
