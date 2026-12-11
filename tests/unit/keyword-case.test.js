const fs = require('fs');
const os = require('os');
const path = require('path');
const { keywordCaseSettings, checkKeywordCase, keywordIssuesXml } = require('../../src/utils/keyword-case');

let dir;
beforeEach(() => { dir = fs.mkdtempSync(path.join(os.tmpdir(), 'agent-keywords-')); });
afterEach(() => { fs.rmSync(dir, { recursive: true, force: true }); });

function check(source, options = {}, filename = 'zorder.prog.abap', config = {}) {
  const file = path.join(dir, filename);
  fs.writeFileSync(file, source);
  return checkKeywordCase([file], config, { enabled: true, ignoreGlobalDefinitions: true, ...options });
}

const casing = issues => issues.filter(issue => issue.source === 'abapgit-agent.keyword_case');

test('checks keywords but preserves mixed-case identifiers, SQL names, comments and literals', () => {
  const issues = check(`REPORT zorder.
DATA SalesOrderID TYPE string.
DATA CurrencyCode TYPE string.
DATA(Message) = |select { SalesOrderID }|.
" write select
* select write
WRITE 'select write'.
SELECT SINGLE SalesOrderID, CurrencyCode FROM ZI_SalesOrder INTO @DATA(OrderRow).
`);
  expect(issues).toEqual([]);
});

test('reports exact positions of every keyword token, including after mixed-case identifiers', () => {
  const issues = check(`REPORT zorder.
DATA SalesOrderID TYPE string.
if SalesOrderID is initial.
  write SalesOrderID.
endif.`);
  expect(casing(issues).map(issue => [issue.line, issue.column, issue.message])).toEqual([
    [3, 1, 'Keyword should be upper case: "if"'],
    [3, 17, 'Keyword should be upper case: "is"'],
    [3, 20, 'Keyword should be upper case: "initial"'],
    [4, 3, 'Keyword should be upper case: "write"'],
    [5, 1, 'Keyword should be upper case: "endif"'],
  ]);
});

test('does not inherit the upstream ten-issue limit', () => {
  const issues = check(`REPORT zorder.\n${Array.from({ length: 125 }, () => "write 'order'.").join('\n')}`);
  expect(casing(issues)).toHaveLength(125);
  expect(casing(issues).at(-1).line).toBe(126);
});

test('rejects source filenames the parser did not recognize', () => {
  expect(() => check("write 'order'.", {}, 'order.abap')).toThrow(/Unsupported source filename/);
});

test('does not duplicate shared keywords in chained statements', () => {
  const issues = check('REPORT zorder.\nwrite: / \'order\', / \'currency\'.');
  expect(casing(issues)).toHaveLength(1);
});

const globalClass = `class zcl_order definition public.
public section.
methods run.
endclass.
class zcl_order implementation.
method run.
write 'order'.
endmethod.
endclass.`;

test('skips global generated sections and boundaries but still checks method bodies', () => {
  const issues = check(globalClass, {}, 'zcl_order.clas.abap');
  expect(casing(issues).map(issue => issue.line)).toEqual([6, 7, 8]);
});

test('allows checking global sections explicitly', () => {
  const issues = check(globalClass, { ignoreGlobalDefinitions: false }, 'zcl_order.clas.abap');
  expect(casing(issues).some(issue => issue.line === 1)).toBe(true);
  expect(casing(issues).some(issue => issue.line === 2)).toBe(true);
  expect(casing(issues).some(issue => issue.line === 9)).toBe(true);
});

test('skips global interface definitions', () => {
  expect(check('interface zif_order public.\nmethods run.\nendinterface.', {}, 'zif_order.intf.abap')).toEqual([]);
});

test('does not skip local class definitions or implementation boundaries', () => {
  const issues = check(`REPORT zorder.
class lcl_order definition.
public section.
methods run.
endclass.
class lcl_order implementation.
method run.
ENDMETHOD.
endclass.`);
  expect(casing(issues).some(issue => issue.line === 2)).toBe(true);
  expect(casing(issues).some(issue => issue.line === 6)).toBe(true);
  expect(casing(issues).some(issue => issue.line === 9)).toBe(true);
});

test('checks local implementation boundaries when the class has the report name', () => {
  const issues = check(`REPORT zorder.
CLASS zorder DEFINITION.
PUBLIC SECTION.
METHODS run.
ENDCLASS.
class zorder implementation.
METHOD run.
ENDMETHOD.
endclass.`);
  expect(issues.map(issue => [issue.line, issue.column, issue.message])).toEqual([
    [6, 1, 'Keyword should be upper case: "class"'],
    [6, 14, 'Keyword should be upper case: "implementation"'],
    [9, 1, 'Keyword should be upper case: "endclass"'],
  ]);
});

test('returns parser errors rather than silently accepting unknown statements', () => {
  const issues = check('REPORT zorder.\nNOT_AN_ABAP_STATEMENT.');
  expect(issues.some(issue => issue.source === 'abapgit-agent.keyword_case_parser')).toBe(true);
});

test('does not check native SQL or macro body text', () => {
  const issues = check(`REPORT zorder.
DEFINE order_macro.
write &1.
END-OF-DEFINITION.
EXEC SQL.
select * from orders
ENDEXEC.`);
  expect(issues).toEqual([]);
});

test('respects global exclusions and noIssues, including rule allowlists', () => {
  expect(check("write 'order'.", {}, 'zorder.prog.abap', { global: { exclude: ['zorder\\.prog\\.abap$'] } })).toEqual([]);
  expect(check("write 'order'.", {}, 'zorder.prog.abap', { global: { noIssues: ['zorder'] } })).toEqual([]);
  expect(check("write 'order'.", {}, 'zorder.prog.abap', { global: { noIssues: [{ regex: 'zorder', rules: ['other_rule'] }] } })).toEqual([]);
  expect(casing(check("write 'order'.", {}, 'zorder.prog.abap', { global: { noIssues: [{ regex: 'zorder', rules: ['abapgit-agent.keyword_case'] }] } }))).toHaveLength(1);
});

test('does not process CDS and RAP sources with the ABAP keyword checker', () => {
  expect(checkKeywordCase(['missing.ddls.asddls', 'missing.bdef.asbdef'], {}, { enabled: true })).toEqual([]);
});

test('serializes XML-sensitive paths and messages safely', () => {
  const xml = keywordIssuesXml([{ file: 'a&b".abap', line: 2, column: 3, message: 'Keyword "<write>"', source: 'abapgit-agent.keyword_case' }]);
  expect(xml).toContain('name="a&amp;b&quot;.abap"');
  expect(xml).toContain('message="Keyword &quot;&lt;write&gt;&quot;"');
});

test('defaults to opt-out and validates agent-only options', () => {
  expect(keywordCaseSettings({}).enabled).toBe(false);
  expect(keywordCaseSettings({ abapgitAgent: { keywordCase: { enabled: true } } })).toEqual({ enabled: true, ignoreGlobalDefinitions: true });
});

test.each([
  null, [], { unknown: true }, { keywordCase: false }, { keywordCase: null },
  { keywordCase: { enabled: 'true' } }, { keywordCase: { ignoreGlobalDefinitions: 1 } },
  { keywordCase: { typo: true } },
])('rejects invalid settings %j', abapgitAgent => {
  expect(() => keywordCaseSettings({ abapgitAgent })).toThrow(/Invalid/);
});
