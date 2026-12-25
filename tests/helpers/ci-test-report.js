'use strict';

const fs = require('fs');
const path = require('path');
const { _buildUnitJUnit } = require('../../src/commands/unit');

const REPORT_DIR = 'reports/ci-tests';
const STATUSES = {
  passed: '✅ PASSED', failed: '❌ FAILED', skipped: '⏭️ SKIPPED',
  'not-selected': '⚪ NOT SELECTED', blocked: '🚫 BLOCKED', incomplete: '⚠️ INCOMPLETE'
};

// Keep diagnostics, not response bodies, snapshots or connection credentials.
function diagnostic(value) {
  const text = String(value ?? '');
  if (/^\s*[\[{]/.test(text)) return '[Structured response omitted]';
  return text
    .replace(/\x1b\[[0-?]*[ -/]*[@-~]/g, '')
    .replace(/[\x00-\x08\x0b\x0c\x0e-\x1f\x7f-\x9f\u2028\u2029\ufffe\uffff]/g, '')
    .replace(/(^|\n)\s*[\[{][\s\S]*/g, '$1[Structured response omitted]')
    .replace(/((?:authorization|cookie)\s*["']?\s*[:=]\s*)[^\r\n]+/gi, '$1[redacted]')
    .replace(/https?:\/\/[^\s<>"']+/gi, '[URL redacted]')
    .replace(/((?:password|passwd|token|authorization|cookie|secret|gitUsername|user|host)\s*["']?\s*[:=]\s*)(?:"[^"]*"|'[^']*'|[^\s,;}]+)/gi, '$1[redacted]')
    .slice(0, 1000);
}
function xml(value) {
  return diagnostic(value).replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;').replace(/"/g, '&quot;').replace(/'/g, '&apos;');
}
function seconds(value) {
  const number = Number(value);
  return value != null && Number.isFinite(number) && number >= 0 ? number : undefined;
}
function caseResult(item) {
  return {
    name: diagnostic([item.command, item.name].filter(Boolean).join(' ') || 'Unnamed retained case'),
    className: diagnostic(item.className || ''), group: item.group,
    status: item.blocked ? 'blocked' : item.skipped ? 'skipped' : item.passed ? 'passed' : 'failed',
    ...(seconds(item.executionTime) !== undefined ? { duration: seconds(item.executionTime) } : {}),
    ...(!item.passed || item.skipped ? { diagnostic: diagnostic(item.reason || item.error || item.output || item.title || 'No diagnostic retained') } : {})
  };
}
function counts(cases) {
  return {
    passed: cases.filter(c => c.status === 'passed').length,
    failed: cases.filter(c => c.status === 'failed').length,
    skipped: cases.filter(c => c.status === 'skipped').length,
    blocked: cases.filter(c => c.status === 'blocked').length
  };
}
function jestResult(data) {
  if (!data || !Array.isArray(data.testResults) || !Number.isInteger(data.numTotalTests) || data.numTotalTests < 0 || (data.numTotalTests === 0 && !data.numFailedTestSuites)) {
    throw new Error('Missing/nonempty structured Jest results');
  }
  const fileCounts = [data.numPassedTestSuites, data.numFailedTestSuites, data.numPendingTestSuites, data.numTotalTestSuites];
  if (fileCounts.some(count => !Number.isInteger(count) || count < 0) || data.testResults.length !== data.numTotalTestSuites || fileCounts.slice(0, 3).reduce((a, b) => a + b, 0) !== data.numTotalTestSuites) throw new Error('Malformed Jest file counts');
  const cases = data.testResults.flatMap(file => {
    if (typeof file.name !== 'string' || !['passed', 'failed', 'pending'].includes(file.status) || !Array.isArray(file.assertionResults)) throw new Error('Malformed Jest assertion results');
    return file.assertionResults.map(test => {
      if (!['passed', 'failed', 'pending', 'todo', 'disabled', 'skipped'].includes(test.status) || !test.title) throw new Error('Malformed Jest case');
      return {
        name: diagnostic(test.fullName || test.title), className: diagnostic(path.relative(process.cwd(), file.name)),
        status: test.status === 'passed' ? 'passed' : test.status === 'failed' ? 'failed' : 'skipped',
        ...(seconds(test.duration) !== undefined ? { duration: seconds(test.duration) / 1000 } : {}),
        ...(test.status !== 'passed' ? { diagnostic: diagnostic(test.status === 'failed' ? (test.failureMessages || []).join('\n') : test.status) } : {})
      };
    });
  });
  const totals = counts(cases);
  if (cases.length !== data.numTotalTests || totals.passed !== data.numPassedTests || totals.failed !== data.numFailedTests || totals.skipped !== data.numPendingTests + (data.numTodoTests || 0)) {
    throw new Error('Jest structured counts do not match retained cases');
  }
  return {
    cases, counts: totals,
    errors: data.testResults.filter(file => file.status === 'failed' && !file.assertionResults.some(test => test.status === 'failed'))
      .map(file => `${diagnostic(path.relative(process.cwd(), file.name))}: file execution failed; ${diagnostic(file.message || 'No failing assertion evidence retained')}`),
    files: data.testResults.map(file => ({ name: diagnostic(path.relative(process.cwd(), file.name)), status: file.status })),
    fileCounts: { passed: data.numPassedTestSuites, failed: data.numFailedTestSuites, skipped: data.numPendingTestSuites, total: data.numTotalTestSuites }
  };
}

function groupResult(suite, result, selected) {
  const base = { key: suite.key, label: suite.label, phase: suite.key === 'jest' ? 'jest' : suite.key === 'aunit' ? 'full-aunit' : 'cli-sap' };
  if (!selected) return { ...base, status: 'not-selected', cases: [] };
  if (!result) return { ...base, status: 'blocked', reason: 'Selected runner did not return a result', cases: [] };
  const cases = result.cases || (result.results || []).map(caseResult);
  const errors = (result.errors || []).map(diagnostic);
  const totals = result.counts || (Array.isArray(result.results) || result.cases ? counts(cases) : result.totalCount != null ? {
    passed: result.passedCount, failed: result.totalCount - result.passedCount, skipped: null
  } : undefined);
  const children = (result.children || []).map(child => ({ ...groupResult(child, child.result, true), parent: suite.key }));
  let status = result.blocked ? 'blocked' : result.skipped ? (result.success ? 'skipped' : 'blocked') : result.success ? 'passed' : 'failed';
  if (!result.skipped && !result.blocked && result.success && (!totals || (cases.length === 0 && (!Number.isFinite(totals.passed + totals.failed) || totals.passed + totals.failed === 0)))) {
    status = 'incomplete'; errors.push('Selected runner returned no case evidence');
  }
  if (totals?.failed && status === 'passed') status = 'failed';
  if ((errors.length || totals?.blocked) && status === 'passed') status = 'incomplete';
  if (children.some(child => ['failed', 'blocked', 'incomplete'].includes(child.status))) status = 'failed';
  return {
    ...base, status, duration: seconds(result.duration), counts: totals, cases, children,
    ...(result.error ? { reason: diagnostic(result.error) } : {}), ...(errors.length ? { errors } : {}),
    ...(result.fileCounts ? { fileCounts: result.fileCounts, files: result.files } : {}),
    ...(result.classCount != null ? { classCount: result.classCount, expectedClassCount: result.expectedClassCount } : {}),
    ...(!Array.isArray(result.results) && !result.cases && totals ? { note: 'Count-only runner; case names and skip counts unavailable' } : {})
  };
}
function buildSummary(suites, results, selectedKeys, metadata) {
  const groups = suites.map(suite => groupResult(suite, results[suite.key], selectedKeys.has(suite.key)));
  for (const group of groups) {
    if (group.status === 'not-selected') {
      const parent = groups.find(candidate => candidate.children?.some(child => child.key === group.key));
      if (parent) {
        group.status = 'nested'; group.parent = parent.key;
        group.reason = 'Executed/reported through Command Tests; standalone invocation not selected';
      }
    }
  }
  return { ...metadata, scope: 'Additional Tests (execution attempts, not unique coverage); changed-ABAP and static checks separate',
    success: groups.every(group => ['passed', 'skipped', 'not-selected', 'nested'].includes(group.status)), groups };
}
function suiteXml(group, cases = group.cases) {
  const identity = `${group.phase}.${group.parent ? group.parent + '.' : ''}${group.key}`;
  const totals = counts(cases);
  const problems = [...(group.errors || [])];
  if (['failed', 'blocked', 'incomplete'].includes(group.status) && !totals.failed && !totals.blocked && !problems.length) problems.push(group.reason || 'Selected runner failed or returned incomplete evidence');
  const entries = cases.map(c => {
    const attrs = `name="${xml(c.name)}" classname="${xml(`${identity}${c.className ? '.' + c.className : ''}`)}"${c.duration != null ? ` time="${c.duration}"` : ''}`;
    return `    <testcase ${attrs}>${c.status === 'blocked' ? `<error message="${xml(c.diagnostic)}">${xml(c.diagnostic)}</error>` : c.status === 'failed' ? `<failure message="${xml(c.diagnostic)}">${xml(c.diagnostic)}</failure>` : c.status === 'skipped' ? `<skipped message="${xml(c.diagnostic)}"/>` : ''}</testcase>`;
  });
  entries.push(...problems.map((problem, index) => `    <testcase name="runner evidence ${index + 1}" classname="${xml(identity)}"><error message="${xml(problem)}">${xml(problem)}</error></testcase>`));
  return `  <testsuite name="${xml(identity)}" tests="${cases.length + problems.length}" failures="${totals.failed}" errors="${problems.length + totals.blocked}" skipped="${totals.skipped}"${group.duration != null ? ` time="${group.duration}"` : ''}>\n${entries.join('\n')}\n  </testsuite>`;
}
function reportXml(group, rawResult) {
  if (group.key === 'aunit' && rawResult?.classes?.length) {
    const classes = rawResult.classes.map(c => ({
      className: `full-aunit.${diagnostic(c.className)}`,
      methods: c.methods.map(m => ({ ...m, name: diagnostic(m.name), testClassName: diagnostic(m.testClassName || ''), title: diagnostic(m.title), details: m.details?.map(diagnostic) }))
    }));
    const unitXml = _buildUnitJUnit(classes);
    return group.errors?.length || ['blocked', 'incomplete'].includes(group.status)
      ? unitXml.replace('</testsuites>', `${suiteXml({ ...group, cases: [] })}\n</testsuites>`) : unitXml;
  }
  const body = group.children?.length
    ? [...group.children.map(child => suiteXml(child)), ...(group.errors?.length || (group.status === 'failed' && group.children.every(child => ['passed', 'skipped'].includes(child.status))) ? [suiteXml({ ...group, cases: [] })] : [])].join('\n')
    : suiteXml(group, group.status === 'skipped' && !group.cases.length
      ? [{ name: 'runner skipped', status: 'skipped', diagnostic: group.reason || 'Optional runner skipped' }]
      : group.cases);
  return `<?xml version="1.0" encoding="UTF-8"?>\n<testsuites>\n${body}\n</testsuites>\n`;
}
function writeReports(repoRoot, summary, results) {
  const directory = path.join(repoRoot, REPORT_DIR);
  fs.rmSync(directory, { recursive: true, force: true });
  fs.mkdirSync(directory, { recursive: true });
  for (const group of summary.groups.filter(g => !['not-selected', 'nested'].includes(g.status))) {
    fs.writeFileSync(path.join(directory, `${group.key}.xml`), reportXml(group, results[group.key]));
  }
  fs.writeFileSync(path.join(directory, 'summary.json'), JSON.stringify(summary, null, 2) + '\n');
}
function printReport(summary, print = console.log) {
  const groups = summary.groups.filter(group => !['nested', 'not-selected'].includes(group.status));
  const rows = [];
  const collect = (group, indent = '') => {
    rows.push({ group, indent });
    for (const child of group.children || []) collect(child, indent + '  ');
  };
  groups.forEach(group => collect(group));
  const number = (value, width) => String(value ?? '—').padStart(width);
  print(`CI TEST RESULTS — ${summary.success ? '✅ PASSED' : '❌ FAILED / INCOMPLETE'}`);
  print(`${'Suite'.padEnd(28)} ${'Result'.padEnd(13)} Passed Failed Skipped Blocked     Time`);
  print('─'.repeat(81));
  for (const { group, indent } of rows) {
    const label = group.key === 'aunit' ? 'ABAP Unit (methods)' : group.label;
    const [icon, ...status] = STATUSES[group.status].split(' ');
    const count = group.counts || {};
    print(`${(indent + label).padEnd(28)} ${icon} ${status.join(' ').padEnd(10)} ${number(count.passed, 6)} ${number(count.failed, 6)} ${number(count.skipped, 7)} ${number(count.blocked, 7)} ${number(group.duration != null ? group.duration.toFixed(1) + 's' : null, 8)}`);
  }
  const problems = rows.filter(({ group }) => ['failed', 'blocked', 'incomplete'].includes(group.status) || group.errors?.length);
  if (problems.length) {
    print('\nFailures / blocked work');
    for (const { group } of problems) {
      // Parent cases already appear in the named children; never print them twice.
      const cases = group.children?.length ? [] : (group.cases || []).filter(item => ['failed', 'blocked'].includes(item.status));
      const reasons = [...new Set([group.reason, ...(group.errors || [])].filter(Boolean))];
      if (!cases.length && !reasons.length) continue;
      print(`  ${group.label}`);
      for (const item of cases.filter(item => item.status === 'failed')) {
        print(`    ❌ ${item.name}`);
        print(`       ${diagnostic(item.diagnostic || 'No diagnostic retained')}`);
      }
      const blocked = cases.filter(item => item.status === 'blocked');
      if (blocked.length) {
        const common = new Set(blocked.map(item => item.diagnostic)).size === 1;
        print(`    🚫 Blocked (${blocked.length})`);
        for (const item of blocked) {
          print(`       - ${item.name}`);
          if (!common) print(`         ${diagnostic(item.diagnostic || 'No diagnostic retained')}`);
        }
        if (common) print(`       Reason: ${diagnostic(blocked[0].diagnostic || 'No diagnostic retained')}`);
      }
      for (const reason of reasons) print(`    ${diagnostic(reason)}`);
    }
  }
  for (const { group } of rows.filter(({ group }) => group.status === 'skipped')) print(`\n⏭️ ${group.label}: ${group.reason || 'Runner skipped'}`);
  const unselected = summary.groups.filter(group => group.status === 'not-selected');
  if (unselected.length) print(`\n⚪ Not selected: ${unselected.map(group => group.label).join('; ')}`);
  print('\nReference');
  print(`  Commit: ${summary.sha || 'SHA unavailable'}`);
  print('  Counts: cases except ABAP Unit methods; command subgroups are included in their parent.');
  for (const { group } of rows) {
    if (group.fileCounts) print(`  ${group.label} files: ${group.fileCounts.passed} passed, ${group.fileCounts.failed} failed, ${group.fileCounts.skipped} skipped, ${group.fileCounts.total} total.`);
    if (group.classCount != null) print(`  ABAP classes: ${group.classCount}/${group.expectedClassCount}.`);
    if (group.note) print(`  ${group.label}: ${group.note}`);
  }
  print(`  Timing: inclusive suite times; ${summary.wallTime.toFixed(1)}s wall (setup/waits included), ${summary.setupDuration.toFixed(1)}s setup.`);
  print(`  Scope: ${summary.scope}`);
  print(`  Reports: ${REPORT_DIR}/summary.json and ${REPORT_DIR}/*.xml; Jenkins → Tests`);
}
module.exports = { REPORT_DIR, diagnostic, jestResult, buildSummary, reportXml, writeReports, printReport };
