/** Discovers and runs ABAP unit classes, retaining real structured method results. */
const path = require('path');
const fs = require('fs');
const { execFileSync } = require('child_process');
const { diagnostic } = require('../helpers/ci-test-report');

function discoverTestClasses(repoRoot) {
  const abapDir = path.join(repoRoot, 'abap');
  if (!fs.existsSync(abapDir)) return [];
  return fs.readdirSync(abapDir)
    .filter(f => f.endsWith('.clas.testclasses.abap'))
    .map(f => ({ name: f.replace('.clas.testclasses.abap', ''), filePath: path.join(abapDir, f) }))
    .sort((a, b) => a.name.localeCompare(b.name));
}

function runAUnitTests(repoRoot, { printSubHeader, printSuccess, printError }) {
  printSubHeader('Running AUnit Tests');
  const startTime = Date.now(), results = [], classes = [], errors = [];
  const testClasses = discoverTestClasses(repoRoot);
  if (!testClasses.length) errors.push('No expected ABAP test classes discovered in abap/');
  for (const { name, filePath } of testClasses) {
    const className = name.toUpperCase();
    let output, commandFailed = false;
    try {
      output = execFileSync(process.execPath, [path.join(repoRoot, 'bin/abapgit-agent'), 'unit', '--files', filePath, '--json'],
        { cwd: repoRoot, encoding: 'utf8', timeout: 180000, stdio: ['pipe', 'pipe', 'pipe'] });
    } catch (error) { output = String(error.stdout || ''); commandFailed = true; }
    try {
      const data = JSON.parse(output);
      if (!Array.isArray(data) || data.length !== 1 || data[0].className !== className) throw new Error('Missing/mismatched structured class identity');
      const entry = data[0];
      if (!Array.isArray(entry.methods) || !entry.methods.length) throw new Error('Zero methods for expected active class; verify its test include XML with abapgit-agent ref');
      if (entry.methods.some(method => !method.name || typeof method.passed !== 'boolean' || (method.executionTime != null && (!Number.isFinite(method.executionTime) || method.executionTime < 0)))) throw new Error('Malformed structured method result');
      const methods = entry.methods.map(method => ({
        name: method.name, testClassName: method.testClassName, passed: method.passed,
        executionTime: method.executionTime, title: diagnostic(method.title), details: method.details?.map(diagnostic)
      }));
      classes.push({ className, methods });
      results.push(...methods.map(method => ({ ...method, className: `${className}${method.testClassName ? '.' + method.testClassName : ''}`, error: [method.title, ...(method.details || [])].filter(Boolean).join('\n') })));
      if (commandFailed && methods.every(method => method.passed)) throw new Error('Unit command failed despite passed method results');
      if (methods.every(method => method.passed)) printSuccess(`${className}: ${methods.length} methods passed`);
      else printError(`${className}: failed methods retained`);
    } catch (error) {
      const message = `${className}: ${diagnostic(error.message)}`;
      errors.push(message); printError(message);
    }
  }
  const duration = ((Date.now() - startTime) / 1000).toFixed(1);
  const passedCount = results.filter(r => r.passed).length, totalCount = results.length;
  const success = !errors.length && passedCount === totalCount;
  (success ? printSuccess : printError)(`AUnit tests: ${passedCount}/${totalCount} methods; ${classes.length}/${testClasses.length} classes (${duration}s)`);
  return { success, results, classes, errors, duration, passedCount, totalCount, classCount: classes.length, expectedClassCount: testClasses.length };
}
module.exports = { runAUnitTests, discoverTestClasses };
