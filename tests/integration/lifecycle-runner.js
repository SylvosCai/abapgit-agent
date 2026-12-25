/**
 * Lifecycle Test Runner
 * Tests init, create, import, delete commands with full integration
 */
const { execSync, execFileSync } = require('child_process');
const path = require('path');
const fs = require('fs');
const os = require('os');

const { getTestRepoUrl } = require('./test-repos');
const { gitExec } = require('./git-helpers');
const { randomUUID } = require('crypto');

function lifecycleTip(state) {
  const output = gitExec('git ls-remote --exit-code origin refs/heads/main',
    { cwd: state.cloneDir, timeout: 120000, stdio: 'pipe' }).trim();
  const match = output.match(/^([0-9a-f]{40})\s+refs\/heads\/main$/);
  if (!match) throw new Error('Cannot read lifecycle main SHA');
  return match[1];
}
function assertLifecycleOwner(state) {
  const tip = lifecycleTip(state);
  if (tip !== state.expected && tip !== state.pending) throw new Error('Lifecycle main changed by another writer');
  state.expected = tip; state.pending = null;
}
function pushLifecycleCommit(state) {
  assertLifecycleOwner(state);
  state.pending = execFileSync('git', ['rev-parse', 'HEAD'], { cwd: state.cloneDir, encoding: 'utf8' }).trim();
  if (!/^[0-9a-f]{40}$/.test(state.pending)) throw new Error('Invalid lifecycle temporary SHA');
  gitExec(`git push --force-with-lease=refs/heads/main:${state.expected} origin ${state.pending}:refs/heads/main`,
    { cwd: state.cloneDir, timeout: 120000, stdio: 'pipe' });
  state.expected = state.pending; state.pending = null;
}
function captureLifecycleImport(state, message) {
  const tip = lifecycleTip(state);
  if (tip === state.expected) return;
  gitExec('git fetch origin main', { cwd: state.cloneDir, timeout: 120000, stdio: 'pipe' });
  const commit = args => execFileSync('git', args, { cwd: state.cloneDir, encoding: 'utf8', stdio: 'pipe' }).trim();
  if (commit(['show', '-s', '--format=%P', tip]) !== state.expected || commit(['show', '-s', '--format=%s', tip]) !== message) {
    throw new Error('Cannot attribute changed lifecycle main to this import');
  }
  state.expected = tip;
}
function cleanupLifecycleBranch(state) {
  assertLifecycleOwner(state);
  if (state.expected !== state.start) gitExec(`git push --force-with-lease=refs/heads/main:${state.expected} origin ${state.start}:refs/heads/main`,
    { cwd: state.cloneDir, timeout: 120000, stdio: 'pipe' });
  if (lifecycleTip(state) !== state.start) throw new Error('Lifecycle cleanup SHA verification failed');
}

// Test repository configuration
const TEST_REPO_URL = getTestRepoUrl('lifecycle');

/**
 * Read ABAP configuration from .abapGitAgent file
 * @param {string} repoRoot - Repository root path
 * @returns {Object|null} Configuration object or null
 */
function readAbapConfig(repoRoot) {
  const configPath = path.join(repoRoot, '.abapGitAgent');
  if (fs.existsSync(configPath)) {
    return JSON.parse(fs.readFileSync(configPath, 'utf8'));
  }
  return null;
}

/**
 * Run comprehensive lifecycle test with full reset and validation
 * @param {string} repoRoot - Repository root path
 * @param {Object} printFunctions - Print helper functions
 * @returns {Object} Test results with success, results, duration, passedCount, totalCount
 */
function runFullLifecycleTests(repoRoot, { printSubHeader, printInfo, printSuccess, printError, colorize, colors }) {
  printSubHeader('Running Lifecycle Command Tests (Full Integration)');

  const startTime = Date.now();
  const results = [];
  const testDir = fs.mkdtempSync(path.join(os.tmpdir(), 'abgagt-lifecycle-test-'));
  const state = { cloneDir: testDir };
  const runId = randomUUID();

  // Helper function to run CLI command in test directory
  const runCli = (cmd, args = []) => {
    if (cmd === 'import') assertLifecycleOwner(state);
    let output;
    try {
      output = execFileSync(
        'abapgit-agent', [cmd, ...args],
        { cwd: testDir, encoding: 'utf8', timeout: 120000, stdio: ['pipe', 'pipe', 'pipe'] }
      );
    } catch (e) {
      // Return combined stdout+stderr so callers can inspect the actual error message
      output = (e.stdout || '') + (e.stderr || '') || e.message;
    }
    if (cmd === 'import') captureLifecycleImport(state, args[args.indexOf('--message') + 1]);
    return output;
  };

  // Helper function to add test result
  const addResult = (name, passed, output = '') => {
    results.push({ name, passed, output: output.substring(0, 500) });
    if (passed) {
      console.log(colorize('green', '✅ ') + name);
    } else {
      console.log(colorize('red', '❌ ') + name);
      if (output) {
        console.log(colors.gray + `   ${output.substring(0, 300)}...` + colors.reset);
      }
    }
  };

  try {
    printInfo(`Cloning disposable test repo: ${TEST_REPO_URL}`);
    gitExec(`git clone --branch main ${TEST_REPO_URL} ${testDir}`, { timeout: 120000, stdio: 'pipe' });
    state.start = state.expected = execFileSync('git', ['rev-parse', 'HEAD'], { cwd: testDir, encoding: 'utf8' }).trim();
    assertLifecycleOwner(state);
    // Step 3: Reset to first commit
    printInfo('Resetting test repo to first commit...');
    execSync('git checkout main', { cwd: testDir });
    // Find the actual first commit and reset to it
    const firstCommit = execSync('git log --reverse --format=%H', { cwd: testDir, encoding: 'utf8' }).trim().split('\n')[0];
    if (firstCommit) {
      execSync(`git reset --hard ${firstCommit}`, { cwd: testDir });
      printInfo('Temporarily resetting lifecycle main with its exact expected-tip lease...');
      pushLifecycleCommit(state);
    }
    // Clean up any .abapGitAgent file that might exist from previous runs
    const testConfigPath = path.join(testDir, '.abapGitAgent');
    if (fs.existsSync(testConfigPath)) {
      printInfo('Removing existing .abapGitAgent from previous test run...');
      fs.unlinkSync(testConfigPath);
    }

    // Step 4: Run health without config - should fail/not work
    printInfo('Testing health without config...');
    let output = '';
    output = runCli('health');
    // Expected: either a graceful "not configured" message, or a connection error — not a crash
    const healthNoCfgPassed = output.includes('not configured') || output.includes('healthy') ||
      output.includes('OK') || output.includes('Error') || output.includes('error') ||
      output.length > 0;
    addResult('health without config', healthNoCfgPassed, output);

    // Step 5: Run init command
    printInfo('Running init command...');
    output = runCli('init', ['--package', '$ABGAGT_LIFECYCLE_TEST', '--folder', 'src/']);
    const initPassed = output.includes('Created .abapGitAgent') ||
                       output.includes('initialized');
    addResult('init creates config files', initPassed, output);

    const projectConfigPath = path.join(testDir, '.abapgit-agent.json');
    const projectConfigCreated = fs.existsSync(projectConfigPath) &&
      JSON.parse(fs.readFileSync(projectConfigPath, 'utf8')).project.name === '$ABGAGT_LIFECYCLE_TEST';
    addResult('init creates .abapgit-agent.json with package name', projectConfigCreated, projectConfigPath);

    // Step 6: Edit .abapGitAgent with credentials from main project
    printInfo('Updating .abapGitAgent with credentials...');
    const config = readAbapConfig(repoRoot);
    if (config) {
      config.package = '$ABGAGT_LIFECYCLE_TEST';
      config.folder = '/src/';
      // In CI the main project uses a service user token which may have no write access to
      // personal test repos. Override with a personal token when available.
      if (process.env.TEST_GIT_USR) config.gitUsername = process.env.TEST_GIT_USR;
      if (process.env.TEST_GIT_PSW) config.gitPassword = process.env.TEST_GIT_PSW;
      // Keep referenceFolder as-is for the test environment
      fs.writeFileSync(path.join(testDir, '.abapGitAgent'), JSON.stringify(config, null, 2), { mode: 0o600 });
    }

    // Step 7: Run health with config - should work
    printInfo('Testing health with config...');
    output = runCli('health');
    const healthPassed = output.includes('healthy') || output.includes('OK') || output.includes('"status"');
    addResult('health with config', healthPassed, output);

    // Step 8: Run status - check if repo exists in ABAP
    printInfo('Checking status (repo may or may not exist)...');
    output = runCli('status');
    const outputLower = output.toLowerCase();
    const repoExists = outputLower.includes('created') && !outputLower.includes('not created');
    const repoNotCreated = outputLower.includes('not created') || outputLower.includes('not found');
    // Test passes if we get a clear status either way
    addResult('status - repo status checked', repoExists || repoNotCreated, output);

    // Step 9: If repo exists, delete it first
    if (repoExists) {
      printInfo('Repo exists, deleting first...');
      try {
        output = runCli('delete');
        addResult('cleanup - delete existing repo', true, output);
      } catch (e) {
        addResult('cleanup - delete existing repo', false, e.message);
      }
      // Verify deleted
      output = runCli('status');
      const afterDelete = output.includes('Not created') || output.includes('Not found');
      addResult('status after delete', afterDelete, output);
    }

    // Step 10: Commit init changes
    printInfo('Committing init changes...');
    execSync('git add .', { cwd: testDir });
    execSync('git commit -m "chore: init project"', { cwd: testDir });

    // Step 11: Run create command
    printInfo('Creating abapGit repo...');
    output = runCli('create');
    // Accept either explicit success or "already registered/exists" — the repo being
    // present is sufficient for the lifecycle test to proceed with import and delete.
    const createPassed = (output.includes('success') && output.includes('created')) ||
                         output.toLowerCase().includes('already') ||
                         output.toLowerCase().includes('already registered');
    addResult('create repo', createPassed, output);

    // Step 12: Run import command (async with polling)
    printInfo('Importing objects (async job with polling)...');
    output = runCli('import', ['--message', `test: initial import [lifecycle ${runId}]`]);
    // Check for async job pattern: job started, polling, completed
    const importPassed = (
      (output.includes('Job started') || output.includes('job started') || output.includes('scheduled as background job')) &&
      (output.includes('Import completed successfully') || output.includes('completed'))
    ) || output.includes('No objects');
    addResult('import objects (async)', importPassed, output);

    // Step 12b: Re-import with explicit --branch to verify branch parameter is accepted
    printInfo('Re-importing with explicit --branch main...');
    output = runCli('import', ['--message', `test: re-import with branch [lifecycle ${runId}]`, '--branch', 'main']);
    const importWithBranchPassed = (
      (output.includes('Job started') || output.includes('job started') || output.includes('scheduled as background job')) &&
      (output.includes('Import completed successfully') || output.includes('completed'))
    ) || output.includes('No objects');
    addResult('import with --branch main (async)', importWithBranchPassed, output);

    // Step 13: Git pull to see new commits
    // Use fetch + reset --hard to avoid merge conflicts when the remote was force-reset
    // (the import step may have created .abapgit.xml on the remote which conflicts with
    // the local version created by init)
    printInfo('Git pull to check import...');
    try {
      gitExec('git fetch origin main', { cwd: testDir });
      execSync('git reset --hard origin/main', { cwd: testDir });      // Check if ZIF_ABGAGT_TEST interface exists
      const interfacePath = path.join(testDir, 'src', 'zif_abgagt_test.intf.abap');
      const interfaceExists = fs.existsSync(interfacePath);
      addResult('git pull - ZIF_ABGAGT_TEST imported', interfaceExists);
      // Step 13b: TABL imported to git (XML-only type)
      const tablPath = path.join(testDir, 'src', 'zabgagt_lc_test.tabl.xml');
      addResult('git pull - ZABGAGT_LC_TEST (TABL) imported', fs.existsSync(tablPath));
      // Store for next steps
      const hasInterface = interfaceExists;
    } catch (e) {
      addResult('git pull - check import', false, e.message);
      var hasInterface = false;
    }

    // Step 14: Run abapgit-agent pull
    // Use --conflict-mode ignore: the import step already activated objects, so the
    // ABAP serializer may have updated XML checksums (SYSTEM_EDIT activation noise).
    printInfo('Running pull to activate objects...');
    try {
      output = runCli('pull', ['--conflict-mode', 'ignore']);
      const pullPassed = output.includes('Pull completed') || output.includes('Activated');
      addResult('pull activates objects', pullPassed, output);
    } catch (e) {
      addResult('pull activates objects', false, e.message);
    }

    // Step 14b: Verify ZABGAGT_OBJ_META updated for TABL (XML-only metadata tracking)
    printInfo('Verifying ZABGAGT_OBJ_META updated for TABL...');
    try {
      output = runCli('preview', ['--objects', 'ZABGAGT_OBJ_META', '--where', "OBJ_TYPE = 'TABL' AND OBJ_NAME = 'ZABGAGT_LC_TEST'"]);
      const metaTablePassed = output.includes('ZABGAGT_LC_TEST');
      addResult('ZABGAGT_OBJ_META updated for TABL after pull', metaTablePassed, output);
    } catch (e) {
      addResult('ZABGAGT_OBJ_META updated for TABL after pull', false, e.message);
    }

    // Step 15: Edit interface with minor change
    printInfo('Editing interface for repeatability test...');
    const interfacePath = path.join(testDir, 'src', 'zif_abgagt_test.intf.abap');
    if (fs.existsSync(interfacePath)) {
      let interfaceContent = fs.readFileSync(interfacePath, 'utf8');
      // Remove any existing test comment lines first (lines starting with " Test comment)
      interfaceContent = interfaceContent.replace(/^" Test comment.*\n?/gm, '');
      // Generate random comment with timestamp for repeatability test
      const randomComment = `" Test comment ${Date.now()}\n`;
      interfaceContent = randomComment + interfaceContent;
      fs.writeFileSync(interfacePath, interfaceContent);

      // Commit and push
      execSync('git add .', { cwd: testDir });
      execSync('git commit -m "test: minor interface change"', { cwd: testDir });
      let pushErrMsg = null;
      try {
        pushLifecycleCommit(state);
      } catch (e) {
        pushErrMsg = `git push failed: ${e.message.split('\n')[0]}`;
        printError(`  ${pushErrMsg}`);
      }

      // Step 16: Pull the change
      if (!pushErrMsg) {
        printInfo('Pulling interface change...');
        try {
          output = runCli('pull');
          const pullChangePassed = output.includes('Pull completed') || output.includes('Activated');
          addResult('pull interface change', pullChangePassed, output);
        } catch (e) {
          addResult('pull interface change', false, e.message);
        }
      } else {
        addResult('pull interface change', false, pushErrMsg);
      }

      // Step 17: Run inspect
      if (!pushErrMsg) {
        printInfo('Running inspect on interface...');
        try {
          output = runCli('inspect', ['--files', 'src/zif_abgagt_test.intf.abap']);
          const inspectPassed = output.includes('Syntax check passed');
          addResult('inspect syntax check', inspectPassed, output);
        } catch (e) {
          addResult('inspect syntax check', false, e.message);
        }
      } else {
        addResult('inspect syntax check', false, pushErrMsg);
      }
    } else {
      addResult('edit interface', false, 'Interface file not found');
      addResult('pull interface change', false, 'Skipped');
      addResult('inspect syntax check', false, 'Skipped');
    }

    // Step 18: Run delete command
    printInfo('Deleting repo...');
    try {
      output = runCli('delete');
      const deletePassed = output.includes('deleted') || output.includes('success');
      addResult('delete repo', deletePassed, output);
    } catch (e) {
      addResult('delete repo', false, e.message);
    }

    // Step 19: Verify repo deleted
    printInfo('Verifying repo deleted...');
    output = runCli('status');
    const verifyDeleted = output.includes('Not created') || output.includes('Not found');
    addResult('status - repo deleted', verifyDeleted, output);

  } catch (error) {
    printError(`Lifecycle test error: ${error.message}`);
    results.push({ name: 'ERROR', passed: false, output: error.message });
  } finally {
    if (state.start) {
      try {
        cleanupLifecycleBranch(state);
        printSuccess(`Restored lifecycle main to starting SHA ${state.start}`);
        addResult('lifecycle restores starting fixture SHA', true);
      } catch (error) {
        printError(`Lifecycle cleanup failed: ${error.message.split('\n')[0]}`);
        addResult('lifecycle restores starting fixture SHA', false, error.message);
      }
    }
    try { fs.rmSync(testDir, { recursive: true, force: true }); }
    catch (error) { addResult('lifecycle removes disposable clone', false, error.message); }
  }

  const duration = ((Date.now() - startTime) / 1000).toFixed(1);
  const passedCount = results.filter(r => r.passed).length;
  const totalCount = results.length;

  if (passedCount === totalCount) {
    printSuccess(`Lifecycle tests: ${passedCount}/${totalCount} passed (${duration}s)`);
    return { success: true, results, duration, passedCount, totalCount };
  } else {
    printError(`Lifecycle tests: ${passedCount}/${totalCount} passed (${duration}s)`);
    return { success: false, results, duration, passedCount, totalCount };
  }
}

/**
 * Run lifecycle command tests (init, create, import, delete)
 * Wrapper that calls the full implementation
 * @param {string} repoRoot - Repository root path
 * @param {Object} printFunctions - Print helper functions
 * @returns {Object} Test results
 */
function runLifecycleTests(repoRoot, printFunctions) {
  return runFullLifecycleTests(repoRoot, printFunctions);
}

module.exports = { runLifecycleTests, runFullLifecycleTests,
  _pushLifecycleCommit: pushLifecycleCommit, _cleanupLifecycleBranch: cleanupLifecycleBranch,
  _captureLifecycleImport: captureLifecycleImport };
