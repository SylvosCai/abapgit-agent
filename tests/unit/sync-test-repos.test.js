'use strict';
jest.setTimeout(30000); // Real local Git histories require multiple bounded subprocesses per case.
const fs = require('node:fs');
const os = require('node:os');
const path = require('node:path');
const { execFileSync } = require('node:child_process');
const { fixture } = require('../helpers/central-catalog');
const { syncRepository, gitClient, publicIdentity, publicEnvironment, sourceEnvironment, credentialReply, options, repositoryEntries, main, run, scanHistory } = require('../../scripts/sync-test-repos');
const git = (cwd, ...args) => execFileSync('git', ['-c', 'commit.gpgsign=false', '-c', 'init.defaultBranch=main', ...args], { cwd, encoding: 'utf8', timeout: 10000, stdio: ['ignore', 'pipe', 'pipe'] }).trim();
const oid = (cwd, ref = 'refs/heads/main') => git(cwd, 'rev-parse', ref);
let dir, source, target, work, client;
beforeEach(() => {
  dir = fs.mkdtempSync(path.join(os.tmpdir(), 'sync-test-')); source = path.join(dir, 'source.git'); target = path.join(dir, 'target.git'); work = path.join(dir, 'work');
  git(dir, 'init', '--bare', source); git(dir, 'init', '--bare', target); git(dir, 'clone', source, work);
  for (const repository of [source, work]) {
    git(repository, 'config', 'user.name', 'Sync Test'); git(repository, 'config', 'user.email', 'sync@example.invalid');
  }
  fs.writeFileSync(path.join(work, 'README.md'), 'public fixture\n'); git(work, 'add', '.'); git(work, 'commit', '-m', 'initial'); git(work, 'push', 'origin', 'main');
  client = gitClient({ ...publicEnvironment(), GIT_CONFIG_GLOBAL: '/dev/null', GIT_CONFIG_NOSYSTEM: '1' });
});
afterEach(() => fs.rmSync(dir, { recursive: true, force: true }));
function commit(text) {
  fs.writeFileSync(path.join(work, 'README.md'), text); git(work, 'add', '.'); git(work, 'commit', '-m', text); git(work, 'push', 'origin', 'main'); return oid(source);
}
const seed = () => git(source, 'push', target, 'refs/heads/main:refs/heads/main');
function request(extra = {}) { return { key: 'fixture', source, target, sourceGit: client, targetGit: client, metadata: async () => ({ visibility: 'public', default_branch: 'main' }), identity: { name: 'Sync Test', email: 'sync@example.invalid' }, ...extra }; }
async function approved(extra = {}) { const plan = await syncRepository(request(extra)); return { ...plan.approval, reviewed: true }; }

test('default dry-run reads remote bare commits, not uncommitted local content; leaves every ref/config unchanged', async () => {
  seed(); const old = oid(target); commit('public update'); fs.writeFileSync(path.join(work, 'README.md'), 'company confidential uncommitted');
  const sourceConfig = fs.readFileSync(path.join(source, 'config')); const targetConfig = fs.readFileSync(path.join(target, 'config'));
  const result = await syncRepository(request());
  expect(result.status).toBe('planned'); expect(result.changes[0].kind).toBe('fast-forward'); expect(result.history.findings).toEqual([]); expect(result.approval.reviewed).toBe(false);
  expect(oid(target)).toBe(old); expect(fs.readFileSync(path.join(source, 'config'))).toEqual(sourceConfig); expect(fs.readFileSync(path.join(target, 'config'))).toEqual(targetConfig);
});
test('approved atomic fast-forward/new branch/tag updates preserve target-only refs', async () => {
  seed(); git(target, 'update-ref', 'refs/heads/archive', oid(target)); const retained = oid(target, 'refs/heads/archive');
  commit('update'); git(source, 'update-ref', 'refs/heads/new-branch', oid(source)); git(source, 'tag', '-a', 'release', '-m', 'public tag');
  const result = await syncRepository(request({ apply: true, approval: await approved() }));
  expect(result.status).toBe('applied'); expect(oid(target)).toBe(oid(source)); expect(oid(target, 'refs/tags/release')).toBe(oid(source, 'refs/tags/release')); expect(oid(target, 'refs/heads/archive')).toBe(retained);
});
test('existing empty target is a new-ref plan, not a missing repository', async () => {
  const plan = await syncRepository(request()); expect(plan.changes[0].kind).toBe('new'); expect(plan.status).toBe('planned');
  const result = await syncRepository(request({ apply: true, approval: { ...plan.approval, reviewed: true } })); expect(result.status).toBe('applied'); expect(oid(target)).toBe(oid(source));
});
test('no reviewed approval or stale source snapshot never writes', async () => {
  seed(); commit('second'); const before = oid(target), approval = await approved();
  expect((await syncRepository(request({ apply: true }))).status).toBe('blocked'); commit('third');
  expect((await syncRepository(request({ apply: true, approval }))).status).toBe('blocked'); expect(oid(target)).toBe(before);
});
test('divergent branches and changed existing tags block the entire repository', async () => {
  seed(); const original = oid(target); commit('source second'); git(target, 'update-ref', 'refs/tags/release', original); git(source, 'update-ref', 'refs/tags/release', oid(source));
  let plan = await syncRepository(request()); expect(plan.status).toBe('blocked'); expect(plan.changes.some(r => r.kind === 'changed-tag')).toBe(true); expect(oid(target)).toBe(original);
  const other = path.join(dir, 'other'); git(dir, 'clone', target, other); git(other, 'config', 'user.name', 'Other'); git(other, 'config', 'user.email', 'other@example.invalid');
  fs.writeFileSync(path.join(other, 'different'), 'divergent'); git(other, 'add', '.'); git(other, 'commit', '-m', 'divergent'); git(other, 'push', 'origin', 'main');
  plan = await syncRepository(request()); expect(plan.changes.some(r => r.kind === 'non-fast-forward')).toBe(true);
});
test('unrelated histories classify non-fast-forward rather than empty/error reads', async () => {
  const other = path.join(dir, 'other'); git(dir, 'clone', target, other); git(other, 'config', 'user.name', 'Other'); git(other, 'config', 'user.email', 'other@example.invalid');
  fs.writeFileSync(path.join(other, 'other'), 'different root'); git(other, 'add', '.'); git(other, 'commit', '-m', 'different root'); git(other, 'push', 'origin', 'main');
  expect((await syncRepository(request())).changes[0].kind).toBe('non-fast-forward');
});
test('deleted secrets in newly reachable history block publication without exposing values', async () => {
  seed(); fs.writeFileSync(path.join(work, 'secret.json'), '{"gitPassword":"fixture-secret-value"}'); git(work, 'add', '.'); git(work, 'commit', '-m', 'add');
  fs.unlinkSync(path.join(work, 'secret.json')); git(work, 'add', '.'); git(work, 'commit', '-m', 'delete'); git(work, 'push', 'origin', 'main');
  const result = await syncRepository(request()); expect(result.status).toBe('blocked'); expect(result.history.findings.some(f => f.kind === 'credential-pattern')).toBe(true); expect(JSON.stringify(result)).not.toContain('fixture-secret-value');
});
test.each(['.abapGitAgent', '.env', 'credentials.key'])('sensitive history path %s is blocked', async name => {
  seed(); fs.writeFileSync(path.join(work, name), 'fixture'); git(work, 'add', '.'); git(work, 'commit', '-m', 'add file'); git(work, 'push', 'origin', 'main');
  expect((await syncRepository(request())).history.findings.some(f => f.kind === 'sensitive-file-path')).toBe(true);
});
test('failed source/target reads and unavailable metadata do not become empty targets or create them', async () => {
  const missing = path.join(dir, 'missing.git'); await expect(syncRepository(request({ target: missing }))).rejects.toThrow(); expect(fs.existsSync(missing)).toBe(false);
  const fail = jest.fn(async () => { throw new Error('read failure'); }); await expect(syncRepository(request({ sourceGit: fail }))).rejects.toThrow('read failure');
  await expect(syncRepository(request({ metadata: async () => { throw new Error('metadata unavailable'); } }))).rejects.toThrow('metadata unavailable');
});
test('exact target lease rejects a concurrent fast-forward that ordinary push would accept', async () => {
  seed(); const second = commit('second'); const third = commit('third'); const approval = await approved();
  const raced = async (args, ...rest) => { if (args[0] === 'push') git(source, 'push', target, `${second}:refs/heads/main`); return client(args, ...rest); };
  await expect(syncRepository(request({ apply: true, approval, targetGit: raced }))).rejects.toThrow(); expect(oid(target)).toBe(second); expect(oid(target)).not.toBe(third);
});
test('remote changes before push and servers without atomic support fail closed', async () => {
  seed(); const second = commit('second'), approval = await approved();
  await expect(syncRepository(request({ apply: true, approval, beforePush: () => git(source, 'push', target, `${second}:refs/heads/main`) }))).rejects.toThrow('changed after review');
  commit('third'); const next = await approved(); git(target, 'config', 'receive.advertiseAtomic', 'false'); const before = oid(target);
  await expect(syncRepository(request({ apply: true, approval: next }))).rejects.toThrow(); expect(oid(target)).toBe(before);
});
test('metadata/default-branch changes cannot be silently applied', async () => {
  const p = await syncRepository(request({ metadata: async () => ({ visibility: 'public', default_branch: 'other' }) })); expect(p.status).toBe('blocked');
  seed(); commit('new'); const approval = await approved();
  expect((await syncRepository(request({ apply: true, approval, metadata: async () => ({ visibility: 'private', default_branch: 'main' }) }))).status).toBe('blocked');
});
test('Git-only central routing ignores SAP binding, enforces origin and never falls back', async () => {
  const f = fixture({ version: 1, systems: {}, gitProfiles: { work: { origin: 'https://git.example', credentials: { provider: 'file', user: 'enterprise', password: 'provider-token' } } } });
  try {
    const envs = await sourceEnvironment({ system: 'nonexistent-SAP', gitProfile: 'work' }, ['https://git.example/owner/repo.git']);
    expect(envs.get('https://git.example/owner/repo.git').env.SYNC_GIT_PASSWORD).toBe('provider-token');
    await expect(sourceEnvironment({ gitProfile: 'work' }, ['https://github.com/owner/repo.git'])).rejects.toThrow('origin');
    await expect(sourceEnvironment({ gitProfile: 'missing' }, ['https://git.example/a/b.git'])).rejects.toThrow('Unknown');
    await expect(sourceEnvironment({ gitProfile: 'work', gitPassword: 'fallback' }, ['https://git.example/a/b.git'])).rejects.toThrow('conflicts');
  } finally { f.cleanup(); }
});
test('legacy credentials need explicit matching origin; absent credentials use native Git', async () => {
  await expect(sourceEnvironment({ gitUsername: 'user', gitPassword: 'token' }, ['https://git.example/a/b'])).rejects.toThrow('legacyOrigin');
  const raw = { gitUsername: 'user', gitPassword: 'token', testRepoSync: { legacyOrigin: 'https://git.example' } };
  expect((await sourceEnvironment(raw, ['https://git.example/a/b'])).get('https://git.example/a/b').configured).toBe(true);
  await expect(sourceEnvironment(raw, ['https://other.example/a/b'])).rejects.toThrow('origin');
  expect((await sourceEnvironment({}, ['https://git.example/a/b'])).get('https://git.example/a/b').configured).toBe(false);
});
test('destination/API environments and command arguments never receive source credentials', async () => {
  process.env.SYNC_GIT_PASSWORD = 'source-token'; process.env.GH_TOKEN = 'enterprise-api-token'; process.env.GIT_PASSWORD = 'legacy-token';
  try { const env = publicEnvironment(); expect(env.SYNC_GIT_PASSWORD).toBeUndefined(); expect(env.GH_TOKEN).toBeUndefined(); expect(env.GIT_PASSWORD).toBeUndefined(); } finally { delete process.env.SYNC_GIT_PASSWORD; delete process.env.GH_TOKEN; delete process.env.GIT_PASSWORD; }
  const env = { ...publicEnvironment(), SYNC_GIT_USER: 'enterprise', SYNC_GIT_PASSWORD: 'fake-secret', SYNC_GIT_ORIGIN: 'https://git.example' };
  expect(credentialReply('get', 'protocol=https\nhost=github.com\n', env)).toBe(''); expect(credentialReply('store', 'protocol=https\nhost=git.example\n', env)).toBe('');
  const output = await run(process.execPath, [path.resolve(__dirname, '../../scripts/sync-test-repos.js'), '--credential-helper', 'get'], { env, input: 'protocol=https\nhost=git.example\n' });
  expect(output.toString()).toBe('username=enterprise\npassword=fake-secret\n\n');
});
test('dynamic configuration/filter rejects credentials, public sources and destination-name collisions', () => {
  const raw = { testRepos: { arbitrary: 'https://git.example/team/new-repository.git', next: 'https://git.example/team/second.git' } };
  expect(repositoryEntries(raw).map(r => r.key)).toEqual(['arbitrary', 'next']); expect(repositoryEntries(raw, 'next')[0].name).toBe('second');
  expect(() => repositoryEntries(raw, 'missing')).toThrow();
  for (const url of ['https://user:token@git.example/a/b.git', 'https://github.com/a/b.git', 'http://git.example/a/b.git', 'https://git.example/a/b.git?token=x']) expect(() => repositoryEntries({ testRepos: { bad: url } })).toThrow();
  expect(() => repositoryEntries({ testRepos: { first: 'https://git.example/a/same.git', second: 'https://git.example/b/same.git' } })).toThrow('collide');
});
test('public target fetch never negotiates with private source objects present', async () => {
  seed(); commit('private-but-reviewed update');
  const targetGit = async (args, cwd, input) => {
    if (args[0] === 'fetch') expect(git(cwd, 'for-each-ref', '--format=%(refname)', 'refs/source/')).toBe('');
    return client(args, cwd, input);
  };
  expect((await syncRepository(request({ targetGit }))).status).toBe('planned');
});
test('valid empty source stays distinct from failed reads; confidential markers block', async () => {
  git(source, 'update-ref', '-d', 'refs/heads/main'); expect((await syncRepository(request())).status).toBe('unchanged');
  git(work, 'push', 'origin', 'main'); commit('company confidential content'); expect((await syncRepository(request())).status).toBe('blocked');
});
test('new tags pointing to blobs are scanned and safely applied', async () => {
  seed(); const file = path.join(work, 'tag-content'); fs.writeFileSync(file, 'public standalone tag');
  const blob = git(work, 'hash-object', '-w', file); git(work, 'tag', 'blob-tag', blob); git(work, 'push', 'origin', 'refs/tags/blob-tag');
  const approval = await approved(); const result = await syncRepository(request({ apply: true, approval })); expect(result.status).toBe('applied'); expect(oid(target, 'refs/tags/blob-tag')).toBe(blob);
});
test('help does not read configuration or initialize credentials', async () => {
  const print = jest.spyOn(console, 'log').mockImplementation(() => {});
  try { await expect(main(['--help'])).resolves.toBe(0); } finally { print.mockRestore(); }
  expect(() => options(['--dry-run', '--apply', '--approval', 'x'])).toThrow('conflicts'); expect(() => options(['--repo', 'a', '--repo', 'b'])).toThrow('Repeated');
});
test('native Git URL rewrites cannot reroute source authentication or content', async () => {
  const sourceGit = jest.fn(async args => { if (args.includes('--get-url')) return Buffer.from('https://github.com/other/recipient.git'); throw new Error('network must not run'); });
  await expect(syncRepository(request({ sourceGit }))).rejects.toThrow('rewriting'); expect(sourceGit).toHaveBeenCalledTimes(1);
});
test('source advancing after push is reported incomplete, not silently current', async () => {
  seed(); const second = commit('approved update'), approval = await approved();
  const targetGit = async (args, ...rest) => { const result = await client(args, ...rest); if (args[0] === 'push') commit('later private update'); return result; };
  await expect(syncRepository(request({ apply: true, approval, targetGit }))).rejects.toThrow('Post-push'); expect(oid(target)).toBe(second); expect(oid(source)).not.toBe(second);
});
test('configured/native source children cannot inherit repository, TLS-bypass or trace overrides', async () => {
  const keys = ['GIT_DIR', 'GIT_WORK_TREE', 'GIT_COMMON_DIR', 'GIT_INDEX_FILE', 'GIT_OBJECT_DIRECTORY', 'GIT_ALTERNATE_OBJECT_DIRECTORIES', 'GIT_NAMESPACE', 'GIT_QUARANTINE_PATH', 'GIT_SSL_NO_VERIFY', 'GIT_TRACE'];
  const previous = Object.fromEntries(keys.map(k => [k, process.env[k]]));
  try {
    for (const key of keys) process.env[key] = '/unrelated/location';
    for (const raw of [{}, { gitUsername: 'user', gitPassword: 'token', testRepoSync: { legacyOrigin: 'https://git.example' } }]) {
      const env = (await sourceEnvironment(raw, ['https://git.example/a/b.git'])).get('https://git.example/a/b.git').env;
      for (const key of keys) expect(env[key]).toBeUndefined();
    }
  } finally { for (const key of keys) if (previous[key] === undefined) delete process.env[key]; else process.env[key] = previous[key]; }
});
test.each(['author', 'committer'])('wrong user-owned %s identity blocks dry-run and approved apply without leaking names', async role => {
  seed(); const before = oid(target);
  fs.writeFileSync(path.join(work, 'README.md'), 'identity update'); git(work, 'add', '.');
  execFileSync('git', ['-c', 'commit.gpgsign=false', 'commit', '-m', 'identity update'], { cwd: work, env: { ...process.env, [`GIT_${role.toUpperCase()}_NAME`]: 'I045696', [`GIT_${role.toUpperCase()}_EMAIL`]: 'SYNC@example.invalid' }, stdio: ['ignore', 'pipe', 'pipe'] });
  git(work, 'push', 'origin', 'main');
  const plan = await syncRepository(request()); expect(plan.status).toBe('blocked');
  expect(plan.history.findings).toContainEqual({ sha: oid(source), kind: 'public-identity-mismatch', role });
  expect(JSON.stringify(plan)).not.toContain('I045696');
  expect((await syncRepository(request({ apply: true, approval: { ...plan.approval, reviewed: true } }))).status).toBe('blocked'); expect(oid(target)).toBe(before);
});
test('third-party author is retained while this user-owned committer must still match', async () => {
  seed(); fs.writeFileSync(path.join(work, 'README.md'), 'third-party update'); git(work, 'add', '.');
  git(work, 'commit', '--author=Other Contributor <other@example.invalid>', '-m', 'third-party update'); git(work, 'push', 'origin', 'main');
  const plan = await syncRepository(request()); expect(plan.status).toBe('planned'); expect(plan.history.findings).toEqual([]);
  await syncRepository(request({ apply: true, approval: { ...plan.approval, reviewed: true } }));
  expect(git(target, 'show', '-s', '--format=%an <%ae>', 'main')).toBe('Other Contributor <other@example.invalid>');
});
test('historical anonymous identities are retained without rewriting or claiming ownership', async () => {
  seed(); const parent = oid(source), tree = git(source, 'rev-parse', `${parent}^{tree}`);
  const content = `tree ${tree}\nparent ${parent}\nauthor  <> 1798163139 +0000\ncommitter  <> 1798163139 +0000\n\nlegacy import\n`;
  const sha = execFileSync('git', ['hash-object', '-t', 'commit', '-w', '--stdin'], { cwd: source, input: content, encoding: 'utf8', stdio: ['pipe', 'pipe', 'pipe'] }).trim();
  git(source, 'update-ref', 'refs/heads/main', sha, parent);
  const plan = await syncRepository(request()); expect(plan.status).toBe('planned'); expect(plan.history.findings).toEqual([]); expect(oid(target)).toBe(parent);
  expect((await syncRepository(request({ apply: true, approval: { ...plan.approval, reviewed: true } }))).status).toBe('applied');
  expect(oid(target)).toBe(sha); expect(git(target, 'cat-file', 'commit', sha)).toBe(content.trim());
});
test.each(['author', 'committer'])('empty user-owned %s name is still blocked', async role => {
  const sha = 'a'.repeat(40), content = `author ${role === 'author' ? '' : 'Sync Test'} <sync@example.invalid> 1798163139 +0000\ncommitter ${role === 'committer' ? '' : 'Sync Test'} <sync@example.invalid> 1798163139 +0000\n\nfixture\n`;
  const git = async args => args[0] === 'rev-list' ? sha : args[0] === 'ls-tree' ? '' : args[1] === '--batch-check' ? `${sha} commit ${content.length}` : content;
  const result = await scanHistory(git, dir, [{ sourceSha: sha }], new Map(), publicIdentity(request().identity));
  expect(result.findings).toContainEqual({ sha, kind: 'public-identity-mismatch', role });
});
test('malformed identity headers still fail closed', async () => {
  const sha = 'a'.repeat(40), content = 'author missing delimiters\ncommitter Sync Test <sync@example.invalid> 1798163139 +0000\n\nfixture\n';
  const git = async args => args[0] === 'rev-list' ? sha : args[0] === 'ls-tree' ? '' : args[1] === '--batch-check' ? `${sha} commit ${content.length}` : content;
  await expect(scanHistory(git, dir, [{ sourceSha: sha }], new Map(), publicIdentity(request().identity))).rejects.toThrow('Commit identity header unavailable');
});
test('identity mismatch hidden in deleted history remains blocked', async () => {
  seed(); git(work, 'config', 'user.name', 'I045696'); commit('old identity'); git(work, 'config', 'user.name', 'Sync Test'); commit('correct current identity');
  const result = await syncRepository(request()); expect(result.status).toBe('blocked'); expect(result.history.findings.filter(f => f.kind === 'public-identity-mismatch')).toHaveLength(2);
});
test('missing identity blocks new publication and a changed policy invalidates approval', async () => {
  seed(); commit('correct identity'); const before = oid(target), plan = await syncRepository(request());
  expect((await syncRepository(request({ identity: undefined }))).status).toBe('blocked');
  expect((await syncRepository(request({ identity: undefined, apply: true, approval: { ...plan.approval, reviewed: true } }))).status).toBe('blocked');
  expect((await syncRepository(request({ identity: { name: 'Different', email: 'different@example.invalid' }, apply: true, approval: { ...plan.approval, reviewed: true } }))).status).toBe('blocked'); expect(oid(target)).toBe(before);
});
test('invalid policy and missing apply policy fail before credential or network initialization', async () => {
  for (const value of [{}, { name: 'Name\nsecret', email: 'sync@example.invalid' }, { name: ' Name', email: 'sync@example.invalid' }, { name: 'Name', email: 'bad' }, { name: 'Name', email: 'bad\u0000@example.invalid' }]) expect(() => publicIdentity(value)).toThrow('publicIdentity');
  expect(publicIdentity({ name: 'Sylvos Cai', email: 'SYNC@EXAMPLE.INVALID' })).toEqual({ name: 'Sylvos Cai', email: 'sync@example.invalid' });
  const config = path.join(dir, '.abapGitAgent'); fs.writeFileSync(config, JSON.stringify({ gitProfile: 'nonexistent', testRepos: { fixture: 'https://git.example/a/b.git' } }));
  await expect(main(['--config', config, '--apply', '--approval', path.join(dir, 'missing.json')])).rejects.toThrow('publicIdentity');
});
test('errors/timeout suppress raw stderr and defaults never enable apply', async () => {
  expect(options([]).apply).toBe(false); expect(() => options(['--apply'])).toThrow('approval'); expect(options(['--repo', 'unit']).repo).toBe('unit');
  await expect(run(process.execPath, ['-e', 'console.error("fake-secret");process.exit(1)'])).rejects.not.toThrow('fake-secret');
  await expect(run(process.execPath, ['-e', 'setTimeout(()=>{},10000)'], { timeout: 20 })).rejects.toMatchObject({ bounded: true });
});
