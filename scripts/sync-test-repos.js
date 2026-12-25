#!/usr/bin/env node
'use strict';

const fs = require('node:fs');
const os = require('node:os');
const path = require('node:path');
const crypto = require('node:crypto');
const { spawn } = require('node:child_process');
const { createConnectionContext } = require('../src/utils/connection-context');
const schema = require('../src/utils/central-catalog');
const OWNER = 'SylvosCai';
const TIMEOUT = 60000;
const LIMIT = 32 * 1024 * 1024;
const active = new Set();
const quote = value => `'${value.replace(/'/g, `'\\''`)}'`;

function run(executable, args, { cwd, env = process.env, input = '', timeout = TIMEOUT } = {}) {
  return new Promise((resolve, reject) => {
    const child = spawn(executable, args, { cwd, env, detached: true, stdio: ['pipe', 'pipe', 'pipe'] });
    const chunks = []; let bytes = 0, stopped = false;
    const stop = () => { if (child.pid) { try { process.kill(-child.pid, 'SIGKILL'); } catch {} } };
    const timer = setTimeout(() => { stopped = true; stop(); }, timeout);
    if (child.pid) active.add(child.pid);
    child.stdout.on('data', data => { bytes += data.length; if (bytes > LIMIT) { stopped = true; stop(); } else chunks.push(data); });
    // Never surface Git/provider stderr: it can contain credentials or remote-controlled text.
    child.stderr.on('data', () => {});
    child.stdin.on('error', () => {});
    child.on('error', () => { clearTimeout(timer); active.delete(child.pid); reject(new Error(`${executable} could not start`)); });
    child.on('close', code => {
      clearTimeout(timer); active.delete(child.pid); stop();
      if (code === 0 && !stopped) resolve(Buffer.concat(chunks));
      else { const error = new Error(`${executable} failed (timeout/output limit or exit ${code})`); error.exitCode = code; error.bounded = stopped; reject(error); }
    });
    child.stdin.end(input);
  });
}
function publicEnvironment() {
  const env = {};
  for (const key of ['PATH', 'HOME', 'USER', 'LOGNAME', 'LANG', 'LC_ALL', 'LC_CTYPE', 'TMPDIR', 'SSH_AUTH_SOCK', 'SSH_AGENT_PID', 'GH_CONFIG_DIR', 'XDG_CONFIG_HOME', 'SSL_CERT_FILE', 'SSL_CERT_DIR']) {
    if (process.env[key] !== undefined) env[key] = process.env[key];
  }
  return { ...env, GIT_TERMINAL_PROMPT: '0', GCM_INTERACTIVE: 'Never', GIT_ASKPASS: '/usr/bin/false' };
}
async function sourceEnvironment(raw, urls) {
  const binding = {};
  for (const key of ['gitProfile', 'gitUsername', 'gitPassword']) if (schema.own(raw, key)) binding[key] = raw[key];
  if (!schema.own(raw, 'gitProfile')) {
    for (const [key, variable] of [['gitUsername', 'GIT_USERNAME'], ['gitPassword', 'GIT_PASSWORD']]) binding[key] ??= process.env[variable];
  }
  const flat = !schema.own(binding, 'gitProfile') && (binding.gitUsername !== undefined || binding.gitPassword !== undefined);
  if (flat && (!binding.gitUsername || !binding.gitPassword || !raw.testRepoSync?.legacyOrigin)) throw new Error('Legacy Git credentials require both fields and testRepoSync.legacyOrigin');
  const context = await createConnectionContext(binding); // Git-only subset: never resolve a SAP binding.
  const environments = new Map();
  for (const url of urls) {
    if (flat && schema.origin(raw.testRepoSync.legacyOrigin) !== new URL(url).origin) throw new Error('Legacy Git credential origin does not match source');
    const credentials = await context.resolveGitCredentials(url);
    const env = { ...process.env, ...publicEnvironment() };
    const configured = schema.own(binding, 'gitProfile') || flat;
    if (configured) {
      if (![credentials.username, credentials.password].every(v => typeof v === 'string' && v.length && !/[\r\n\0]/.test(v))) throw new Error('Git credentials must be nonempty single-line values');
      Object.assign(env, { SYNC_GIT_USER: credentials.username, SYNC_GIT_PASSWORD: credentials.password, SYNC_GIT_ORIGIN: new URL(url).origin, GIT_CONFIG_GLOBAL: '/dev/null', GIT_CONFIG_NOSYSTEM: '1' });
    }
    for (const key of Object.keys(env)) {
      if (/^GIT_(?:DIR|WORK_TREE|COMMON_DIR|INDEX_FILE|OBJECT_DIRECTORY|ALTERNATE_OBJECT_DIRECTORIES|NAMESPACE|QUARANTINE_PATH)$/.test(key) || key.startsWith('GIT_TRACE') || key === 'GIT_CURL_VERBOSE' || key === 'GIT_SSL_NO_VERIFY' || key === 'NODE_OPTIONS' || key.startsWith('NODE_DEBUG') || (configured && /^GIT_CONFIG_(?:COUNT|PARAMETERS|KEY_\d+|VALUE_\d+)$/.test(key))) delete env[key];
    }
    environments.set(url, { env, configured });
  }
  return environments;
}
function credentialReply(action, text, env) {
  if (action !== 'get') return '';
  const fields = Object.fromEntries(text.trim().split('\n').map(line => { const i = line.indexOf('='); return [line.slice(0, i), line.slice(i + 1)]; }));
  let recipient;
  try { recipient = schema.destination(`https://${fields.host}`); } catch { return ''; }
  if (fields.protocol !== 'https' || recipient !== env.SYNC_GIT_ORIGIN || !env.SYNC_GIT_USER || !env.SYNC_GIT_PASSWORD) return '';
  if ([env.SYNC_GIT_USER, env.SYNC_GIT_PASSWORD].some(v => /[\r\n\0]/.test(v))) return '';
  return `username=${env.SYNC_GIT_USER}\npassword=${env.SYNC_GIT_PASSWORD}\n\n`;
}
function gitClient(env, configured = false, label = 'Git') {
  const options = ['-c', 'http.followRedirects=false', '-c', 'http.sslVerify=true'];
  if (configured) options.push('-c', 'credential.helper=', '-c', 'credential.useHttpPath=true', '-c', `credential.helper=!${quote(process.execPath)} ${quote(__filename)} --credential-helper`);
  return async (args, cwd, input) => {
    try { return await run('git', [...options, ...args], { env, cwd, input }); }
    catch (error) { error.message = `${label}: ${error.message}`; throw error; }
  };
}
function refs(bytes) {
  const result = new Map();
  for (const line of bytes.toString('utf8').trim().split('\n').filter(Boolean)) {
    const [sha, name, extra] = line.split(/\s+/);
    if (!/^[a-f0-9]{40}$/.test(sha) || !/^refs\/(heads|tags)\/.+/.test(name) || extra || result.has(name)) throw new Error('Invalid remote ref advertisement');
    result.set(name, sha);
  }
  return result;
}
const sorted = map => [...map].sort(([a], [b]) => a.localeCompare(b));
const same = (a, b) => JSON.stringify(sorted(a)) === JSON.stringify(sorted(b));
async function exactUrl(git, url, cwd) {
  if ((await git(['ls-remote', '--get-url', url], cwd)).toString().trim() !== url) throw new Error('Git URL rewriting changes the approved recipient; refusing transport');
}
async function readRefs(git, url) { await exactUrl(git, url); return refs(await git(['ls-remote', '--refs', '--heads', '--tags', url])); }
async function fetchRefs(git, url, cwd, namespace, expected) {
  await exactUrl(git, url, cwd);
  await git(['fetch', '--no-tags', url, `refs/heads/*:refs/${namespace}/heads/*`, `refs/tags/*:refs/${namespace}/tags/*`], cwd);
  const actual = refs((await git(['for-each-ref', '--format=%(objectname) %(refname)', `refs/${namespace}/`], cwd)).toString().replaceAll(`refs/${namespace}/`, 'refs/'));
  if (!same(actual, expected)) throw new Error('Remote changed while fetching; rerun dry-run');
}
function publicIdentity(value) {
  if (value === undefined) return null;
  if (!schema.object(value) || typeof value.name !== 'string' || !value.name.trim() || value.name !== value.name.trim() || /[<>\x00-\x1f\x7f-\x9f]/.test(value.name) || typeof value.email !== 'string' || !/^[^\s<>@\x00-\x1f\x7f-\x9f]+@[^\s<>@\x00-\x1f\x7f-\x9f]+$/.test(value.email)) throw new Error('Invalid testRepoSync.publicIdentity name/email');
  return { name: value.name, email: value.email.toLowerCase() };
}
async function scanHistory(git, cwd, updates, target, identity) {
  if (!updates.length) return { digest: crypto.createHash('sha256').update('').digest('hex'), commits: [], findings: [] };
  const objects = (await git(['rev-list', '--objects', '--no-object-names', ...updates.map(r => r.sourceSha), '--not', ...target.values()], cwd)).toString().trim().split('\n').filter(Boolean).sort();
  if (objects.length > 20000) throw new Error('History exceeds review limit');
  const checked = (await git(['cat-file', '--batch-check'], cwd, objects.join('\n') + '\n')).toString().trim().split('\n').filter(Boolean);
  const commits = [], findings = [];
  for (const line of checked) {
    const [sha, type, size] = line.split(' ');
    if (!/^[a-f0-9]{40}$/.test(sha) || !['commit', 'tree', 'blob', 'tag'].includes(type) || !/^\d+$/.test(size)) throw new Error('History object unavailable');
    if (Number(size) > 4 * 1024 * 1024) throw new Error('History object exceeds review limit');
    if (type === 'commit') commits.push(sha);
    if (type === 'commit' || type === 'tree') {
      const tree = (await git(['ls-tree', '-rz', sha], cwd)).toString().split('\0');
      if (tree.some(entry => /\t(?:.*\/)?(?:\.abapGitAgent|\.env(?:\..*)?|\.netrc|id_rsa|id_ed25519|[^/]+\.(?:p12|pfx|key))$/.test(entry))) findings.push({ sha, kind: 'sensitive-file-path' });
    }
    const content = (await git(['cat-file', type, sha], cwd)).toString('utf8');
    if (type === 'commit' && identity) {
      const header = content.split('\n\n', 1)[0];
      for (const role of ['author', 'committer']) {
        const line = header.match(new RegExp(`^${role} (.*) <([^>]*)> [0-9]+ [+-][0-9]{4}$`, 'm'));
        if (!line) throw new Error('Commit identity header unavailable');
        if (line[2].toLowerCase() === identity.email && line[1] !== identity.name) findings.push({ sha, kind: 'public-identity-mismatch', role });
      }
    }
    if (/-----BEGIN [^-]*PRIVATE KEY(?: BLOCK)?-----|gh[pousr]_[A-Za-z0-9]{36,}|github_pat_[A-Za-z0-9_]{50,}|AKIA[A-Z0-9]{16}|"(?:gitPassword|password|passwd|api[_-]?key|access[_-]?token)"\s*:\s*"(?!YOUR_|REPLACE_|<|example|\$\{)[^"\s][^"]*"/i.test(content)) findings.push({ sha, kind: 'credential-pattern' });
    if (/\b(?:strictly confidential|company confidential|internal use only)\b/i.test(content)) findings.push({ sha, kind: 'confidential-content-marker' });
  }
  return { digest: crypto.createHash('sha256').update(objects.join('\n')).digest('hex'), commits, findings };
}
async function syncRepository({ key, source, target, sourceGit, targetGit, metadata, apply = false, approval, beforePush, identity }) {
  identity = publicIdentity(identity);
  const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'abgagt-sync-'));
  fs.chmodSync(dir, 0o700);
  try {
    const initialMetadata = await metadata();
    const sourceRefs = await readRefs(sourceGit, source), targetRefs = await readRefs(targetGit, target);
    await targetGit(['init', '--bare', dir]);
    // Fetch public refs first so negotiation cannot advertise private source commits to GitHub.com.
    await fetchRefs(targetGit, target, dir, 'target', targetRefs);
    await fetchRefs(sourceGit, source, dir, 'source', sourceRefs);
    const changes = [];
    for (const [ref, sha] of sorted(sourceRefs)) {
      const old = targetRefs.get(ref);
      let kind = old === sha ? 'unchanged' : !old ? 'new' : ref.startsWith('refs/tags/') ? 'changed-tag' : 'non-fast-forward';
      if (kind === 'non-fast-forward') {
        try { if ((await targetGit(['merge-base', sha, old], dir)).toString().trim() === old) kind = 'fast-forward'; }
        catch (error) { if (error.exitCode !== 1 || error.bounded) throw error; }
      }
      changes.push({ ref, sourceSha: sha, targetSha: old || null, kind });
    }
    for (const [ref, sha] of sorted(targetRefs)) if (!sourceRefs.has(ref)) changes.push({ ref, targetSha: sha, kind: 'target-only' });
    const updates = changes.filter(r => ['new', 'fast-forward'].includes(r.kind));
    const history = await scanHistory(targetGit, dir, updates, targetRefs, identity);
    const fingerprint = crypto.createHash('sha256').update(JSON.stringify({ source, target, sourceRefs: sorted(sourceRefs), targetRefs: sorted(targetRefs), visibility: initialMetadata.visibility, defaultBranch: initialMetadata.default_branch, history: history.digest, publicIdentity: identity })).digest('hex');
    const review = { key, source, target, fingerprint, reviewed: false };
    const reasons = [];
    if (updates.length && !identity) reasons.push('Configure testRepoSync.publicIdentity before reviewing publication');
    if (changes.some(r => ['non-fast-forward', 'changed-tag'].includes(r.kind))) reasons.push('Divergence or changed existing tag requires separate resolution');
    if (history.findings.length) reasons.push('Publication scan findings must be resolved before approval');
    if (updates.length && !targetRefs.size && initialMetadata.default_branch && !sourceRefs.has(`refs/heads/${initialMetadata.default_branch}`)) reasons.push('First push could change the empty target default branch');
    const blocked = reasons.length > 0;
    const result = { key, source, target, status: blocked ? 'blocked' : updates.length ? 'planned' : 'unchanged', reasons, changes, history, approval: review };
    if (blocked || !apply || !updates.length) return result;
    if (!approval || approval.reviewed !== true || ['key', 'source', 'target', 'fingerprint'].some(k => approval[k] !== review[k])) return { ...result, status: 'blocked', error: 'Explicit reviewed scope/history approval does not match this snapshot' };
    if (beforePush) await beforePush();
    const currentMetadata = await metadata();
    if (!same(await readRefs(sourceGit, source), sourceRefs) || !same(await readRefs(targetGit, target), targetRefs) || currentMetadata.visibility !== initialMetadata.visibility || currentMetadata.default_branch !== initialMetadata.default_branch) throw new Error('Remote scope changed after review; rerun dry-run');
    const leases = updates.map(r => `--force-with-lease=${r.ref}:${r.targetSha || ''}`);
    const refspecs = updates.map(r => `refs/source/${r.ref.slice(5)}:${r.ref}`);
    await targetGit(['push', '--atomic', '--porcelain', ...leases, target, ...refspecs], dir);
    const expected = new Map([...targetRefs, ...sourceRefs]);
    const finalMetadata = await metadata();
    if (!same(await readRefs(sourceGit, source), sourceRefs) || !same(await readRefs(targetGit, target), expected) || finalMetadata.visibility !== initialMetadata.visibility || finalMetadata.default_branch !== initialMetadata.default_branch) throw new Error('Post-push SHAs or metadata differ; synchronization incomplete or uncertain');
    return { ...result, status: 'applied' };
  } finally { fs.rmSync(dir, { recursive: true, force: true }); }
}
function options(args) {
  const result = { config: path.resolve('.abapGitAgent'), apply: false }, seen = new Set();
  for (let i = 0; i < args.length; i++) {
    if (seen.has(args[i])) throw new Error('Repeated option');
    seen.add(args[i]);
    if (args[i] === '--apply') result.apply = true;
    else if (args[i] === '--dry-run') { /* default */ }
    else if (['--config', '--repo', '--approval'].includes(args[i])) {
      if (!args[i + 1] || args[i + 1].startsWith('--')) throw new Error('Missing option value');
      result[args[i].slice(2)] = args[++i];
    } else throw new Error('Unknown option');
  }
  if (result.apply && seen.has('--dry-run')) throw new Error('--dry-run conflicts with --apply');
  if (result.apply && !result.approval) throw new Error('--apply requires a reviewed --approval file');
  return result;
}
function repositoryEntries(raw, filter) {
  if (!schema.object(raw.testRepos) || !Object.keys(raw.testRepos).length) throw new Error('Configure nonempty testRepos in the selected local .abapGitAgent');
  if (filter && !schema.own(raw.testRepos, filter)) throw new Error('Unknown test repository key');
  const entries = Object.entries(raw.testRepos).filter(([key]) => !filter || key === filter).map(([key, value]) => {
    const url = new URL(value);
    if (url.protocol !== 'https:' || url.username || url.password || url.search || url.hash || url.hostname === 'github.com' || !/^\/[A-Za-z0-9_.-]+\/[A-Za-z0-9_.-]+(?:\.git)?$/.test(url.pathname)) throw new Error('Sources must be Enterprise HTTPS repository URLs without credentials');
    return { key, source: url.href, name: path.posix.basename(url.pathname).replace(/\.git$/, '') };
  });
  if (new Set(entries.map(e => e.name)).size !== entries.length) throw new Error('Source repository names collide at destination');
  return entries;
}
async function main(args) {
  if (args.includes('--help') || args.includes('-h')) {
    console.log('node scripts/sync-test-repos.js [--config FILE] [--repo KEY] [--dry-run | --apply --approval FILE]\nDry-run is default. Review newly reachable history and approve exact source/destination snapshots before applying.');
    return 0;
  }
  if (process.platform === 'win32') throw new Error('This Git/SSH credential utility requires POSIX');
  const opts = options(args), raw = JSON.parse(fs.readFileSync(opts.config, 'utf8'));
  const entries = repositoryEntries(raw, opts.repo);
  const identity = publicIdentity(raw.testRepoSync?.publicIdentity);
  if (opts.apply && !identity) throw new Error('Configure testRepoSync.publicIdentity before applying');
  const host = raw.testRepoSync?.sshHost ?? 'github.com';
  if (!/^[a-z0-9][a-z0-9.-]*$/i.test(host)) throw new Error('Invalid SSH host alias');
  const publicEnv = publicEnvironment();
  const ssh = (await run('ssh', ['-G', '-l', 'git', host], { env: publicEnv })).toString();
  const hostname = ssh.match(/^hostname (.+)$/m)?.[1];
  if (!['github.com', 'ssh.github.com'].includes(hostname)) throw new Error('SSH alias must resolve to GitHub.com, not another recipient');
  const targetEnv = { ...publicEnv, GIT_CONFIG_GLOBAL: '/dev/null', GIT_CONFIG_NOSYSTEM: '1', GIT_SSH_COMMAND: `ssh -oBatchMode=yes -oConnectTimeout=15 -oHostname=${hostname}` };
  const environments = await sourceEnvironment(raw, entries.map(e => e.source));
  const approvals = opts.approval ? JSON.parse(fs.readFileSync(opts.approval, 'utf8')) : { version: 1, repositories: [] };
  if (approvals.version !== 1 || !Array.isArray(approvals.repositories)) throw new Error('Invalid approval file');
  const results = [];
  for (const entry of entries) {
    const target = `git@${host}:${OWNER}/${entry.name}.git`;
    try {
      const auth = environments.get(entry.source);
      const metadata = async () => {
        const data = JSON.parse((await run('gh', ['api', '--hostname', 'github.com', `repos/${OWNER}/${entry.name}`], { env: publicEnv })).toString());
        if (data.full_name !== `${OWNER}/${entry.name}` || !['public', 'private'].includes(data.visibility) || typeof data.default_branch !== 'string' || !data.default_branch) throw new Error('Unexpected destination metadata');
        return data;
      };
      results.push(await syncRepository({ ...entry, target, sourceGit: gitClient(auth.env, auth.configured, 'Enterprise source Git'), targetGit: gitClient(targetEnv, false, 'GitHub destination Git'), metadata, identity, apply: opts.apply, approval: approvals.repositories.find(r => r.key === entry.key) }));
    } catch (error) { results.push({ key: entry.key, source: entry.source, target, status: 'error', error: error.message }); }
  }
  const success = results.every(r => ['unchanged', opts.apply ? 'applied' : 'planned'].includes(r.status));
  console.log(JSON.stringify({ version: 1, mode: opts.apply ? 'apply' : 'dry-run', success, repositories: results }, null, 2));
  return success ? 0 : 1;
}
if (require.main === module) {
  if (process.argv[2] === '--credential-helper') {
    process.stdout.write(credentialReply(process.argv[3], fs.readFileSync(0, 'utf8'), process.env));
  } else {
    for (const signal of ['SIGTERM', 'SIGINT']) process.once(signal, () => { for (const pid of active) { try { process.kill(-pid, 'SIGKILL'); } catch {} } process.exit(130); });
    main(process.argv.slice(2)).then(code => { process.exitCode = code; }).catch(() => { console.error('Sync initialization failed; check local configuration, approved scope and noninteractive credential access. No fallback authentication was attempted.'); process.exitCode = 1; });
  }
}
module.exports = { run, publicIdentity, publicEnvironment, sourceEnvironment, credentialReply, gitClient, refs, readRefs, scanHistory, syncRepository, options, repositoryEntries, main };
