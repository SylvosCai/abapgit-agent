'use strict';

/**
 * lint command - Run abaplint on changed ABAP files
 *
 * Detects files changed relative to a base branch (or HEAD~1),
 * creates a scoped abaplint config for just those files, and runs the check.
 *
 * Usage:
 *   abapgit-agent lint
 *   abapgit-agent lint --config .abaplint.json
 *   abapgit-agent lint --base main
 *   abapgit-agent lint --files src/foo.clas.abap,src/foo.clas.testclasses.abap
 *   abapgit-agent lint --outformat checkstyle --outfile reports/abaplint-results.xml
 */

const fs = require('fs');
const path = require('path');
const { execSync, spawnSync } = require('child_process');
const { keywordCaseSettings, checkKeywordCase, keywordIssuesXml } = require('../utils/keyword-case');

module.exports = {
  name: 'lint',
  description: 'Run abaplint on changed ABAP files',
  requiresAbapConfig: false,

  execute(args) {
    if (args.includes('--help') || args.includes('-h')) {
      console.log(`
Usage:
  abapgit-agent lint [--files <file1,...> | --base <branch>] [--config <file>]
                     [--outformat <format>] [--outfile <file>]

Description:
  Run abaplint static analysis on changed ABAP files. Requires .abaplint.json in repo root.
  By default detects files changed vs HEAD~1 (or vs --base branch).
  Supported sources: .abap, .asddls (DDLS), .asbdef (BDEF), .asddlxs (DDLX).
  SRVD and DCLS sources are not linted.

Parameters:
  --files <file1,...>   Check specific files instead of auto-detecting changed files.
  --base <branch>       Diff against this branch instead of HEAD~1 (e.g. main).
  --config <file>       abaplint config file (default: .abaplint.json).
  --outformat <format>  Output format: checkstyle (default: text).
  --outfile <file>      Write output to file instead of stdout.

Examples:
  abapgit-agent lint
  abapgit-agent lint --base main
  abapgit-agent lint --files src/zcl_foo.clas.abap
  abapgit-agent lint --outformat checkstyle --outfile reports/abaplint.xml
`);
      return;
    }

    const configPath  = argValue(args, '--config')    || '.abaplint.json';
    const baseBranch  = argValue(args, '--base');
    const filesArg    = argValue(args, '--files');
    const outformat   = argValue(args, '--outformat');
    const outfile     = argValue(args, '--outfile');

    if (args.includes('--all')) {
      throw new Error('--all is not supported; lint checks changed files. Use --files or --base.');
    }

    // ── Resolve changed files ─────────────────────────────────────────────────
    let abapFiles;
    if (filesArg) {
      abapFiles = filesArg.split(',').map(f => f.trim()).filter(f => isLintable(f) && fs.existsSync(f));
    } else {
      abapFiles = detectChangedAbapFiles(baseBranch);
    }

    if (abapFiles.length === 0) {
      console.log('No changed lintable ABAP/CDS/RAP sources found — nothing to lint.');
      return;
    }

    if (!outfile) {
      console.log(`\nLinting ${abapFiles.length} file(s):`);
      abapFiles.forEach(f => console.log(`  ${f}`));
      console.log('');
    }

    // ── Load and scope the abaplint config ────────────────────────────────────
    const cfg = loadConfig(configPath);
    const keywordSettings = keywordCaseSettings(cfg);
    delete cfg.abapgitAgent;
    if (keywordSettings.enabled) {
      cfg.rules ??= {};
      cfg.rules.keyword_case = false;
    }

    // Scope to changed files + their direct dependencies (interfaces, superclasses)
    // so abaplint can resolve cross-references without including the whole repo.
    const roots = [...new Set([cfg.global.files].flat().map(pattern => globRoot(pattern)))];
    const fileIndex = new Map(roots.flatMap(root => [...buildFileIndex(root)]));
    const depFiles = resolveDependencies(abapFiles, fileIndex);
    const allFiles = [...new Set([...abapFiles, ...depFiles])];
    cfg.global.files = allFiles.map(f => `/${f}`);
    if (abapFiles.some(f => f.toLowerCase().endsWith('.bdef.asbdef'))) {
      cfg.rules ??= {};
      cfg.rules.bdef_parser_error ??= true;
    }
    if (abapFiles.some(f => f.toLowerCase().endsWith('.ddlx.asddlxs'))) {
      cfg.rules ??= {};
      cfg.rules.cds_parser_error ??= true;
    }

    const scopedConfig = '.abaplint-local.json';
    fs.writeFileSync(scopedConfig, JSON.stringify(cfg, null, 2));

    // ── Run abaplint ──────────────────────────────────────────────────────────
    // Dep files are included in the scoped config so abaplint can resolve
    // cross-references (e.g. implement_methods needs the interface source).
    // When producing checkstyle output (CI mode), post-filter the XML to only
    // keep <file> blocks for the originally changed files — suppressing any
    // pre-existing issues in dependency files that were not part of this change.
    try {
      const tempOut = '.abaplint-raw.xml';
      const abapFilesSet = new Set(abapFiles.map(f => path.resolve(f)));
      try {
        const result = spawnSync(
          `npx @abaplint/cli@latest ${scopedConfig} --outformat checkstyle --outfile ${tempOut}`,
          { stdio: 'pipe', shell: true }
        );
        if (result.error || result.signal || ![0, 1].includes(result.status)
            || !fs.existsSync(tempOut)) {
          console.error(`abaplint failed to produce a usable report: ${result.error?.message || result.stderr?.toString().trim() || result.stdout?.toString().trim() || `exit ${result.status}`}`);
          process.exitCode = 1;
          return;
        }
        const raw = fs.readFileSync(tempOut, 'utf8');
        if (!/<checkstyle\b[^>]*(?:\/>|>[\s\S]*<\/checkstyle>)/.test(raw)) {
          console.error('abaplint failed to produce a usable report: invalid Checkstyle document');
          process.exitCode = 1;
          return;
        }
        let filtered = filterCheckstyleToFiles(raw, abapFilesSet);
        if (keywordSettings.enabled) {
          try {
            const issues = checkKeywordCase(abapFiles, cfg, keywordSettings);
            filtered = filtered.replace('</checkstyle>', `${keywordIssuesXml(issues)}\n</checkstyle>`);
          } catch (error) {
            console.error(`Embedded keyword check failed: ${error.message}`);
            process.exitCode = 1;
            return;
          }
        }
        if (outformat === 'checkstyle') {
          if (outfile) {
            fs.writeFileSync(outfile, filtered);
          } else {
            process.stdout.write(filtered);
          }
        } else {
          // Interactive: print issues as human-readable text, scoped to changed files only.
          printCheckstyleAsText(filtered);
        }
        const errors = filtered.match(/<error\b[^>]*>/g) || [];
        if (errors.some(error => !/\bseverity="(?:warning|info)"/i.test(error))) process.exitCode = 1;
      } finally {
        if (fs.existsSync(tempOut)) fs.unlinkSync(tempOut);
      }
    } finally {
      fs.unlinkSync(scopedConfig);
    }
  }
};

// ── Helpers ───────────────────────────────────────────────────────────────────

function loadConfig(configPath) {
  if (!fs.existsSync(configPath)) {
    console.error(`Error: abaplint config not found: ${configPath}`);
    console.error('Run from the project root, or pass --config <path>.');
    process.exit(1);
  }
  const config = JSON.parse(fs.readFileSync(configPath, 'utf8'));
  keywordCaseSettings(config);
  return config;
}

function globRoot(pattern) {
  const relative = pattern.replace(/^\//, '');
  const prefix = relative.split(/[*?{[(]/)[0];
  return prefix.slice(0, prefix.lastIndexOf('/')) || '.';
}

function argValue(args, flag) {
  const idx = args.indexOf(flag);
  return idx !== -1 && idx + 1 < args.length ? args[idx + 1] : null;
}

/**
 * Detect changed lintable ABAP/CDS/RAP sources using git diff.
 * - If on a PR branch (CHANGE_TARGET set, e.g. in CI): diffs against that target.
 * - If --base is given: diffs against that branch.
 * - Otherwise: diffs HEAD~1..HEAD (last commit).
 */
function detectChangedAbapFiles(baseBranch) {
  const base = baseBranch
    || (process.env.CHANGE_TARGET ? `origin/${process.env.CHANGE_TARGET}` : null);

  let diffCmd;
  if (base) {
    diffCmd = `git diff --name-only ${base}...HEAD -- '*.abap' '*.asddls' '*.asbdef' '*.asddlxs'`;
  } else {
    // Fall back to uncommitted changes first, then last commit
    const uncommitted = runGit(`git diff --name-only HEAD -- '*.abap' '*.asddls' '*.asbdef' '*.asddlxs'`).filter(Boolean);
    if (uncommitted.length > 0) return filterAbapFiles(uncommitted);
    diffCmd = `git diff --name-only HEAD~1 HEAD -- '*.abap' '*.asddls' '*.asbdef' '*.asddlxs'`;
  }

  return filterAbapFiles(runGit(diffCmd));
}

function runGit(cmd) {
  try {
    return execSync(cmd, { encoding: 'utf8' }).trim().split('\n').filter(Boolean);
  } catch {
    return [];
  }
}

/**
 * Build a map of basename → full path for lintable sources and .xml files
 * found recursively under abapDir. Used for dependency resolution so
 * that projects with nested folder structures (e.g. src/module/pkg/foo.clas.abap)
 * are handled correctly — not just flat abap/ layouts.
 */
function buildFileIndex(abapDir) {
  const index = new Map(); // basename (lowercase) → full path
  function walk(dir) {
    let entries;
    try { entries = fs.readdirSync(dir, { withFileTypes: true }); } catch { return; }
    for (const entry of entries) {
      const full = path.join(dir, entry.name);
      if (entry.isDirectory()) {
        walk(full);
      } else if (isLintable(entry.name) || entry.name.toLowerCase().endsWith('.xml')) {
        index.set(entry.name.toLowerCase(), full);
      }
    }
  }
  walk(abapDir);
  return index;
}

/**
 * Resolve direct dependencies of the given ABAP files by scanning their source
 * for interface/superclass/type references and mapping them to local files.
 *
 * Handles:
 *   INTERFACES <name>.              → <name>.intf.abap + <name>.intf.xml
 *   INHERITING FROM <name>          → <name>.clas.abap + <name>.clas.xml
 *   TYPE REF TO <name>              → <name>.intf.abap or <name>.clas.abap (whichever exists)
 *
 * Uses a filename index built from a recursive walk of abapDir so that
 * deeply nested project structures are handled correctly.
 * XML companion files are always included alongside their .abap counterpart
 * so xml_consistency checks can run.
 */
function resolveDependencies(abapFiles, fileIndex) {
  const deps    = new Set();
  const visited = new Set(abapFiles); // don't re-scan changed files as deps

  // Patterns to extract referenced object names from ABAP source
  const patterns = [
    /^\s*INTERFACES:?\s+(\w+)\s*\./gim,
    /INHERITING\s+FROM\s+(\w+)/gim,
    /TYPE\s+REF\s+TO\s+(\w+)/gim,
  ];

  // BFS queue — seed with the changed files, then expand transitively
  const queue = [...abapFiles];

  while (queue.length > 0) {
    const file = queue.shift();

    let source;
    try { source = fs.readFileSync(file, 'utf8'); } catch { continue; }

    for (const pattern of patterns) {
      pattern.lastIndex = 0;
      let match;
      while ((match = pattern.exec(source)) !== null) {
        const name = match[1].toLowerCase();
        for (const suffix of [`${name}.intf`, `${name}.clas`]) {
          const abapFile = fileIndex.get(`${suffix}.abap`);
          const xmlFile  = fileIndex.get(`${suffix}.xml`);
          if (abapFile) {
            deps.add(abapFile);
            if (xmlFile) deps.add(xmlFile);
            // Recurse into this dep if not yet visited
            if (!visited.has(abapFile)) {
              visited.add(abapFile);
              queue.push(abapFile);
            }
            // For interfaces, also include the canonical concrete implementation
            // (zif_foo → zcl_foo) so rules like unused_variables can fully type-check.
            if (suffix.endsWith('.intf')) {
              const implName  = name.replace(/^zif_/, 'zcl_');
              const implFile  = fileIndex.get(`${implName}.clas.abap`);
              const implXml   = fileIndex.get(`${implName}.clas.xml`);
              if (implFile) {
                deps.add(implFile);
                if (implXml) deps.add(implXml);
                if (!visited.has(implFile)) {
                  visited.add(implFile);
                  queue.push(implFile);
                }
              }
            }
            break; // intf matched — don't also try clas
          }
        }
      }
    }

    // Always include the XML companion of each scanned file
    const xmlBasename = path.basename(file).replace(/\.(abap|asddls|asbdef|asddlxs)$/i, '.xml').toLowerCase();
    const xmlCompanion = fileIndex.get(xmlBasename);
    if (xmlCompanion) deps.add(xmlCompanion);
  }

  return [...deps];
}

/**
 * Filter a checkstyle XML string to only include <file> blocks whose name
 * attribute resolves to one of the files in the given Set of absolute paths.
 * The outer <checkstyle> wrapper is preserved; the version attribute is kept.
 */
function filterCheckstyleToFiles(xml, abapFilesSet) {
  // Extract the opening <checkstyle ...> tag (preserves version= attribute).
  const headerMatch = xml.match(/^[\s\S]*?(<checkstyle[^>]*>)/);
  const header = headerMatch ? headerMatch[1] : '<checkstyle version="8.0">';

  // Match each <file name="...">...</file> block (including self-closing).
  const fileBlockRe = /<file\s+name="([^"]*)"[\s\S]*?<\/file>|<file\s+name="([^"]*)"\s*\/>/g;
  const kept = [];
  let match;
  while ((match = fileBlockRe.exec(xml)) !== null) {
    const filePath = match[1] || match[2];
    if (abapFilesSet.has(path.resolve(filePath))) {
      kept.push(match[0]);
    }
  }

  return `<?xml version="1.0" encoding="UTF-8"?>\n${header}\n${kept.join('\n')}${kept.length ? '\n' : ''}</checkstyle>\n`;
}

/**
 * Print checkstyle XML as human-readable text, mirroring abaplint's default output format:
 *   path/to/file.clas.abap:line - severity - message (rule)
 */
function printCheckstyleAsText(xml) {
  const fileRe  = /<file\s+name="([^"]*)"([\s\S]*?)<\/file>/g;
  const errorRe = /<error\s+[^>]*line="(\d+)"[^>]*severity="([^"]*)"[^>]*message="([^"]*)"[^>]*source="([^"]*)"/g;
  let fileMatch;
  let issueCount = 0;
  while ((fileMatch = fileRe.exec(xml)) !== null) {
    const filePath = fileMatch[1];
    const block    = fileMatch[2];
    errorRe.lastIndex = 0;
    let errMatch;
    while ((errMatch = errorRe.exec(block)) !== null) {
      const [, line, severity, message, source] = errMatch;
      const rule = source.split('.').pop();
      const text = message.replace(/&amp;/g, '&').replace(/&quot;/g, '"').replace(/&lt;/g, '<').replace(/&gt;/g, '>').replace(/&#39;/g, "'");
      console.log(`${filePath}:${line} - ${severity} - ${text} (${rule})`);
      issueCount++;
    }
  }
  if (issueCount === 0) {
    console.log('No issues found.');
  }
}

/**
 * Returns true if the file is a type abaplint can analyse.
 * - .abap — all ABAP source files (CLAS, INTF, PROG, FUGR, ENHO, etc.)
 * - .asddls — CDS view / view entity sources (DDLS)
 * - .bdef.asbdef / .ddlx.asddlxs — RAP behavior / metadata extension sources
 * SRVD and DCLS have no supported source parser.
 */
function isLintable(f) {
  const lower = f.toLowerCase();
  return lower.endsWith('.abap') || lower.endsWith('.asddls')
    || lower.endsWith('.bdef.asbdef') || lower.endsWith('.ddlx.asddlxs');
}

/**
 * Keep only lintable sources (.abap, DDLS, BDEF, DDLX)
 * that still exist on disk. Deleted files appear in git diff output but must not
 * be passed to abaplint.
 */
function filterAbapFiles(files) {
  return files.filter(f => isLintable(f) && fs.existsSync(f));
}
