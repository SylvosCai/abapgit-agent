'use strict';

const fs = require('fs');
const path = require('path');

function keywordCaseSettings(config) {
  const section = config.abapgitAgent;
  if (section === undefined) return { enabled: false, ignoreGlobalDefinitions: true };
  if (!section || typeof section !== 'object' || Array.isArray(section)
      || Object.keys(section).some(key => key !== 'keywordCase')) {
    throw new Error('Invalid abapgitAgent configuration: only keywordCase is supported');
  }
  const settings = section.keywordCase === undefined ? {} : section.keywordCase;
  if (!settings || typeof settings !== 'object' || Array.isArray(settings)
      || Object.keys(settings).some(key => !['enabled', 'ignoreGlobalDefinitions'].includes(key))
      || Object.values(settings).some(value => typeof value !== 'boolean')) {
    throw new Error('Invalid abapgitAgent.keywordCase: enabled and ignoreGlobalDefinitions must be booleans');
  }
  return { enabled: false, ignoreGlobalDefinitions: true, ...settings };
}

function excludedFile(filename, config, rule) {
  const matches = pattern => new RegExp(pattern, 'i').test(path.resolve(filename));
  if ((config.global?.exclude || []).some(matches)) return true;
  return (config.global?.noIssues || []).some(entry => {
    const pattern = typeof entry === 'string' ? entry : entry.regex;
    return matches(pattern)
      && (typeof entry === 'string' || !entry.rules.includes(rule));
  });
}

function checkKeywordCase(files, config, settings) {
  if (Number(process.versions.node.split('.')[0]) < 22) {
    throw new Error('Embedded keyword checking requires Node.js 22 or newer');
  }
  let core;
  try { core = require('@abaplint/core'); } catch (error) {
    throw new Error('Embedded keyword parser unavailable; reinstall abapgit-agent without --omit=optional', { cause: error });
  }
  const rule = 'abapgit-agent.keyword_case';
  const selected = files.filter(file => file.toLowerCase().endsWith('.abap') && !excludedFile(file, config, rule));
  if (!selected.length) return [];
  const registry = new core.Registry(new core.Config(JSON.stringify({ ...config, rules: { parser_error: true } })));
  selected.forEach(file => registry.addFile(new core.MemoryFile(file, fs.readFileSync(file, 'utf8'))));
  registry.parse();
  const parser = core.ArtifactsRules.getRules().find(candidate => candidate.getMetadata().key === 'parser_error').initialize(registry);
  const issues = [];
  const parsedFiles = new Set();
  for (const object of registry.getObjects()) {
    for (const issue of parser.run(object)) {
      issues.push({ file: issue.getFilename(), line: issue.getStart().getRow(), column: issue.getStart().getCol(),
        message: issue.getMessage(), source: 'abapgit-agent.keyword_case_parser' });
    }
    if (!(object instanceof core.ABAPObject)) continue;
    for (const file of object.getABAPFiles()) {
      parsedFiles.add(file.getFilename());
      let definitionEnd;
      let globalImplementation = false;
      for (const statement of file.getStatements()) {
        const type = statement.get();
        const global = statement.findFirstExpression(core.Expressions.ClassGlobal);
        if (settings.ignoreGlobalDefinitions) {
          if (global && (type instanceof core.Statements.ClassDefinition || type instanceof core.Statements.Interface)) {
            definitionEnd = type instanceof core.Statements.Interface ? core.Statements.EndInterface : core.Statements.EndClass;
          }
          if (definitionEnd) {
            if (type instanceof definitionEnd) definitionEnd = undefined;
            continue;
          }
          if (object.getType() === 'CLAS' && type instanceof core.Statements.ClassImplementation
              && statement.getTokens()[1]?.getStr().toLowerCase() === object.getName().toLowerCase()) {
            globalImplementation = true;
            continue;
          }
          if (globalImplementation && type instanceof core.Statements.EndClass) {
            globalImplementation = false;
            continue;
          }
        }
        if (type instanceof core.Unknown || type instanceof core.Comment || type instanceof core.NativeSQL
            || type instanceof core.MacroContent || type instanceof core.MacroCall) continue;
        for (const node of statement.getTokenNodes()) {
          const token = node.get();
          if (node instanceof core.Nodes.TokenNodeRegex || !(token instanceof core.Tokens.Identifier)
              || token.getStart() instanceof core.VirtualPosition) continue;
          const text = token.getStr();
          if (text !== text.toUpperCase()) {
            issues.push({ file: file.getFilename(), line: token.getStart().getRow(), column: token.getStart().getCol(),
              message: `Keyword should be upper case: "${text}"`, source: rule });
          }
        }
      }
    }
  }
  for (const file of selected) {
    if (!parsedFiles.has(file)) throw new Error(`Unsupported source filename for embedded keyword parser: ${file}`);
  }
  // Chained statements can repeat the same physical keyword in parsed nodes.
  const seen = new Set();
  return issues.filter(issue => {
    const key = JSON.stringify([issue.file, issue.line, issue.column, issue.source]);
    if (seen.has(key)) return false;
    seen.add(key);
    return true;
  });
}

function keywordIssuesXml(issues) {
  const escape = value => String(value).replace(/&/g, '&amp;').replace(/"/g, '&quot;')
    .replace(/</g, '&lt;').replace(/>/g, '&gt;').replace(/'/g, '&apos;');
  return issues.map(issue => `<file name="${escape(issue.file)}"><error line="${issue.line}" column="${issue.column}" severity="error" message="${escape(issue.message)}" source="${issue.source}"/></file>`).join('\n');
}

module.exports = { keywordCaseSettings, checkKeywordCase, keywordIssuesXml };
