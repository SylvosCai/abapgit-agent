/**
 * Configuration loader
 * Loads config from .abapGitAgent or environment variables
 */

const fs = require('fs');
const path = require('path');
const { isRapObjectFile, parseObjectFromFile } = require('./utils/validators');

let config = null;

function loadConfig() {
  if (config) return config;

  // First check current working directory (repo root) - for system-level integration
  const repoConfigPath = path.join(process.cwd(), '.abapGitAgent');
  if (fs.existsSync(repoConfigPath)) {
    config = JSON.parse(fs.readFileSync(repoConfigPath, 'utf8'));
    return config;
  }

  // Fallback to package directory (for legacy/compatibility)
  const configPath = process.env.CONFIG_PATH || path.join(__dirname, '..', '.abapGitAgent');

  if (fs.existsSync(configPath)) {
    config = JSON.parse(fs.readFileSync(configPath, 'utf8'));
  } else {
    // Load from environment variables only when no config file exists
    config = {
      host: process.env.ABAP_HOST,
      sapport: parseInt(process.env.ABAP_PORT, 10) || 443,
      client: process.env.ABAP_CLIENT || '100',
      user: process.env.ABAP_USER,
      password: process.env.ABAP_PASSWORD,
      language: process.env.ABAP_LANGUAGE || 'EN',
      gitUsername: process.env.GIT_USERNAME,
      gitPassword: process.env.GIT_PASSWORD,
      transport: process.env.ABAP_TRANSPORT,
      protocol: process.env.ABAP_PROTOCOL || 'https'
    };
  }

  return config;
}

function getAbapConfig() {
  const cfg = loadConfig();
  return {
    host: cfg.host,
    sapport: cfg.sapport || 443,
    client: cfg.client,
    user: cfg.user,
    password: cfg.password,
    language: cfg.language || 'EN',
    gitUsername: cfg.gitUsername || process.env.GIT_USERNAME,
    gitPassword: cfg.gitPassword || process.env.GIT_PASSWORD,
    protocol: cfg.protocol || process.env.ABAP_PROTOCOL || 'https'
  };
}

function getAgentConfig() {
  const cfg = loadConfig();
  return cfg.agent;
}

function getTransport() {
  const cfg = loadConfig();
  return cfg.transport;
}

/**
 * Check if ABAP integration is configured for this repo
 * @returns {boolean} True for a repository/explicit config or effective environment credentials
 */
function isAbapIntegrationEnabled() {
  const repoConfigPath = path.join(process.cwd(), '.abapGitAgent');
  if (fs.existsSync(repoConfigPath)) return true;
  const configPath = process.env.CONFIG_PATH || path.join(__dirname, '..', '.abapGitAgent');
  // Do not activate an implicit package-directory binding from an unrelated cwd.
  if (fs.existsSync(configPath)) return Boolean(process.env.CONFIG_PATH);
  return Boolean(process.env.ABAP_HOST && process.env.ABAP_USER && process.env.ABAP_PASSWORD);
}

/**
 * Get workflow configuration
 * @returns {Object} Workflow config with mode ('branch' or 'trunk') and optional defaultBranch
 */
function getWorkflowConfig() {
  const cfg = loadConfig();

  // Default to trunk mode if not specified (backward compatible)
  return {
    mode: cfg.workflow?.mode || 'trunk',
    defaultBranch: cfg.workflow?.defaultBranch || null  // null means auto-detect
  };
}

/**
 * Load project-level configuration (.abapgit-agent.json)
 * This file is checked into version control and contains project settings
 * @returns {Object|null} Project config or null if not found
 */
function loadProjectConfig() {
  const projectConfigPath = path.join(process.cwd(), '.abapgit-agent.json');

  if (fs.existsSync(projectConfigPath)) {
    try {
      return JSON.parse(fs.readFileSync(projectConfigPath, 'utf8'));
    } catch (error) {
      console.warn(`⚠️  Warning: Failed to parse .abapgit-agent.json: ${error.message}`);
      return null;
    }
  }

  return null;
}

/**
 * Get safeguard configuration from project-level config
 * Project-level safeguards CANNOT be overridden by user config
 * @returns {Object} Safeguards config with requireFilesForPull, disablePull, and reason
 */
function getSafeguards() {
  const projectConfig = loadProjectConfig();

  if (projectConfig?.safeguards) {
    // importAllowedUsers: accept string (single) or array; normalize to uppercase array
    const rawAllowed = projectConfig.safeguards.importAllowedUsers;
    let importAllowedUsers = null;
    if (rawAllowed) {
      const arr = Array.isArray(rawAllowed) ? rawAllowed : [rawAllowed];
      importAllowedUsers = arr.map(u => String(u).toUpperCase());
    }

    return {
      requireFilesForPull: projectConfig.safeguards.requireFilesForPull === true,
      disablePull: projectConfig.safeguards.disablePull === true,
      disableRun: projectConfig.safeguards.disableRun === true,
      disableImport: projectConfig.safeguards.disableImport === true,
      requireImportMessage: projectConfig.safeguards.requireImportMessage === true,
      importAllowedUsers,
      disableProbeClasses: projectConfig.safeguards.disableProbeClasses === true,
      reason: projectConfig.safeguards.reason || null
    };
  }

  // Default: no safeguards (backward compatible)
  return {
    requireFilesForPull: false,
    disablePull: false,
    disableRun: false,
    disableImport: false,
    requireImportMessage: false,
    importAllowedUsers: null,
    disableProbeClasses: false,
    reason: null
  };
}

/**
 * Get project information from project-level config
 * @returns {Object|null} Project info (name, description) or null
 */
function getProjectInfo() {
  const projectConfig = loadProjectConfig();
  return projectConfig?.project || null;
}

/**
 * Get conflict detection configuration from project-level config
 * Precedence: CLI flag > project config > default ('abort')
 * @returns {Object} Conflict detection config with mode and reason
 */
function getConflictSettings() {
  const projectConfig = loadProjectConfig();

  if (projectConfig?.conflictDetection) {
    const validModes = ['ignore', 'abort'];
    const mode = projectConfig.conflictDetection.mode;
    if (mode && !validModes.includes(mode)) {
      console.warn(`⚠️  Warning: Invalid conflictDetection.mode '${mode}' in .abapgit-agent.json. Must be one of: ${validModes.join(', ')}. Falling back to 'abort'.`);
      return { mode: 'abort', reason: null };
    }
    return {
      mode: mode || 'abort',
      reason: projectConfig.conflictDetection.reason || null
    };
  }

  // Default: abort (conflict detection on by default)
  return { mode: 'abort', reason: null };
}

/**
 * Get transport hook configuration from project-level config
 * @returns {{ hook: string|null, description: string|null }}
 */
function getTransportHookConfig() {
  const projectConfig = loadProjectConfig();
  if (projectConfig?.transports?.hook) {
    return {
      hook: projectConfig.transports.hook.path || null,
      description: projectConfig.transports.hook.description || null
    };
  }
  return { hook: null, description: null };
}

/**
 * Get transport operation settings from project-level config
 * @returns {{ allowCreate: boolean, allowRelease: boolean, reason: string|null }}
 */
function getTransportSettings() {
  const projectConfig = loadProjectConfig();
  if (projectConfig?.transports) {
    return {
      allowCreate:  projectConfig.transports.allowCreate  !== false,
      allowRelease: projectConfig.transports.allowRelease !== false,
      reason:       projectConfig.transports.reason || null
    };
  }
  return { allowCreate: true, allowRelease: true, reason: null };
}

/**
 * Get scratch workspace configuration from personal config (.abapGitAgent)
 * Used by AI to create probe/throwaway ABAP classes outside the current project
 * @returns {{ path: string, classPrefix: string, programPrefix: string }|null}
 */
function getScratchWorkspace(cfg = loadConfig()) {
  if (!cfg.scratchWorkspace) return null;
  const user = (cfg.user || 'PROBE').toUpperCase();
  return {
    path: cfg.scratchWorkspace.path || null,
    classPrefix: cfg.scratchWorkspace.classPrefix || `ZCL_${user}_`,
    programPrefix: cfg.scratchWorkspace.programPrefix || `Z${user}_`
  };
}

/**
 * Get coverage policy from project-level config (.abapgit-agent.json)
 * @returns {{ threshold: number, mode: string, excludes: string[] }}
 */
function getCoverageConfig() {
  const projectConfig = loadProjectConfig();
  const coverage = projectConfig?.coverage || {};
  return {
    threshold: coverage.threshold || 0,
    mode:      coverage.mode      || 'fail',
    excludes:  Array.isArray(coverage.excludes) ? coverage.excludes : []
  };
}

function validateLockWaitTimeout(value) {
  if (!Number.isInteger(value) || value < 1 || value > 3600) {
    throw new Error('Lock wait timeout must be an integer from 1 to 3600 seconds');
  }
  return value;
}

function getLockWaitTimeout(override) {
  if (override !== undefined) return validateLockWaitTimeout(override);
  const configured = loadProjectConfig()?.locking?.waitTimeoutSeconds;
  return validateLockWaitTimeout(configured === undefined ? 300 : configured);
}

/**
 * Get HTTP timeout (in milliseconds) for a given command from project config.
 *
 * `.abapgit-agent.json`:
 *   {
 *     "timeouts": {
 *       "default": 120,        // seconds; applies to all commands not listed below
 *       "pull": 600,           // per-command override
 *       "import": 900
 *     }
 *   }
 *
 * Values are in **seconds**. Returns the resolved timeout in **milliseconds**
 * (because that's what axios expects). When neither a per-command nor a
 * `default` is set, returns 120000 (120s) — same as the previous hard-coded value.
 *
 * @param {string} commandName  e.g. 'pull', 'import', 'unit'
 * @returns {number} timeout in milliseconds
 */
function getTimeoutMs(commandName) {
  const projectConfig = loadProjectConfig();
  const timeouts = projectConfig?.timeouts || {};
  const seconds = timeouts[commandName] ?? timeouts.default ?? 120;
  if (typeof seconds !== 'number' || seconds <= 0) return 120000;
  return Math.floor(seconds * 1000);
}

/**
 * Get inspect settings from project-level config (.abapgit-agent.json)
 *
 * @returns {{
 *   variant:  string|null,
 *   exclude:  string[],
 *   suppress: object[],
 *   warnings: 'info'|'failure'   // how warnings are emitted in JUnit XML.
 *                                // 'info' (default) — warnings become <system-out>
 *                                //   on a passed <testcase>; build stays green.
 *                                // 'failure' — warnings become <failure type="Warning">;
 *                                //   build is marked UNSTABLE (legacy behaviour).
 * }}
 */
function getInspectConfig() {
  const projectConfig = loadProjectConfig();
  const rawWarnings = projectConfig?.inspect?.warnings;
  const warnings = (rawWarnings === 'failure') ? 'failure' : 'info';
  return {
    variant: projectConfig?.inspect?.variant || null,
    exclude: projectConfig?.inspect?.exclude || [],
    suppress: projectConfig?.inspect?.suppress || [],
    warnings,
  };
}

/**
 * Get exclude patterns from project-level config (.abapgit-agent.json)
 *
 * Patterns use minimatch glob syntax. Two pattern styles are supported:
 *  - Without `/`  → matched against the file basename only (e.g. "zcl_*_test.clas.*").
 *  - With `/`     → matched against the full relative path (e.g. "src/aud_legacy/**").
 *                   Use `**` for cross-segment matches.
 *
 * @returns {string[]} Array of lowercase glob patterns, or empty array
 */
function getExcludePatterns() {
  const projectConfig = loadProjectConfig();
  const patterns = projectConfig?.exclude?.patterns;
  if (!Array.isArray(patterns) || patterns.length === 0) return [];
  return patterns.map(p => String(p).toLowerCase());
}

/**
 * Check if a file path matches any of the exclude patterns.
 *
 * Two pattern styles are supported, distinguished by whether the pattern
 * contains a forward slash:
 *
 *   "cl_legacy_*.clas.*"             — basename match. The directory part of
 *                                       `filePath` is stripped before matching.
 *                                       (Original behaviour, backwards compatible.)
 *
 *   "src/aud_legacy/**"              — path match. The full normalised relative
 *   "src/aud_legacy/**\/*.clas.*"     path is matched against the pattern.
 *                                       Use `**` to match any number of path
 *                                       segments (standard minimatch semantics).
 *
 * Matching is always case-insensitive.
 *
 * @param {string}   filePath   The relative file path (e.g. from `git ls-files`).
 * @param {string[]} patterns   Already-lowercased patterns from getExcludePatterns().
 * @returns {boolean}
 */
function isExcluded(filePath, patterns) {
  if (!patterns || patterns.length === 0) return false;
  const { minimatch } = require('minimatch');
  const lowerPath = String(filePath).toLowerCase();
  const baseName  = lowerPath.split('/').pop();
  return patterns.some(p => {
    const isPathPattern = p.includes('/');
    const target = isPathPattern ? lowerPath : baseName;
    // matchBase=false (default) — `**` is needed for cross-segment matches.
    return minimatch(target, p);
  });
}

const SUPPORTED_ABAP_TYPES = new Set([
  'clas','intf','prog','fugr','tabl','dtel','ttyp','doma',
  'ddls','dcls','bdef','srvd','ddlx','msag','stru','enho','suso','pinf'
]);

function getUnsupportedTypesFlag() {
  const projectConfig = loadProjectConfig();
  return projectConfig?.exclude?.unsupportedTypes === true;
}

const ABAP_FILE_EXTENSIONS = new Set(['xml','abap','asddls','asdcls','asbdef','srvdsrv','assrvd','asddlxs','baseinfo']);

function isUnsupportedType(filePath) {
  if (isRapObjectFile(filePath)) return !parseObjectFromFile(filePath);
  const base = filePath.split('/').pop().toLowerCase();
  const parts = base.split('.');
  if (parts.length < 3) return false;
  if (parts[0].length === 0) return false;  // .abapgit.xml, .gitignore etc.
  const fileExt = parts[parts.length - 1];
  if (!ABAP_FILE_EXTENSIONS.has(fileExt)) return false;  // not an ABAP source file
  const typeExt = parts[1];
  if (!/^[a-z0-9]+$/.test(typeExt)) return false;
  if (typeExt === 'devc') return false;
  return !SUPPORTED_ABAP_TYPES.has(typeExt);
}

module.exports = {
  loadConfig,
  getAbapConfig,
  getAgentConfig,
  getTransport,
  isAbapIntegrationEnabled,
  getWorkflowConfig,
  getSafeguards,
  getProjectInfo,
  getConflictSettings,
  loadProjectConfig,
  getTransportHookConfig,
  getTransportSettings,
  getScratchWorkspace,
  getCoverageConfig,
  getTimeoutMs,
  getLockWaitTimeout,
  validateLockWaitTimeout,
  getInspectConfig,
  getExcludePatterns,
  isExcluded,
  getUnsupportedTypesFlag,
  isUnsupportedType
};
