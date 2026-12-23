'use strict';

const operationPath = '/sap/bc/z_abapgit_agent/operation';
const actions = ['list', 'show', 'recover', 'housekeeping'];

// Check before any POST: an older customize backend may ignore action and write immediately.
async function checkOperationProtocol(http, command, operation, requiredAction, requiredFeature) {
  const capabilities = await http.get(operationPath);
  if (capabilities?.success !== true || capabilities.protocol_version !== 2 ||
      !Array.isArray(capabilities.actions) || !actions.every(action => capabilities.actions.includes(action)) ||
      (requiredAction && !capabilities.actions.includes(requiredAction)) ||
      (requiredFeature && (!Array.isArray(capabilities.features) || !capabilities.features.includes(requiredFeature))) ||
      !Array.isArray(capabilities.supported_commands) || capabilities.supported_commands.some(entry =>
        !entry || typeof entry.command !== 'string' || !Array.isArray(entry.operations) ||
        entry.operations.some(value => typeof value !== 'string')) ||
      (command && !capabilities.supported_commands.some(entry => entry.command === command && entry.operations.includes(operation)))) {
    const error = new Error('Backend does not support the required recoverable operation protocol; no request was submitted');
    error.code = 'UNSUPPORTED_OPERATION';
    throw error;
  }
}

function operationAnnotations(options) {
  const result = {};
  for (const [flag, limit, controls] of [['--description', 200, /[\x00-\x1f\x7f]/], ['--notes', 2000, /[\x00-\x08\x0b\x0c\x0e-\x1f\x7f]/]]) {
    const value = options[flag];
    if (value === undefined) continue;
    if (typeof value !== 'string' || !value.trim() || value.length > limit || controls.test(value)) throw new Error(`${flag} requires nonempty text of at most ${limit} characters without unsafe controls`);
    result[flag.slice(2)] = flag === '--description' ? value.trim() : value;
  }
  return result;
}

module.exports = { operationPath, checkOperationProtocol, operationAnnotations };
