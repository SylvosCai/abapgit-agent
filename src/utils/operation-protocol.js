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
  const description = options['--description'];
  if (description === undefined) return {};
  if (typeof description !== 'string' || !description.trim() || description.length > 200 || /[\x00-\x1f\x7f]/.test(description)) throw new Error('--description requires nonempty text of at most 200 characters without unsafe controls');
  return { description: description.trim() };
}

module.exports = { operationPath, checkOperationProtocol, operationAnnotations };
