'use strict';

/**
 * Shared HTTPS agent for SAP connections.
 *
 * Certificates are verified by default. Only an explicit `verifiedTls: false`
 * disables verification, and that prints a warning because SAP credentials
 * travel on these connections. `caFile` adds a private/enterprise CA bundle.
 */
const fs = require('node:fs');
const https = require('node:https');

const warned = new Set();

function warnOnce(key, message) {
  if (warned.has(key)) return;
  warned.add(key);
  process.stderr.write(message);
}

function createHttpsAgent(config) {
  const verify = config.verifiedTls !== false;
  const host = `${config.host}:${config.sapport ?? 443}`;
  if (!verify) {
    warnOnce(`insecure-tls:${config.user}@${host}`, `⚠️  TLS certificate verification is disabled for https://${host} (verifiedTls: false). SAP credentials can be intercepted.\n`);
  }
  const options = { rejectUnauthorized: verify, keepAlive: true };
  if (config.caFile) {
    try {
      options.ca = fs.readFileSync(config.caFile);
    } catch (error) {
      throw new Error(`Cannot read caFile "${config.caFile}": ${error.message}`);
    }
  }
  return new https.Agent(options);
}

function warnPlainHttp(config) {
  if (config.protocol !== 'http') return;
  const host = `${config.host}:${config.sapport ?? 443}`;
  warnOnce(`plain-http:${config.user}@${host}`, `⚠️  Using unencrypted HTTP for ${host}. SAP credentials are sent in cleartext.\n`);
}

module.exports = { createHttpsAgent, warnPlainHttp };
