const fs = require('node:fs');
const path = require('node:path');
const https = require('node:https');
const { AbapHttp } = require('../../src/utils/abap-http');
const { AdtHttp } = require('../../src/utils/adt-http');
const version = require('../../src/utils/version-check');

const fixtureDir = path.join(__dirname, '../fixtures/tls');
const tls = {
  key: fs.readFileSync(path.join(fixtureDir, 'localhost-key.pem')),
  cert: fs.readFileSync(path.join(fixtureDir, 'localhost-cert.pem'))
};
const listen = server => new Promise(resolve => server.listen(0, resolve));
const close = server => { server.closeAllConnections(); return new Promise(resolve => server.close(resolve)); };

describe('HTTPS certificates are verified by default', () => {
  let server, received;
  beforeEach(async () => {
    received = 0;
    server = https.createServer(tls, (req, res) => {
      received++;
      res.setHeader('Content-Type', 'application/json');
      res.end(JSON.stringify({ version: version.getCliVersion() }));
    });
    await listen(server);
  });
  afterEach(async () => { await close(server); jest.restoreAllMocks(); });

  const config = extra => ({
    host: 'localhost', sapport: server.address().port, protocol: 'https',
    client: '100', user: 'fixture-user', password: 'fixture-password', ...extra
  });

  test.each([AbapHttp, AdtHttp])('%p rejects a self-signed server before sending credentials when verifiedTls is omitted', async Client => {
    const client = new Client(config());
    client._axios.defaults.proxy = false;
    await expect(client.get('/probe', { timeout: 2000 })).rejects.toThrow();
    expect(received).toBe(0);
  });

  test('verifiedTls: false allows the connection and warns', async () => {
    const stderr = jest.spyOn(process.stderr, 'write').mockImplementation(() => true);
    const client = new AbapHttp(config({ user: 'optout-user', verifiedTls: false }));
    client._axios.defaults.proxy = false;
    await expect(client.get('/probe', { timeout: 2000 })).resolves.toBeDefined();
    expect(stderr).toHaveBeenCalledWith(expect.stringMatching(/TLS certificate verification is disabled.*verifiedTls: false/));
  });

  test.each([AbapHttp, AdtHttp])('%p accepts the server when caFile trusts its certificate', async Client => {
    const client = new Client(config({ caFile: path.join(fixtureDir, 'localhost-cert.pem') }));
    client._axios.defaults.proxy = false;
    await expect(client.get('/probe', { timeout: 2000 })).resolves.toBeDefined();
  });

  test('caFile failure names the setting', () => {
    expect(() => new AbapHttp(config({ caFile: '/nonexistent/ca.pem' }))).toThrow(/Cannot read caFile/);
  });

  test('version compatibility check rejects a self-signed server by default and accepts caFile', async () => {
    const rejected = await version.checkCompatibility(config());
    expect(rejected.compatible).toBe(false);
    expect(received).toBe(0);
    const accepted = await version.checkCompatibility(config({ caFile: path.join(fixtureDir, 'localhost-cert.pem') }));
    expect(accepted.compatible).toBe(true);
  });
});
