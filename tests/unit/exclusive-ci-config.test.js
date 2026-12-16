const fs = require('fs');
const path = require('path');

test('the agent pipeline delegates exclusive deployment and the complete test hook to the library', () => {
  const pipeline = fs.readFileSync(path.join(__dirname, '../../Jenkinsfile'), 'utf8');
  expect(pipeline).toMatch(/abapResource\s*:\s*'abapgit-agent-ci-fixtures'/);
  expect(pipeline).toContain('afterTests');
  expect(pipeline).toContain('npm run test:all');
  // A caller-owned lock would serialize preparation, or deadlock the library lock.
  expect(pipeline).not.toMatch(/\block\s*\(/);
  expect(pipeline).not.toMatch(/\bskipIfLocked\b/);
});
