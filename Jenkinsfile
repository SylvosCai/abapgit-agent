@Library('abapgit-agent-jenkins-lib') _

// All connection parameters are stored in Jenkins Managed Files (JSON).
// See: Jenkins → abapgit-agent → Config Files → abapgit-agent-config

def agentUrl = scm?.userRemoteConfigs?.getAt(0)?.url ?: ''

// Load config — extract only primitive strings to avoid CPS LazyMap serialization issues
def cfgCredentialsId = ''
def cfgGitCredentialsId = ''
def cfgAbapHost = ''
def cfgAbapPort = '443'
def cfgAbapClient = '100'
def cfgAbapLanguage = 'EN'
def cfgTestGitCredentials = ''
def cfgGitHost = ''
def cfgVerifiedTls = true
def cfgCaCredentialsId = ''
def cfgFileId = 'd136001f-8e70-44a5-b0a3-b9c9711ad4c4'

node {
    configFileProvider([configFile(fileId: cfgFileId, variable: 'CONFIG_FILE')]) {
        def cfg = readJSON file: CONFIG_FILE
        cfgCredentialsId = cfg.credentialsId ?: ''
        cfgGitCredentialsId = cfg.gitCredentialsId ?: ''
        cfgAbapHost = cfg.abapHost ?: ''
        cfgAbapPort = cfg.abapPort ?: '443'
        cfgAbapClient = cfg.abapClient ?: '100'
        cfgAbapLanguage = cfg.abapLanguage ?: 'EN'
        cfgTestGitCredentials = cfg.testGitCredentials ?: ''
        cfgGitHost = cfg.gitHost ?: ''
        cfgVerifiedTls = cfg.containsKey('verifiedTls') ? cfg.verifiedTls : true
        cfgCaCredentialsId = cfg.caCredentialsId ?: ''
    }
}

abapPipeline(
    credentialsId   : cfgCredentialsId,
    gitCredentialsId: cfgGitCredentialsId,
    abapHost        : cfgAbapHost,
    abapPort        : cfgAbapPort,
    abapClient      : cfgAbapClient,
    abapLanguage    : cfgAbapLanguage,
    verifiedTls     : cfgVerifiedTls,
    caCredentialsId : cfgCaCredentialsId,
    abaplintConfig  : '.abaplint.json',
    lintScope       : 'changed',
    timeout         : 30,
    // Shared across branches and the CI-test job; never key this by build/user.
    abapResource    : 'abapgit-agent-ci-fixtures',
    agentRepoUrl    : agentUrl,
    afterTests      : {
        // Owned reports only; earlier changed-ABAP and static reports stay separate.
        sh 'rm -rf reports/ci-tests'
        def testFailure = null
        try {
            configFileProvider([configFile(fileId: cfgFileId, variable: 'CONFIG_FILE')]) {
                def testCfg = readJSON file: CONFIG_FILE

                writeFile file: '.test-config.json', text: groovy.json.JsonOutput.toJson([
                    testRepos: testCfg.testRepos ?: [:],
                    testSo10: testCfg.testSo10 ?: [:]
                ])

                withCredentials([usernamePassword(
                    credentialsId: cfgTestGitCredentials,
                    usernameVariable: 'TEST_GIT_USR',
                    passwordVariable: 'TEST_GIT_PSW'
                )]) {
                    sh """
                        printf 'machine %s login %s password %s\\n' '${cfgGitHost}' "\$TEST_GIT_USR" "\$TEST_GIT_PSW" > "\$HOME/.netrc"
                        chmod 600 "\$HOME/.netrc"

                        npm install

                        ABAP_REF_DIR="\$HOME/abap-reference"
                        mkdir -p "\$ABAP_REF_DIR"

                        node -e "
                          var fs = require('fs');
                          var cfg = JSON.parse(fs.readFileSync('.abapGitAgent', 'utf8'));
                          cfg.referenceFolder = process.env.HOME + '/abap-reference';
                          var testCfg = JSON.parse(fs.readFileSync('.test-config.json', 'utf8'));
                          cfg.testRepos = testCfg.testRepos;
                          cfg.testSo10 = testCfg.testSo10;
                          fs.writeFileSync('.abapGitAgent', JSON.stringify(cfg, null, 2));
                        "
                        rm -f .test-config.json

                        abapgit-agent ref --clone SAP-samples/abap-cheat-sheets || true

                        npm run test:all
                    """
                }
            }
        } catch (failure) {
            testFailure = failure
            throw failure
        } finally {
            try {
                try {
                    archiveArtifacts artifacts: 'reports/ci-tests/summary.json,reports/ci-tests/*.xml', allowEmptyArchive: true
                } finally {
                    junit testResults: 'reports/ci-tests/*.xml', allowEmptyResults: false
                }
            } catch (publicationFailure) {
                if (testFailure == null) throw publicationFailure
                echo 'Additional Tests report publication failed; original test failure retained'
            }
        }
    }
)
