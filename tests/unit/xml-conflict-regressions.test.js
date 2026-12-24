'use strict';

const fs = require('fs');
const path = require('path');
const crypto = require('crypto');

const root = path.join(__dirname, '../..');
const fixture = name => fs.readFileSync(path.join(root, 'tests/fixtures/xml-conflicts', name));
const hmac = bytes => crypto.createHmac('sha1', 'abapgit-agent').update(bytes).digest('hex').toUpperCase();
const agent = fs.readFileSync(path.join(root, 'abap/zcl_abgagt_agent.clas.abap'), 'utf8');

// These are byte-evidence and source-structure checks, not executable ABAP behavior tests.
describe('XML conflict regression evidence', () => {
  test('retains the exact Git and native TABL fixture bytes including BOM', () => {
    const git = fixture('tabl-git.xml');
    const native = fixture('tabl-native.xml');
    expect(git.length).toBe(1439);
    expect(native.length).toBe(1462);
    for (const bytes of [git, native]) expect([...bytes.subarray(0, 3)]).toEqual([0xEF, 0xBB, 0xBF]);
    expect(hmac(git)).toBe('24A9D128A8CC675A0C144EAA89F5967200ECED0F');
    expect(hmac(native)).toBe('38A4B3A035CEFEE041DB67E0A53E517D66D48338');
  });

  test('the two specific fixture corrections exactly match native without sorting fields or keys', () => {
    const git = fixture('tabl-git.xml').toString('utf8');
    const native = fixture('tabl-native.xml').toString('utf8');
    const canonical = git
      .replace('    <TABCLASS>TRANSP</TABCLASS>\n', '    <TABCLASS>TRANSP</TABCLASS>\n    <CLIDEP>X</CLIDEP>\n')
      .replace('     <ADMINFIELD>0</ADMINFIELD>\n     <NOTNULL>X</NOTNULL>\n     <INTTYPE>C</INTTYPE>\n     <INTLEN>000020</INTLEN>\n',
        '     <ADMINFIELD>0</ADMINFIELD>\n     <INTTYPE>C</INTTYPE>\n     <INTLEN>000020</INTLEN>\n     <NOTNULL>X</NOTNULL>\n');
    expect(canonical).toBe(native);
    const fields = xml => [...xml.matchAll(/<FIELDNAME>([^<]+)<\/FIELDNAME>/g)].map(match => match[1]);
    expect(fields(canonical)).toEqual(['MANDT', 'KEY_FIELD', 'VALUE_FIELD']);
    expect(fields(canonical)).toEqual(fields(git));
    expect(hmac(Buffer.from(canonical))).toBe(hmac(fixture('tabl-native.xml')));
  });

  test('structural: partial-error checkpoint requires exact activated identity and excludes failures', () => {
    const result = agent.match(/  METHOD build_pull_result\.([\s\S]*?)  ENDMETHOD\./)[1];
    expect(result).toContain('DATA(lt_metadata_entries) = it_file_entries.');
    const errorBranch = result.match(/IF check_log_for_errors\( \) = abap_true\.([\s\S]*?)    ELSE\./)[1];
    expect(errorBranch).toContain('CLEAR lt_metadata_entries.');
    expect(errorBranch).toContain('ls_entry-obj_type IS NOT INITIAL AND ls_entry-obj_name IS NOT INITIAL');
    expect(errorBranch).toContain('line_exists( cs_result-activated_objects[ obj_type = ls_entry-obj_type obj_name = ls_entry-obj_name ] )');
    expect(errorBranch).toContain('NOT line_exists( cs_result-failed_objects[ obj_type = ls_entry-obj_type obj_name = ls_entry-obj_name ] )');
    expect(errorBranch).toContain('APPEND ls_entry TO lt_metadata_entries.');
    expect(result).toMatch(/ENDIF\.\s*"[^\n]*\n\s*IF lt_metadata_entries IS NOT INITIAL\./);
    expect(result).toContain('it_files  = lt_metadata_entries');
  });

  test('structural: INTF uses source precedence for both incoming and native entries; only DTEL/BDEF normalize', () => {
    const priority = agent.match(/  METHOD upsert_source_priority\.([\s\S]*?)  ENDMETHOD\./)[1];
    expect(priority).toContain('ELSEIF iv_is_xml = abap_false.');
    expect(agent.match(/upsert_source_priority\(/g)).toHaveLength(2);
    const compare = fs.readFileSync(path.join(root, 'abap/zcl_abgagt_source_compare.clas.abap'), 'utf8');
    const prepare = compare.match(/  METHOD zif_abgagt_source_compare~prepare\.([\s\S]*?)  ENDMETHOD\./)[1];
    expect(prepare).toContain('rs_source-comparable_source = iv_source.');
    expect(prepare).toContain("iv_obj_type = 'DTEL'");
    expect(prepare).toContain("iv_obj_type <> 'BDEF'");
    expect(prepare).not.toMatch(/'TABL'|'INTF'/);
  });
});
