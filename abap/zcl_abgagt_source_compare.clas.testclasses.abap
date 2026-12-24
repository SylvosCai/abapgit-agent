CLASS ltcl_source_compare DEFINITION FINAL FOR TESTING
  DURATION SHORT RISK LEVEL HARMLESS.
  PRIVATE SECTION.
    METHODS bdef_endings FOR TESTING RAISING zcx_abapgit_exception.
    METHODS other_types_exact FOR TESTING RAISING zcx_abapgit_exception.
    METHODS whitespace_preserved FOR TESTING RAISING zcx_abapgit_exception.
    METHODS dtel_default_length FOR TESTING RAISING zcx_abapgit_exception.
    METHODS dtel_fixture_layouts FOR TESTING RAISING zcx_abapgit_exception.
    METHODS dtel_business_fields FOR TESTING RAISING zcx_abapgit_exception.
    METHODS dtel_unsupported_exact FOR TESTING RAISING zcx_abapgit_exception.
    METHODS dtel_unicode_preserved FOR TESTING RAISING zcx_abapgit_exception.
    METHODS dtel_xml
      IMPORTING iv_text TYPE string DEFAULT 'Before'
                iv_fields TYPE string OPTIONAL iv_extra TYPE string OPTIONAL
      RETURNING VALUE(rv_xml) TYPE string.
ENDCLASS.

CLASS ltcl_source_compare IMPLEMENTATION.
  METHOD bdef_endings.
    DATA(lo_cut) = NEW zcl_abgagt_source_compare( ).
    DATA(lt_endings) = VALUE string_table( ( `` )
      ( CONV string( cl_abap_char_utilities=>newline ) )
      ( CONV string( cl_abap_char_utilities=>cr_lf ) ) ).
    LOOP AT lt_endings INTO DATA(lv_ending).
      DATA(ls_source) = lo_cut->zif_abgagt_source_compare~prepare(
        iv_obj_type = 'BDEF' iv_source = |managed;{ lv_ending }| ).
      cl_abap_unit_assert=>assert_equals( act = ls_source-comparable_source exp = `managed;` ).
      cl_abap_unit_assert=>assert_equals( act = lines( ls_source-baseline_candidates ) exp = 3 ).
    ENDLOOP.
  ENDMETHOD.

  METHOD other_types_exact.
    DATA(lo_cut) = NEW zcl_abgagt_source_compare( ).
    DATA(lt_types) = VALUE string_table( ( `CLAS` ) ( `INTF` ) ( `TABL` ) ( `DDLS` ) ( `DCLS` ) ( `SRVD` ) ( `DDLX` ) ).
    DATA(lv_source) = |source{ cl_abap_char_utilities=>newline }|.
    LOOP AT lt_types INTO DATA(lv_type).
      DATA(ls_source) = lo_cut->zif_abgagt_source_compare~prepare(
        iv_obj_type = CONV #( lv_type ) iv_source = lv_source ).
      cl_abap_unit_assert=>assert_equals( act = ls_source-comparable_source exp = lv_source ).
      cl_abap_unit_assert=>assert_equals( act = ls_source-baseline_candidates
                                        exp = VALUE string_table( ( lv_source ) ) ).
    ENDLOOP.
  ENDMETHOD.

  METHOD whitespace_preserved.
    DATA(lo_cut) = NEW zcl_abgagt_source_compare( ).
    DATA(lv_source) = | managed;  { cl_abap_char_utilities=>newline }{ cl_abap_char_utilities=>newline }|.
    DATA(ls_source) = lo_cut->zif_abgagt_source_compare~prepare(
      iv_obj_type = 'BDEF' iv_source = lv_source ).
    cl_abap_unit_assert=>assert_equals( act = ls_source-comparable_source
      exp = | managed;  { cl_abap_char_utilities=>newline }| ).
    cl_abap_unit_assert=>assert_equals( act = ls_source-baseline_candidates
                                      exp = VALUE string_table( ( lv_source ) ) ).
  ENDMETHOD.

  METHOD dtel_xml.
    rv_xml = |<abapGit version="v1.0.0" serializer="LCL_OBJECT_DTEL" serializer_version="v1.0.0">| &&
      |<asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0"><asx:values><DD04V>| &&
      |<ROLLNAME>Z_TEST</ROLLNAME><DDLANGUAGE>E</DDLANGUAGE><DDTEXT>{ iv_text }</DDTEXT>| &&
      |<DATATYPE>CHAR</DATATYPE><LENG>000010</LENG>{ iv_fields }</DD04V>{ iv_extra }| &&
      |</asx:values></asx:abap></abapGit>|.
  ENDMETHOD.

  METHOD dtel_default_length.
    DATA(lo_cut) = NEW zcl_abgagt_source_compare( ).
    DATA(lv_git) = dtel_xml( iv_fields = '<PARAMID>BUK</PARAMID>' ).
    DATA(lv_native) = dtel_xml( iv_fields = '<OUTPUTLEN>000010</OUTPUTLEN>' ).
    DATA(ls_git) = lo_cut->zif_abgagt_source_compare~prepare( iv_obj_type = 'DTEL' iv_source = lv_git ).
    DATA(ls_native) = lo_cut->zif_abgagt_source_compare~prepare( iv_obj_type = 'DTEL' iv_source = lv_native ).
    cl_abap_unit_assert=>assert_equals( act = ls_git-comparable_source exp = ls_native-comparable_source ).
    cl_abap_unit_assert=>assert_differs( act = ls_git-comparable_source exp = lv_git ).
    DATA(ls_prefixed) = lo_cut->zif_abgagt_source_compare~prepare(
      iv_obj_type = 'DTEL' iv_source = replace( val = lv_git sub = 'asx' with = 'ax' occ = 0 ) ).
    cl_abap_unit_assert=>assert_equals( act = ls_prefixed-comparable_source exp = ls_git-comparable_source ).
    cl_abap_unit_assert=>assert_equals( act = ls_git-baseline_candidates
      exp = VALUE string_table( ( lv_git ) ( ls_git-comparable_source ) ) ).
  ENDMETHOD.

  METHOD dtel_fixture_layouts.
    DATA(lo_cut) = NEW zcl_abgagt_source_compare( ).
    DATA(lv_git) = concat_lines_of( table = VALUE string_table(
      ( `<?xml version="1.0" encoding="utf-8"?>` )
      ( `<abapGit version="v1.0.0" serializer="LCL_OBJECT_DTEL" serializer_version="v1.0.0">` )
      ( ` <asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0">` )
      ( `  <asx:values>` ) ( `   <DD04V>` )
      ( `    <ROLLNAME>ZABGAGT_XO_DTEL</ROLLNAME>` ) ( `    <DDLANGUAGE>E</DDLANGUAGE>` )
      ( `    <HEADLEN>55</HEADLEN>` ) ( `    <SCRLEN1>10</SCRLEN1>` )
      ( `    <SCRLEN2>20</SCRLEN2>` ) ( `    <SCRLEN3>40</SCRLEN3>` )
      ( `    <DDTEXT>XML-only DTEL 2026-12-18 09:19:54.396</DDTEXT>` )
      ( `    <REPTEXT>XML-only DTEL</REPTEXT>` ) ( `    <SCRTEXT_S>XML DTEL</SCRTEXT_S>` )
      ( `    <SCRTEXT_M>XML-only DTEL</SCRTEXT_M>` ) ( `    <SCRTEXT_L>XML-only test data element</SCRTEXT_L>` )
      ( `    <DTELMASTER>E</DTELMASTER>` ) ( `    <PARAMID>BUK</PARAMID>` )
      ( `    <DATATYPE>CHAR</DATATYPE>` ) ( `    <LENG>000010</LENG>` )
      ( `   </DD04V>` ) ( `  </asx:values>` ) ( ` </asx:abap>` ) ( `</abapGit>` ) )
      sep = cl_abap_char_utilities=>newline ) && cl_abap_char_utilities=>newline.
    DATA(lv_native) = replace( val = lv_git sub = '<PARAMID>BUK</PARAMID>' with = `` ).
    lv_native = replace( val = lv_native sub = '<LENG>000010</LENG>'
      with = '<LENG>000010</LENG><OUTPUTLEN>000010</OUTPUTLEN>' ).
    DATA(ls_native) = lo_cut->zif_abgagt_source_compare~prepare( iv_obj_type = 'DTEL' iv_source = lv_native ).
    DATA(lt_layouts) = VALUE string_table( ( lv_git )
      ( replace( val = lv_git pcre = `[\r\n]+[ ]*` with = `` occ = 0 ) )
      ( replace( val = lv_git sub = '<?xml version="1.0" encoding="utf-8"?>' with = `` ) ) ).
    LOOP AT lt_layouts INTO DATA(lv_layout).
      DATA(ls_source) = lo_cut->zif_abgagt_source_compare~prepare( iv_obj_type = 'DTEL' iv_source = lv_layout ).
      cl_abap_unit_assert=>assert_differs( act = ls_source-comparable_source exp = lv_layout ).
      cl_abap_unit_assert=>assert_equals( act = ls_source-comparable_source exp = ls_native-comparable_source ).
    ENDLOOP.
  ENDMETHOD.

  METHOD dtel_business_fields.
    DATA(lo_cut) = NEW zcl_abgagt_source_compare( ).
    DATA(ls_before) = lo_cut->zif_abgagt_source_compare~prepare( iv_obj_type = 'DTEL' iv_source = dtel_xml( ) ).
    DATA(lt_changed) = VALUE string_table(
      ( dtel_xml( iv_text = 'Developer edit' ) )
      ( dtel_xml( iv_fields = '<OUTPUTLEN>000020</OUTPUTLEN>' ) )
      ( dtel_xml( iv_fields = '<MEMORYID>BUK</MEMORYID>' ) )
      ( replace( val = dtel_xml( ) sub = '000010' with = '000020' ) ) ).
    LOOP AT lt_changed INTO DATA(lv_changed).
      DATA(ls_changed) = lo_cut->zif_abgagt_source_compare~prepare( iv_obj_type = 'DTEL' iv_source = lv_changed ).
      cl_abap_unit_assert=>assert_differs( act = ls_changed-comparable_source exp = ls_before-comparable_source ).
    ENDLOOP.
  ENDMETHOD.

  METHOD dtel_unsupported_exact.
    DATA(lo_cut) = NEW zcl_abgagt_source_compare( ).
    DATA(lt_sources) = VALUE string_table(
      ( dtel_xml( iv_extra = '<LONGTEXTS><item>Preserve me</item></LONGTEXTS>' ) )
      ( dtel_xml( iv_extra = 'Preserve mixed text' ) )
      ( dtel_xml( iv_extra = '<DD04V><ROLLNAME>DUPLICATE</ROLLNAME></DD04V>' ) )
      ( dtel_xml( iv_extra = '<!-- Preserve non-formatting node -->' ) )
      ( dtel_xml( iv_fields = '<DOMNAME>Z_DOMAIN</DOMNAME>' ) )
      ( dtel_xml( iv_fields = '<CONVEXIT>ALPHA</CONVEXIT>' ) )
      ( dtel_xml( iv_fields = '<SIGNFLAG>X</SIGNFLAG>' ) )
      ( dtel_xml( iv_fields = '<ROUTPUTLEN>000020</ROUTPUTLEN>' ) )
      ( dtel_xml( iv_fields = '<UNKNOWN>Preserve me</UNKNOWN>' ) )
      ( dtel_xml( iv_fields = '<DDTEXT>Duplicate</DDTEXT>' ) )
      ( dtel_xml( iv_text = repeat( val = 'X' occ = 61 ) ) )
      ( replace( val = dtel_xml( ) sub = 'http://www.sap.com/abapxml' with = 'urn:unsupported' ) )
      ( replace( val = dtel_xml( ) sub = 'CHAR' with = 'NUMC' ) )
      ( replace( val = dtel_xml( ) sub = 'LCL_OBJECT_DTEL' with = 'OTHER_SERIALIZER' ) )
      ( replace( val = dtel_xml( ) sub = 'serializer_version="v1.0.0"' with = 'serializer_version="v2.0.0"' ) )
      ( `not XML` ) ( `` ) ).
    LOOP AT lt_sources INTO DATA(lv_source).
      DATA(ls_source) = lo_cut->zif_abgagt_source_compare~prepare( iv_obj_type = 'DTEL' iv_source = lv_source ).
      cl_abap_unit_assert=>assert_equals( act = ls_source-comparable_source exp = lv_source ).
      cl_abap_unit_assert=>assert_equals( act = ls_source-baseline_candidates
        exp = VALUE string_table( ( lv_source ) ) ).
    ENDLOOP.
  ENDMETHOD.

  METHOD dtel_unicode_preserved.
    DATA(lo_cut) = NEW zcl_abgagt_source_compare( ).
    DATA(ls_source) = lo_cut->zif_abgagt_source_compare~prepare(
      iv_obj_type = 'DTEL' iv_source = dtel_xml( iv_text = '前  后' ) ).
    DATA ls_dd04v TYPE dd04v.
    CALL TRANSFORMATION id SOURCE XML ls_source-comparable_source RESULT dd04v = ls_dd04v.
    DATA lv_expected TYPE dd04v-ddtext VALUE '前  后'.
    cl_abap_unit_assert=>assert_equals( act = ls_dd04v-ddtext exp = lv_expected ).
    DATA(ls_changed) = lo_cut->zif_abgagt_source_compare~prepare(
      iv_obj_type = 'DTEL' iv_source = dtel_xml( iv_text = '前 后' ) ).
    cl_abap_unit_assert=>assert_differs( act = ls_changed-comparable_source exp = ls_source-comparable_source ).
  ENDMETHOD.
ENDCLASS.
