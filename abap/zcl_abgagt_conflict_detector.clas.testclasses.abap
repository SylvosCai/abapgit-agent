*"* use this source file for your test class implementation
*"* local test class
CLASS ltcl_conflict_detector DEFINITION FOR TESTING DURATION SHORT RISK LEVEL HARMLESS.
  PRIVATE SECTION.
    CLASS-DATA go_env TYPE REF TO if_osql_test_environment.
    DATA mo_cut TYPE REF TO zif_abgagt_conflict_detector.

    CLASS-METHODS class_setup.
    CLASS-METHODS class_teardown.
    METHODS setup.

    " --- check_conflicts ---
    METHODS test_no_baseline_no_conflict FOR TESTING RAISING zcx_abapgit_exception.
    METHODS test_git_only_changed_safe FOR TESTING RAISING zcx_abapgit_exception.
    METHODS test_sys_only_local_edit FOR TESTING RAISING zcx_abapgit_exception.
    METHODS test_both_changed_type1 FOR TESTING RAISING zcx_abapgit_exception.
    METHODS test_branch_switch_type2 FOR TESTING RAISING zcx_abapgit_exception.
    METHODS test_branch_switch_same_sha FOR TESTING RAISING zcx_abapgit_exception.
    METHODS test_multiple_objects_mixed FOR TESTING RAISING zcx_abapgit_exception.
    METHODS test_brsw_same_user_safe FOR TESTING RAISING zcx_abapgit_exception.
    METHODS test_brsw_diff_user_abort FOR TESTING RAISING zcx_abapgit_exception.
    METHODS test_sys_idempotent_safe FOR TESTING RAISING zcx_abapgit_exception.
    METHODS bdef_eof_roundtrip FOR TESTING RAISING zcx_abapgit_exception.
    METHODS bdef_branch_matrix FOR TESTING RAISING zcx_abapgit_exception.
    METHODS bdef_real_edits_abort FOR TESTING RAISING zcx_abapgit_exception.
    METHODS non_bdef_eof_not_normalized FOR TESTING RAISING zcx_abapgit_exception.
    METHODS injected_comparison FOR TESTING RAISING zcx_abapgit_exception.
    METHODS comparison_failure_aborts FOR TESTING RAISING zcx_abapgit_exception.
    METHODS bdef_extra_blank_line FOR TESTING RAISING zcx_abapgit_exception.

    " --- store_pull_metadata / read back via check ---
    METHODS test_store_creates_baseline     FOR TESTING RAISING zcx_abapgit_exception.
    METHODS test_store_updates_existing     FOR TESTING RAISING zcx_abapgit_exception.

    " --- get_conflict_report ---
    METHODS test_report_type1_contains_key  FOR TESTING.
    METHODS test_report_type2_contains_key  FOR TESTING.
    METHODS test_report_local_edit_key      FOR TESTING.
    METHODS test_report_empty_no_conflict   FOR TESTING.

    " --- calculate_sha ---
    METHODS test_sha_same_content           FOR TESTING RAISING zcx_abapgit_exception.
    METHODS test_sha_different_content      FOR TESTING RAISING zcx_abapgit_exception.
    METHODS test_sha_empty_content          FOR TESTING RAISING zcx_abapgit_exception.
    METHODS hmac_known_vector               FOR TESTING RAISING zcx_abapgit_exception.
    METHODS long_prefix_differs             FOR TESTING RAISING zcx_abapgit_exception.
    METHODS hash_failure_aborts             FOR TESTING RAISING zcx_abapgit_exception.
    METHODS first_pull_hash_failure         FOR TESTING RAISING zcx_abapgit_exception.
    METHODS invalid_hash_aborts             FOR TESTING RAISING zcx_abapgit_exception.
    METHODS untrusted_baseline_aborts       FOR TESTING RAISING zcx_abapgit_exception.
    METHODS baseline_guidance_length        FOR TESTING RAISING zcx_abapgit_exception.
    METHODS recovery_requires_success       FOR TESTING RAISING zcx_abapgit_exception.
    METHODS same_user_edit_protected        FOR TESTING RAISING zcx_abapgit_exception.
    METHODS hash_failure_preserves_batch    FOR TESTING RAISING zcx_abapgit_exception.
    METHODS tabl_roundtrip_git_change FOR TESTING RAISING zcx_abapgit_exception.
    METHODS tabl_sap_changes FOR TESTING RAISING zcx_abapgit_exception.
    METHODS tabl_raw_drift FOR TESTING RAISING zcx_abapgit_exception.
    METHODS checkpoint_subset_preserved FOR TESTING RAISING zcx_abapgit_exception.
    METHODS dtel_roundtrip FOR TESTING RAISING zcx_abapgit_exception.
    METHODS dtel_real_edit_protected FOR TESTING RAISING zcx_abapgit_exception.
    METHODS dtel_legacy_baseline FOR TESTING RAISING zcx_abapgit_exception.
    METHODS dtel_weak_baseline FOR TESTING RAISING zcx_abapgit_exception.

    " helpers
    METHODS check_untrusted_baseline
      IMPORTING iv_hash TYPE string iv_kind TYPE string
      RAISING zcx_abapgit_exception.
    METHODS tabl_xml RETURNING VALUE(rv_xml) TYPE string.
    METHODS dtel_xml
      IMPORTING iv_text TYPE string DEFAULT 'Before' iv_fields TYPE string OPTIONAL
      RETURNING VALUE(rv_xml) TYPE string.
    METHODS make_file
      IMPORTING iv_obj_type      TYPE tadir-object
                iv_obj_name      TYPE tadir-obj_name
                iv_content       TYPE string
                iv_local_content TYPE string OPTIONAL
      RETURNING VALUE(rs_file) TYPE zif_abgagt_conflict_detector=>ty_file_entry.

    METHODS make_meta_row
      IMPORTING iv_obj_type      TYPE tadir-object
                iv_obj_name      TYPE tadir-obj_name
                iv_git_sha       TYPE string
                iv_branch        TYPE string
                iv_sys_ts        TYPE timestampl
                iv_last_pulled_by TYPE syuname OPTIONAL
      RETURNING VALUE(rs_row)   TYPE zabgagt_obj_meta.

ENDCLASS.

CLASS ltcl_conflict_detector IMPLEMENTATION.

  METHOD tabl_xml.
    " Canonical member and field order from the native TABL fixture, compact test layout.
    rv_xml = `<abapGit version="v1.0.0" serializer="LCL_OBJECT_TABL" serializer_version="v1.0.0">` &&
      `<asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0"><asx:values>` &&
      `<DD02V><TABNAME>ZABGAGT_CUS_TST</TABNAME><TABCLASS>TRANSP</TABCLASS><CLIDEP>X</CLIDEP></DD02V>` &&
      `<DD03P_TABLE><DD03P><FIELDNAME>MANDT</FIELDNAME><KEYFLAG>X</KEYFLAG><ROLLNAME>MANDT</ROLLNAME></DD03P>` &&
      `<DD03P><FIELDNAME>KEY_FIELD</FIELDNAME><KEYFLAG>X</KEYFLAG><ADMINFIELD>0</ADMINFIELD>` &&
      `<INTTYPE>C</INTTYPE><INTLEN>000020</INTLEN><NOTNULL>X</NOTNULL>` &&
      `<DATATYPE>CHAR</DATATYPE><LENG>000010</LENG></DD03P>` &&
      `<DD03P><FIELDNAME>VALUE_FIELD</FIELDNAME><DATATYPE>CHAR</DATATYPE><LENG>000050</LENG></DD03P>` &&
      `</DD03P_TABLE></asx:values></asx:abap></abapGit>`.
  ENDMETHOD.

  METHOD tabl_roundtrip_git_change.
    DATA(lt_files) = VALUE zif_abgagt_conflict_detector=>ty_file_entries(
      ( make_file( iv_obj_type = 'TABL' iv_obj_name = 'ZABGAGT_CUS_TST'
        iv_content = tabl_xml( ) iv_local_content = tabl_xml( ) ) ) ).
    mo_cut->store_pull_metadata( it_files = lt_files iv_branch = 'main' ).
    cl_abap_unit_assert=>assert_initial( mo_cut->check_conflicts( it_files = lt_files iv_branch = 'main' ) ).
    lt_files[ 1 ]-content = replace( val = tabl_xml( ) sub = '<LENG>000050</LENG>' with = '<LENG>000060</LENG>' ).
    cl_abap_unit_assert=>assert_initial( mo_cut->check_conflicts( it_files = lt_files iv_branch = 'main' ) ).
  ENDMETHOD.

  METHOD tabl_sap_changes.
    DATA(lt_files) = VALUE zif_abgagt_conflict_detector=>ty_file_entries(
      ( make_file( iv_obj_type = 'TABL' iv_obj_name = 'ZABGAGT_CUS_TST' iv_content = tabl_xml( ) ) ) ).
    mo_cut->store_pull_metadata( it_files = lt_files iv_branch = 'main' ).
    DATA(lv_mandt) = `<DD03P><FIELDNAME>MANDT</FIELDNAME><KEYFLAG>X</KEYFLAG><ROLLNAME>MANDT</ROLLNAME></DD03P>`.
    DATA(lv_key) = `<DD03P><FIELDNAME>KEY_FIELD</FIELDNAME><KEYFLAG>X</KEYFLAG><ADMINFIELD>0</ADMINFIELD>` &&
      `<INTTYPE>C</INTTYPE><INTLEN>000020</INTLEN><NOTNULL>X</NOTNULL>` &&
      `<DATATYPE>CHAR</DATATYPE><LENG>000010</LENG></DD03P>`.
    DATA(lt_changes) = VALUE string_table(
      ( replace( val = tabl_xml( ) sub = |{ lv_mandt }{ lv_key }| with = |{ lv_key }{ lv_mandt }| ) )
      ( replace( val = tabl_xml( ) sub = '<LENG>000050</LENG>' with = '<LENG>000060</LENG>' ) )
      ( replace( val = tabl_xml( ) sub = '<KEYFLAG>X</KEYFLAG>' with = '<KEYFLAG></KEYFLAG>' ) )
      ( replace( val = tabl_xml( ) sub = '<FIELDNAME>KEY_FIELD</FIELDNAME>' with = '<FIELDNAME>OTHER_KEY</FIELDNAME>' ) )
      ( replace( val = tabl_xml( ) sub = '<FIELDNAME>MANDT</FIELDNAME>' with = '<FIELDNAME>KEY_FIELD</FIELDNAME>' ) ) ).
    LOOP AT lt_changes INTO DATA(lv_changed).
      lt_files[ 1 ]-content = tabl_xml( ).
      lt_files[ 1 ]-local_content = lv_changed.
      DATA(lt_conflicts) = mo_cut->check_conflicts( it_files = lt_files iv_branch = 'main' ).
      cl_abap_unit_assert=>assert_equals( act = lt_conflicts[ 1 ]-conflict_type exp = 'LOCAL_EDIT' ).
      lt_files[ 1 ]-content = replace( val = tabl_xml( ) sub = 'TRANSP' with = 'INTTAB' ).
      lt_conflicts = mo_cut->check_conflicts( it_files = lt_files iv_branch = 'main' ).
      cl_abap_unit_assert=>assert_equals( act = lt_conflicts[ 1 ]-conflict_type exp = 'SYSTEM_EDIT' ).
    ENDLOOP.
  ENDMETHOD.

  METHOD tabl_raw_drift.
    DATA(lv_git) = replace( val = tabl_xml( ) sub = '<CLIDEP>X</CLIDEP>' with = `` ).
    lv_git = replace( val = lv_git
      sub = '<INTTYPE>C</INTTYPE><INTLEN>000020</INTLEN><NOTNULL>X</NOTNULL>'
      with = '<NOTNULL>X</NOTNULL><INTTYPE>C</INTTYPE><INTLEN>000020</INTLEN>' ).
    DATA(lt_files) = VALUE zif_abgagt_conflict_detector=>ty_file_entries(
      ( make_file( iv_obj_type = 'TABL' iv_obj_name = 'ZABGAGT_CUS_TST'
        iv_content = lv_git iv_local_content = tabl_xml( ) ) ) ).
    DO 2 TIMES.
      " Repeated ignore stores the incoming Git fingerprint, not native XML.
      mo_cut->store_pull_metadata( it_files = lt_files iv_branch = 'main' ).
      DATA(lt_conflicts) = mo_cut->check_conflicts( it_files = lt_files iv_branch = 'main' ).
      cl_abap_unit_assert=>assert_equals( act = lt_conflicts[ 1 ]-conflict_type exp = 'LOCAL_EDIT' ).
    ENDDO.
    SELECT SINGLE last_git_sha FROM zabgagt_obj_meta
      WHERE obj_type = 'TABL' AND obj_name = 'ZABGAGT_CUS_TST' INTO @DATA(lv_baseline).
    cl_abap_unit_assert=>assert_equals( act = lv_baseline exp = mo_cut->calculate_sha( lv_git ) ).
  ENDMETHOD.

  METHOD checkpoint_subset_preserved.
    DATA(lt_before) = VALUE zif_abgagt_conflict_detector=>ty_file_entries(
      ( make_file( iv_obj_type = 'INTF' iv_obj_name = 'ZIF_CHECKPOINT' iv_content = `old interface` ) )
      ( make_file( iv_obj_type = 'CLAS' iv_obj_name = 'ZCL_CHECKPOINT' iv_content = `old class` ) ) ).
    mo_cut->store_pull_metadata( it_files = lt_before iv_branch = 'old' ).
    SELECT SINGLE obj_type, obj_name, last_git_sha, last_branch, last_pulled_at, last_pulled_by,
      sys_changed_at, sys_changed_by, devclass FROM zabgagt_obj_meta
      WHERE obj_type = 'CLAS' AND obj_name = 'ZCL_CHECKPOINT' INTO @DATA(ls_failed_before).
    DATA(lt_success) = VALUE zif_abgagt_conflict_detector=>ty_file_entries(
      ( make_file( iv_obj_type = 'INTF' iv_obj_name = 'ZIF_CHECKPOINT'
        iv_content = `new interface` iv_local_content = `native serializer source` ) ) ).
    mo_cut->store_pull_metadata( it_files = lt_success iv_branch = 'new' ).
    SELECT SINGLE obj_type, obj_name, last_git_sha, last_branch, last_pulled_at, last_pulled_by,
      sys_changed_at, sys_changed_by, devclass FROM zabgagt_obj_meta
      WHERE obj_type = 'CLAS' AND obj_name = 'ZCL_CHECKPOINT' INTO @DATA(ls_failed_after).
    cl_abap_unit_assert=>assert_equals( act = ls_failed_after exp = ls_failed_before ).
    SELECT SINGLE last_git_sha, last_branch FROM zabgagt_obj_meta
      WHERE obj_type = 'INTF' AND obj_name = 'ZIF_CHECKPOINT' INTO @DATA(ls_success).
    cl_abap_unit_assert=>assert_equals( act = ls_success-last_git_sha exp = mo_cut->calculate_sha( `new interface` ) ).
    cl_abap_unit_assert=>assert_equals( act = ls_success-last_branch exp = 'new' ).
  ENDMETHOD.

  METHOD dtel_xml.
    rv_xml = |<abapGit version="v1.0.0" serializer="LCL_OBJECT_DTEL" serializer_version="v1.0.0">| &&
      |<asx:abap xmlns:asx="http://www.sap.com/abapxml" version="1.0"><asx:values><DD04V>| &&
      |<ROLLNAME>Z_TEST</ROLLNAME><DDLANGUAGE>E</DDLANGUAGE><DDTEXT>{ iv_text }</DDTEXT>| &&
      |<DATATYPE>CHAR</DATATYPE><LENG>000010</LENG>{ iv_fields }</DD04V>| &&
      |</asx:values></asx:abap></abapGit>|.
  ENDMETHOD.

  METHOD dtel_roundtrip.
    DATA(lv_before) = dtel_xml( iv_fields = '<PARAMID>BUK</PARAMID>' ).
    DATA(lv_native) = dtel_xml( iv_fields = '<OUTPUTLEN>000010</OUTPUTLEN>' ).
    mo_cut->store_pull_metadata( it_files = VALUE #( ( make_file(
      iv_obj_type = 'DTEL' iv_obj_name = 'Z_TEST' iv_content = lv_before ) ) ) iv_branch = 'main' ).
    SELECT SINGLE last_git_sha FROM zabgagt_obj_meta WHERE obj_type = 'DTEL' AND obj_name = 'Z_TEST'
      INTO @DATA(lv_baseline).
    DATA(ls_source) = NEW zcl_abgagt_source_compare( )->zif_abgagt_source_compare~prepare(
      iv_obj_type = 'DTEL' iv_source = lv_before ).
    cl_abap_unit_assert=>assert_equals( act = lv_baseline exp = mo_cut->calculate_sha( ls_source-comparable_source ) ).
    cl_abap_unit_assert=>assert_differs( act = lv_baseline exp = mo_cut->calculate_sha( lv_before ) ).
    DATA(lt_conflicts) = mo_cut->check_conflicts( it_files = VALUE #( ( make_file(
      iv_obj_type = 'DTEL' iv_obj_name = 'Z_TEST'
      iv_content = dtel_xml( iv_text = 'After' iv_fields = '<PARAMID>BUK</PARAMID>' )
      iv_local_content = lv_native ) ) ) iv_branch = 'main' ).
    cl_abap_unit_assert=>assert_initial( lt_conflicts ).
  ENDMETHOD.

  METHOD dtel_real_edit_protected.
    DATA(lv_before) = dtel_xml( iv_fields = '<PARAMID>BUK</PARAMID>' ).
    mo_cut->store_pull_metadata( it_files = VALUE #( ( make_file(
      iv_obj_type = 'DTEL' iv_obj_name = 'Z_TEST' iv_content = lv_before ) ) ) iv_branch = 'main' ).
    DATA(lt_conflicts) = mo_cut->check_conflicts( it_files = VALUE #( ( make_file(
      iv_obj_type = 'DTEL' iv_obj_name = 'Z_TEST' iv_content = dtel_xml( iv_text = 'After' )
      iv_local_content = dtel_xml( iv_text = 'Developer edit' iv_fields = '<OUTPUTLEN>000010</OUTPUTLEN>' ) ) ) )
      iv_branch = 'main' ).
    cl_abap_unit_assert=>assert_equals( act = lt_conflicts[ 1 ]-conflict_type exp = 'SYSTEM_EDIT' ).
    DATA(lt_fields) = VALUE string_table( ( `<OUTPUTLEN>000020</OUTPUTLEN>` ) ( `<MEMORYID>BUK</MEMORYID>` ) ).
    LOOP AT lt_fields INTO DATA(lv_fields).
      lt_conflicts = mo_cut->check_conflicts( it_files = VALUE #( ( make_file(
        iv_obj_type = 'DTEL' iv_obj_name = 'Z_TEST' iv_content = lv_before
        iv_local_content = dtel_xml( iv_fields = lv_fields ) ) ) ) iv_branch = 'main' ).
      cl_abap_unit_assert=>assert_equals( act = lt_conflicts[ 1 ]-conflict_type exp = 'LOCAL_EDIT' ).
    ENDLOOP.
  ENDMETHOD.

  METHOD dtel_legacy_baseline.
    DATA(lv_native) = dtel_xml( iv_fields = '<OUTPUTLEN>000010</OUTPUTLEN>' ).
    DATA(lv_git) = dtel_xml( iv_fields = '<PARAMID>BUK</PARAMID>' ).
    DATA lt_meta TYPE STANDARD TABLE OF zabgagt_obj_meta WITH EMPTY KEY.
    DATA(lt_baselines) = VALUE string_table( ( lv_native ) ( lv_git ) ).
    LOOP AT lt_baselines INTO DATA(lv_old_source).
      go_env->clear_doubles( ).
      lt_meta = VALUE #( ( make_meta_row( iv_obj_type = 'DTEL' iv_obj_name = 'Z_TEST'
        iv_git_sha = mo_cut->calculate_sha( lv_old_source ) iv_branch = 'main' iv_sys_ts = 0 ) ) ).
      go_env->insert_test_data( lt_meta ).
      DATA(lv_incoming) = COND string( WHEN lv_old_source = lv_native THEN dtel_xml( iv_text = 'After' ) ELSE lv_git ).
      DATA(lt_conflicts) = mo_cut->check_conflicts( it_files = VALUE #( ( make_file(
        iv_obj_type = 'DTEL' iv_obj_name = 'Z_TEST' iv_content = lv_incoming iv_local_content = lv_native ) ) )
        iv_branch = 'main' ).
      cl_abap_unit_assert=>assert_initial( lt_conflicts ).
      IF lv_old_source = lv_git.
        lt_conflicts = mo_cut->check_conflicts( it_files = VALUE #( ( make_file(
          iv_obj_type = 'DTEL' iv_obj_name = 'Z_TEST' iv_content = dtel_xml( iv_text = 'After' )
          iv_local_content = lv_native ) ) ) iv_branch = 'main' ).
        cl_abap_unit_assert=>assert_equals( act = lt_conflicts[ 1 ]-conflict_type exp = 'SYSTEM_EDIT' ).
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD dtel_weak_baseline.
    DATA lt_meta TYPE STANDARD TABLE OF zabgagt_obj_meta WITH EMPTY KEY.
    lt_meta = VALUE #( ( make_meta_row( iv_obj_type = 'DTEL' iv_obj_name = 'Z_TEST'
      iv_git_sha = 'sha_123_XML' iv_branch = 'main' iv_sys_ts = 0 ) ) ).
    go_env->insert_test_data( lt_meta ).
    TRY.
        mo_cut->check_conflicts( it_files = VALUE #( ( make_file(
          iv_obj_type = 'DTEL' iv_obj_name = 'Z_TEST' iv_content = dtel_xml( iv_fields = '<PARAMID>BUK</PARAMID>' )
          iv_local_content = dtel_xml( iv_fields = '<OUTPUTLEN>000010</OUTPUTLEN>' ) ) ) ) iv_branch = 'main' ).
        cl_abap_unit_assert=>fail( 'Weak DTEL baseline must not bypass normalization' ).
      CATCH zcx_abapgit_exception INTO DATA(lx_error).
        cl_abap_unit_assert=>assert_true( act = xsdbool(
          contains( val = lx_error->get_text( ) sub = 'Untrusted conflict baseline' ) ) ).
    ENDTRY.
  ENDMETHOD.

  METHOD class_setup.
    go_env = cl_osql_test_environment=>create(
      i_dependency_list = VALUE #(
        ( 'ZABGAGT_OBJ_META' ) ) ).
  ENDMETHOD.

  METHOD class_teardown.
    go_env->destroy( ).
  ENDMETHOD.

  METHOD setup.
    go_env->clear_doubles( ).
    mo_cut = zcl_abgagt_conflict_detector=>get_instance( ).
  ENDMETHOD.

  "-------------------------------------------------------------------
  " check_conflicts — baseline missing → no conflict (bootstrap)
  "-------------------------------------------------------------------
  METHOD test_no_baseline_no_conflict.
    DATA lt_files TYPE zif_abgagt_conflict_detector=>ty_file_entries.

    APPEND make_file( iv_obj_type = 'CLAS'
                      iv_obj_name = 'ZCL_TEST'
                      iv_content  = 'some source' ) TO lt_files.

    " No data inserted into ZABGAGT_OBJ_META → no baseline
    DATA(lt_conflicts) = mo_cut->check_conflicts(
      it_files  = lt_files
      iv_branch = 'main' ).

    cl_abap_unit_assert=>assert_initial(
      act = lt_conflicts
      msg = 'First pull with no baseline must not report conflicts' ).
  ENDMETHOD.

  "-------------------------------------------------------------------
  " check_conflicts — git changed, same branch, system unchanged → safe
  " local_content SHA equals stored SHA → sys not changed
  "-------------------------------------------------------------------
  METHOD test_git_only_changed_safe.
    DATA lt_files TYPE zif_abgagt_conflict_detector=>ty_file_entries.
    DATA lv_new_content  TYPE string VALUE 'new content v2'.
    DATA lv_old_content  TYPE string VALUE 'old content v1'.
    DATA(lv_sha_old) = mo_cut->calculate_sha( lv_old_content ).
    DATA(lv_sys_ts)  = CONV timestampl( '20260305103000.0000000' ).

    " local_content matches old baseline → system unchanged
    APPEND make_file( iv_obj_type      = 'CLAS'
                      iv_obj_name      = 'ZCL_TEST'
                      iv_content       = lv_new_content
                      iv_local_content = lv_old_content ) TO lt_files.

    " Baseline: stored SHA = SHA of old content
    DATA lt_meta TYPE STANDARD TABLE OF zabgagt_obj_meta.
    APPEND make_meta_row( iv_obj_type = 'CLAS'
                          iv_obj_name = 'ZCL_TEST'
                          iv_git_sha  = lv_sha_old
                          iv_branch   = 'main'
                          iv_sys_ts   = lv_sys_ts ) TO lt_meta.
    go_env->insert_test_data( i_data = lt_meta ).

    DATA(lt_conflicts) = mo_cut->check_conflicts(
      it_files  = lt_files
      iv_branch = 'main' ).

    cl_abap_unit_assert=>assert_initial(
      act = lt_conflicts
      msg = 'Git-only change (fast-forward) must not be a conflict' ).
  ENDMETHOD.

  "-------------------------------------------------------------------
  " check_conflicts — system changed, git unchanged → LOCAL_EDIT conflict
  " local_content differs from stored SHA → sys was modified in ADT
  "-------------------------------------------------------------------
  METHOD test_sys_only_local_edit.
    DATA lt_files TYPE zif_abgagt_conflict_detector=>ty_file_entries.
    DATA lv_git_content   TYPE string VALUE 'same content as git'.
    DATA lv_local_content TYPE string VALUE 'modified locally in ADT'.
    DATA(lv_sha)          = mo_cut->calculate_sha( lv_git_content ).
    DATA(lv_sys_ts)       = CONV timestampl( '20260305103000.0000000' ).

    " local_content differs → system was modified
    APPEND make_file( iv_obj_type      = 'CLAS'
                      iv_obj_name      = 'ZCL_TEST'
                      iv_content       = lv_git_content
                      iv_local_content = lv_local_content ) TO lt_files.

    DATA lt_meta TYPE STANDARD TABLE OF zabgagt_obj_meta.
    APPEND make_meta_row( iv_obj_type = 'CLAS'
                          iv_obj_name = 'ZCL_TEST'
                          iv_git_sha  = lv_sha
                          iv_branch   = 'main'
                          iv_sys_ts   = lv_sys_ts ) TO lt_meta.
    go_env->insert_test_data( i_data = lt_meta ).

    DATA(lt_conflicts) = mo_cut->check_conflicts(
      it_files  = lt_files
      iv_branch = 'main' ).

    cl_abap_unit_assert=>assert_equals(
      act = lines( lt_conflicts ) exp = 1
      msg = 'Local system edit must be reported as conflict' ).
    cl_abap_unit_assert=>assert_equals(
      act = lt_conflicts[ 1 ]-conflict_type exp = 'LOCAL_EDIT'
      msg = 'Conflict type must be LOCAL_EDIT' ).
  ENDMETHOD.

  "-------------------------------------------------------------------
  " check_conflicts — BOTH changed, same branch → Type 1 SYSTEM_EDIT
  " local_content differs AND remote SHA also differs from baseline
  "-------------------------------------------------------------------
  METHOD test_both_changed_type1.
    DATA lt_files TYPE zif_abgagt_conflict_detector=>ty_file_entries.
    DATA lv_new_git_content   TYPE string VALUE 'new git content'.
    DATA lv_local_adt_content TYPE string VALUE 'locally edited in ADT'.
    DATA lv_sha_old           TYPE string VALUE '0123456789012345678901234567890123456789'.
    DATA(lv_sys_ts_baseline)  = CONV timestampl( '20260305103000.0000000' ).

    APPEND make_file( iv_obj_type      = 'CLAS'
                      iv_obj_name      = 'ZCL_TEST'
                      iv_content       = lv_new_git_content
                      iv_local_content = lv_local_adt_content ) TO lt_files.

    DATA lt_meta TYPE STANDARD TABLE OF zabgagt_obj_meta.
    APPEND make_meta_row( iv_obj_type = 'CLAS'
                          iv_obj_name = 'ZCL_TEST'
                          iv_git_sha  = lv_sha_old
                          iv_branch   = 'main'
                          iv_sys_ts   = lv_sys_ts_baseline ) TO lt_meta.
    go_env->insert_test_data( i_data = lt_meta ).

    DATA(lt_conflicts) = mo_cut->check_conflicts(
      it_files  = lt_files
      iv_branch = 'main' ).

    cl_abap_unit_assert=>assert_equals(
      act = lines( lt_conflicts ) exp = 1
      msg = 'Exactly 1 conflict expected' ).

    DATA(ls_conflict) = lt_conflicts[ 1 ].
    cl_abap_unit_assert=>assert_equals(
      act = ls_conflict-conflict_type exp = 'SYSTEM_EDIT'
      msg = 'Conflict type must be SYSTEM_EDIT' ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_conflict-obj_type exp = 'CLAS'
      msg = 'Object type must match' ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_conflict-obj_name exp = 'ZCL_TEST'
      msg = 'Object name must match' ).
    cl_abap_unit_assert=>assert_not_initial(
      act = ls_conflict-git_sha_old
      msg = 'Old git SHA must be populated' ).
    cl_abap_unit_assert=>assert_not_initial(
      act = ls_conflict-git_sha_new
      msg = 'New git SHA must be populated' ).
  ENDMETHOD.

  "-------------------------------------------------------------------
  " check_conflicts — git changed + branch switched, different user → BRANCH_SWITCH
  " last_pulled_by is a different user → unexpected branch state, must abort
  " local_content SHA equals stored SHA → sys NOT changed (isolates branch switch)
  "-------------------------------------------------------------------
  METHOD test_branch_switch_type2.
    DATA lt_files TYPE zif_abgagt_conflict_detector=>ty_file_entries.
    DATA lv_new_content   TYPE string VALUE 'content on branch b2'.
    DATA lv_old_content   TYPE string VALUE 'content on branch b1'.
    DATA(lv_sha_old)      = mo_cut->calculate_sha( lv_old_content ).
    DATA(lv_sys_ts)       = CONV timestampl( '20260305103000.0000000' ).

    " local_content = old content → system unchanged
    APPEND make_file( iv_obj_type      = 'CLAS'
                      iv_obj_name      = 'ZCL_TEST'
                      iv_content       = lv_new_content
                      iv_local_content = lv_old_content ) TO lt_files.

    DATA lt_meta TYPE STANDARD TABLE OF zabgagt_obj_meta.
    APPEND make_meta_row( iv_obj_type      = 'CLAS'
                          iv_obj_name      = 'ZCL_TEST'
                          iv_git_sha       = lv_sha_old
                          iv_branch        = 'b1'
                          iv_sys_ts        = lv_sys_ts
                          iv_last_pulled_by = 'OTHER_USER' ) TO lt_meta.
    go_env->insert_test_data( i_data = lt_meta ).

    DATA(lt_conflicts) = mo_cut->check_conflicts(
      it_files  = lt_files
      iv_branch = 'b2' ).

    cl_abap_unit_assert=>assert_equals(
      act = lines( lt_conflicts ) exp = 1
      msg = 'Exactly 1 conflict expected for branch switch by a different user' ).

    DATA(ls_conflict) = lt_conflicts[ 1 ].
    cl_abap_unit_assert=>assert_equals(
      act = ls_conflict-conflict_type exp = 'BRANCH_SWITCH'
      msg = 'Conflict type must be BRANCH_SWITCH' ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_conflict-branch_old exp = 'b1'
      msg = 'Old branch must be populated' ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_conflict-branch_new exp = 'b2'
      msg = 'New branch must be populated' ).
  ENDMETHOD.

  "-------------------------------------------------------------------
  " check_conflicts — branch switched but git content identical → safe
  "-------------------------------------------------------------------
  METHOD test_branch_switch_same_sha.
    DATA lt_files TYPE zif_abgagt_conflict_detector=>ty_file_entries.
    DATA lv_content TYPE string VALUE 'identical content on both branches'.
    DATA(lv_sha)    = mo_cut->calculate_sha( lv_content ).
    DATA(lv_sys_ts) = CONV timestampl( '20260305103000.0000000' ).

    " local_content same as remote → system unchanged, git also unchanged
    APPEND make_file( iv_obj_type      = 'CLAS'
                      iv_obj_name      = 'ZCL_TEST'
                      iv_content       = lv_content
                      iv_local_content = lv_content ) TO lt_files.

    DATA lt_meta TYPE STANDARD TABLE OF zabgagt_obj_meta.
    APPEND make_meta_row( iv_obj_type = 'CLAS'
                          iv_obj_name = 'ZCL_TEST'
                          iv_git_sha  = lv_sha
                          iv_branch   = 'b1'
                          iv_sys_ts   = lv_sys_ts ) TO lt_meta.
    go_env->insert_test_data( i_data = lt_meta ).

    DATA(lt_conflicts) = mo_cut->check_conflicts(
      it_files  = lt_files
      iv_branch = 'b2' ).

    cl_abap_unit_assert=>assert_initial(
      act = lt_conflicts
      msg = 'Branch switch with identical content must not be a conflict' ).
  ENDMETHOD.

  "-------------------------------------------------------------------
  " check_conflicts — multiple objects: 1 conflict, 1 safe
  "-------------------------------------------------------------------
  METHOD test_multiple_objects_mixed.
    DATA lt_files TYPE zif_abgagt_conflict_detector=>ty_file_entries.
    DATA lt_meta  TYPE STANDARD TABLE OF zabgagt_obj_meta.
    DATA(lv_sys_ts_base) = CONV timestampl( '20260305103000.0000000' ).

    " Object 1: BOTH changed → SYSTEM_EDIT conflict
    " local_content differs from stored SHA AND remote SHA also differs
    DATA lv_content1       TYPE string VALUE 'changed git content'.
    DATA lv_local_content1 TYPE string VALUE 'modified in ADT'.
    APPEND make_file( iv_obj_type      = 'CLAS'
                      iv_obj_name      = 'ZCL_CONFLICT'
                      iv_content       = lv_content1
                      iv_local_content = lv_local_content1 ) TO lt_files.
    APPEND make_meta_row( iv_obj_type = 'CLAS'
                          iv_obj_name = 'ZCL_CONFLICT'
                          iv_git_sha  = '0123456789012345678901234567890123456789'
                          iv_branch   = 'main'
                          iv_sys_ts   = lv_sys_ts_base ) TO lt_meta.

    " Object 2: git only changed → safe
    " local_content SHA equals stored baseline SHA → sys not changed
    DATA lv_old_content2 TYPE string VALUE 'old content of safe object'.
    DATA(lv_sha_safe)    = mo_cut->calculate_sha( lv_old_content2 ).
    DATA lv_new_content2 TYPE string VALUE 'updated content from git'.
    APPEND make_file( iv_obj_type      = 'CLAS'
                      iv_obj_name      = 'ZCL_SAFE'
                      iv_content       = lv_new_content2
                      iv_local_content = lv_old_content2 ) TO lt_files.
    APPEND make_meta_row( iv_obj_type = 'CLAS'
                          iv_obj_name = 'ZCL_SAFE'
                          iv_git_sha  = lv_sha_safe
                          iv_branch   = 'main'
                          iv_sys_ts   = lv_sys_ts_base ) TO lt_meta.

    go_env->insert_test_data( i_data = lt_meta ).

    DATA(lt_conflicts) = mo_cut->check_conflicts(
      it_files  = lt_files
      iv_branch = 'main' ).

    cl_abap_unit_assert=>assert_equals(
      act = lines( lt_conflicts ) exp = 1
      msg = 'Only ZCL_CONFLICT should be reported' ).
    cl_abap_unit_assert=>assert_equals(
      act = lt_conflicts[ 1 ]-obj_name exp = 'ZCL_CONFLICT'
      msg = 'Conflicting object name mismatch' ).
  ENDMETHOD.

  "-------------------------------------------------------------------
  " store_pull_metadata → creates baseline in ZABGAGT_OBJ_META
  "-------------------------------------------------------------------
  METHOD test_store_creates_baseline.
    DATA lt_files TYPE zif_abgagt_conflict_detector=>ty_file_entries.
    DATA lv_content TYPE string VALUE 'class source code'.

    APPEND make_file( iv_obj_type = 'CLAS'
                      iv_obj_name = 'ZCL_STORE_TEST'
                      iv_content  = lv_content ) TO lt_files.

    mo_cut->store_pull_metadata(
      it_files  = lt_files
      iv_branch = 'main' ).

    " Read back directly from the doubled table
    SELECT SINGLE last_git_sha, last_branch, last_pulled_at
      FROM zabgagt_obj_meta
      WHERE obj_type = 'CLAS' AND obj_name = 'ZCL_STORE_TEST'
      INTO @DATA(ls_stored).

    cl_abap_unit_assert=>assert_subrc( msg = 'Row must exist in ZABGAGT_OBJ_META after store' ).
    cl_abap_unit_assert=>assert_not_initial(
      act = ls_stored-last_git_sha
      msg = 'Git SHA must be stored' ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_stored-last_branch exp = 'main'
      msg = 'Branch must be stored' ).
    cl_abap_unit_assert=>assert_not_initial(
      act = ls_stored-last_pulled_at
      msg = 'Pull timestamp must be stored' ).
  ENDMETHOD.

  "-------------------------------------------------------------------
  " store_pull_metadata → updates existing row (MODIFY = upsert)
  "-------------------------------------------------------------------
  METHOD test_store_updates_existing.
    DATA lt_files TYPE zif_abgagt_conflict_detector=>ty_file_entries.

    APPEND make_file( iv_obj_type = 'CLAS'
                      iv_obj_name = 'ZCL_UPD_TEST'
                      iv_content  = 'version 1' ) TO lt_files.
    mo_cut->store_pull_metadata( it_files = lt_files iv_branch = 'main' ).

    SELECT SINGLE last_git_sha FROM zabgagt_obj_meta
      WHERE obj_type = 'CLAS' AND obj_name = 'ZCL_UPD_TEST'
      INTO @DATA(lv_sha_v1).

    " Store new version
    CLEAR lt_files.
    APPEND make_file( iv_obj_type = 'CLAS'
                      iv_obj_name = 'ZCL_UPD_TEST'
                      iv_content  = 'version 2 changed' ) TO lt_files.
    mo_cut->store_pull_metadata( it_files = lt_files iv_branch = 'feature/x' ).

    SELECT SINGLE last_git_sha, last_branch FROM zabgagt_obj_meta
      WHERE obj_type = 'CLAS' AND obj_name = 'ZCL_UPD_TEST'
      INTO @DATA(ls_v2).

    cl_abap_unit_assert=>assert_differs(
      act = ls_v2-last_git_sha exp = lv_sha_v1
      msg = 'SHA must be updated on second store' ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_v2-last_branch exp = 'feature/x'
      msg = 'Branch must be updated on second store' ).
  ENDMETHOD.

  "-------------------------------------------------------------------
  " get_conflict_report — Type 1 report contains key labels
  "-------------------------------------------------------------------
  METHOD test_report_type1_contains_key.
    DATA lt_conflicts TYPE zif_abgagt_conflict_detector=>ty_conflicts.
    DATA ls_conflict  TYPE zif_abgagt_conflict_detector=>ty_conflict.

    ls_conflict-conflict_type  = 'SYSTEM_EDIT'.
    ls_conflict-obj_type       = 'CLAS'.
    ls_conflict-obj_name       = 'ZCL_REPORT_TEST'.
    ls_conflict-git_sha_old    = 'abc123'.
    ls_conflict-git_sha_new    = 'def456'.
    ls_conflict-sys_changed_by = 'DEVELOPER2'.
    ls_conflict-last_pulled_by = 'ME'.
    APPEND ls_conflict TO lt_conflicts.

    DATA(lv_report) = mo_cut->get_conflict_report( lt_conflicts ).

    cl_abap_unit_assert=>assert_char_cp(
      act = lv_report exp = '*ZCL_REPORT_TEST*'
      msg = 'Report must contain object name' ).
    cl_abap_unit_assert=>assert_char_cp(
      act = lv_report exp = '*SYSTEM_EDIT*'
      msg = 'Report must contain conflict type' ).
    cl_abap_unit_assert=>assert_char_cp(
      act = lv_report exp = '*editor unknown*'
      msg = 'Cached metadata must not be presented as the actual editor' ).
    cl_abap_unit_assert=>assert_false( xsdbool( lv_report CS 'DEVELOPER2' ) ).
  ENDMETHOD.

  "-------------------------------------------------------------------
  " get_conflict_report — Type 2 report contains branch labels
  "-------------------------------------------------------------------
  METHOD test_report_type2_contains_key.
    DATA lt_conflicts TYPE zif_abgagt_conflict_detector=>ty_conflicts.
    DATA ls_conflict  TYPE zif_abgagt_conflict_detector=>ty_conflict.

    ls_conflict-conflict_type  = 'BRANCH_SWITCH'.
    ls_conflict-obj_type       = 'CLAS'.
    ls_conflict-obj_name       = 'ZCL_BRANCH_TEST'.
    ls_conflict-branch_old     = 'b1'.
    ls_conflict-branch_new     = 'b2'.
    ls_conflict-last_pulled_by = 'ME'.
    APPEND ls_conflict TO lt_conflicts.

    DATA(lv_report) = mo_cut->get_conflict_report( lt_conflicts ).

    cl_abap_unit_assert=>assert_char_cp(
      act = lv_report exp = '*ZCL_BRANCH_TEST*'
      msg = 'Report must contain object name' ).
    cl_abap_unit_assert=>assert_char_cp(
      act = lv_report exp = '*b1*'
      msg = 'Report must contain old branch' ).
    cl_abap_unit_assert=>assert_char_cp(
      act = lv_report exp = '*b2*'
      msg = 'Report must contain new branch' ).
  ENDMETHOD.

  "-------------------------------------------------------------------
  " get_conflict_report — LOCAL_EDIT report contains key labels
  "-------------------------------------------------------------------
  METHOD test_report_local_edit_key.
    DATA lt_conflicts TYPE zif_abgagt_conflict_detector=>ty_conflicts.
    DATA ls_conflict  TYPE zif_abgagt_conflict_detector=>ty_conflict.

    ls_conflict-conflict_type  = 'LOCAL_EDIT'.
    ls_conflict-obj_type       = 'CLAS'.
    ls_conflict-obj_name       = 'ZCL_LOCAL_TEST'.
    ls_conflict-last_pulled_by = 'PULLER'.
    APPEND ls_conflict TO lt_conflicts.

    DATA(lv_report) = mo_cut->get_conflict_report( lt_conflicts ).

    cl_abap_unit_assert=>assert_char_cp(
      act = lv_report exp = '*ZCL_LOCAL_TEST*'
      msg = 'Report must contain object name' ).
    cl_abap_unit_assert=>assert_char_cp(
      act = lv_report exp = '*LOCAL_EDIT*'
      msg = 'Report must contain conflict type' ).
    cl_abap_unit_assert=>assert_char_cp(
      act = lv_report exp = '*overwrite*'
      msg = 'Report must warn about overwrite' ).
  ENDMETHOD.

  "-------------------------------------------------------------------
  " get_conflict_report — empty conflicts → empty/initial report
  "-------------------------------------------------------------------
  METHOD test_report_empty_no_conflict.
    DATA lt_conflicts TYPE zif_abgagt_conflict_detector=>ty_conflicts.

    DATA(lv_report) = mo_cut->get_conflict_report( lt_conflicts ).

    cl_abap_unit_assert=>assert_initial(
      act = lv_report
      msg = 'Report for empty conflict list must be initial' ).
  ENDMETHOD.

  "-------------------------------------------------------------------
  " calculate_sha — same content → same hash
  "-------------------------------------------------------------------
  METHOD test_sha_same_content.
    DATA(lv_sha1) = mo_cut->calculate_sha( 'CLASS zcl_test DEFINITION.' ).
    DATA(lv_sha2) = mo_cut->calculate_sha( 'CLASS zcl_test DEFINITION.' ).

    cl_abap_unit_assert=>assert_equals(
      act = lv_sha1 exp = lv_sha2
      msg = 'Same content must produce same SHA' ).
    cl_abap_unit_assert=>assert_not_initial(
      act = lv_sha1
      msg = 'SHA must not be empty' ).
  ENDMETHOD.

  "-------------------------------------------------------------------
  " calculate_sha — different content → different hash
  "-------------------------------------------------------------------
  METHOD test_sha_different_content.
    DATA(lv_sha1) = mo_cut->calculate_sha( 'content version 1' ).
    DATA(lv_sha2) = mo_cut->calculate_sha( 'content version 2' ).

    cl_abap_unit_assert=>assert_differs(
      act = lv_sha1 exp = lv_sha2
      msg = 'Different content must produce different SHA' ).
  ENDMETHOD.

  "-------------------------------------------------------------------
  " calculate_sha — empty string → deterministic non-empty hash
  "-------------------------------------------------------------------
  METHOD test_sha_empty_content.
    DATA(lv_sha1) = mo_cut->calculate_sha( '' ).
    DATA(lv_sha2) = mo_cut->calculate_sha( '' ).

    cl_abap_unit_assert=>assert_equals(
      act = lv_sha1 exp = lv_sha2
      msg = 'Empty content must produce consistent SHA' ).
    cl_abap_unit_assert=>assert_not_initial(
      act = lv_sha1
      msg = 'SHA for empty content must not be empty' ).
  ENDMETHOD.

  "-------------------------------------------------------------------
  " check_conflicts — branch switched + git changed, same user → safe (no conflict)
  " Same developer intentionally switched branches — must not abort.
  "-------------------------------------------------------------------
  METHOD test_brsw_same_user_safe.
    DATA lt_files TYPE zif_abgagt_conflict_detector=>ty_file_entries.
    DATA lv_new_content TYPE string VALUE 'content on feature branch'.
    DATA lv_old_content TYPE string VALUE 'content on main branch'.
    DATA(lv_sha_old)    = mo_cut->calculate_sha( lv_old_content ).
    DATA(lv_sys_ts)     = CONV timestampl( '20260305103000.0000000' ).

    " local_content = old content → system unchanged
    APPEND make_file( iv_obj_type      = 'CLAS'
                      iv_obj_name      = 'ZCL_TEST'
                      iv_content       = lv_new_content
                      iv_local_content = lv_old_content ) TO lt_files.

    DATA lt_meta TYPE STANDARD TABLE OF zabgagt_obj_meta.
    " last_pulled_by = sy-uname (same user who is now pulling)
    APPEND make_meta_row( iv_obj_type       = 'CLAS'
                          iv_obj_name       = 'ZCL_TEST'
                          iv_git_sha        = lv_sha_old
                          iv_branch         = 'main'
                          iv_sys_ts         = lv_sys_ts
                          iv_last_pulled_by = sy-uname ) TO lt_meta.
    go_env->insert_test_data( i_data = lt_meta ).

    DATA(lt_conflicts) = mo_cut->check_conflicts(
      it_files  = lt_files
      iv_branch = 'feature/my-work' ).

    cl_abap_unit_assert=>assert_initial(
      act = lt_conflicts
      msg = 'Same user switching branches intentionally must not cause a conflict' ).
  ENDMETHOD.

  "-------------------------------------------------------------------
  " check_conflicts — branch switched + git changed, different user → BRANCH_SWITCH
  " A colleague last pulled from a different branch — unexpected state, must abort.
  "-------------------------------------------------------------------
  METHOD test_brsw_diff_user_abort.
    DATA lt_files TYPE zif_abgagt_conflict_detector=>ty_file_entries.
    DATA lv_new_content TYPE string VALUE 'content on feature branch'.
    DATA lv_old_content TYPE string VALUE 'content on main branch'.
    DATA(lv_sha_old)    = mo_cut->calculate_sha( lv_old_content ).
    DATA(lv_sys_ts)     = CONV timestampl( '20260305103000.0000000' ).

    APPEND make_file( iv_obj_type      = 'CLAS'
                      iv_obj_name      = 'ZCL_TEST'
                      iv_content       = lv_new_content
                      iv_local_content = lv_old_content ) TO lt_files.

    DATA lt_meta TYPE STANDARD TABLE OF zabgagt_obj_meta.
    " last_pulled_by = a colleague, not the current user
    APPEND make_meta_row( iv_obj_type       = 'CLAS'
                          iv_obj_name       = 'ZCL_TEST'
                          iv_git_sha        = lv_sha_old
                          iv_branch         = 'main'
                          iv_sys_ts         = lv_sys_ts
                          iv_last_pulled_by = 'COLLEAGUE' ) TO lt_meta.
    go_env->insert_test_data( i_data = lt_meta ).

    DATA(lt_conflicts) = mo_cut->check_conflicts(
      it_files  = lt_files
      iv_branch = 'feature/my-work' ).

    cl_abap_unit_assert=>assert_equals(
      act = lines( lt_conflicts ) exp = 1
      msg = 'Different user last pulled from another branch — must report BRANCH_SWITCH' ).
    cl_abap_unit_assert=>assert_equals(
      act = lt_conflicts[ 1 ]-conflict_type exp = 'BRANCH_SWITCH'
      msg = 'Conflict type must be BRANCH_SWITCH' ).
    cl_abap_unit_assert=>assert_equals(
      act = lt_conflicts[ 1 ]-last_pulled_by exp = 'COLLEAGUE'
      msg = 'Conflict must record who last pulled' ).
  ENDMETHOD.

  "-------------------------------------------------------------------
  " check_conflicts — system already has incoming content → idempotent pull
  " ADT edit → export to git → commit → pull: local_sha = current_sha → no conflict.
  "-------------------------------------------------------------------
  METHOD test_sys_idempotent_safe.
    DATA lt_files TYPE zif_abgagt_conflict_detector=>ty_file_entries.
    DATA lv_new_git_content   TYPE string VALUE 'new content committed to git'.
    DATA lv_old_baseline_sha  TYPE string VALUE '0123456789012345678901234567890123456789'.
    DATA(lv_sys_ts)           = CONV timestampl( '20260305103000.0000000' ).

    " local_content = new_git_content → system already has the incoming version
    APPEND make_file( iv_obj_type      = 'CLAS'
                      iv_obj_name      = 'ZCL_TEST'
                      iv_content       = lv_new_git_content
                      iv_local_content = lv_new_git_content ) TO lt_files.

    " Baseline still points to old SHA → git changed, sys_changed also true
    " but local_sha = current_sha → idempotent early exit fires
    DATA lt_meta TYPE STANDARD TABLE OF zabgagt_obj_meta.
    APPEND make_meta_row( iv_obj_type = 'CLAS'
                          iv_obj_name = 'ZCL_TEST'
                          iv_git_sha  = lv_old_baseline_sha
                          iv_branch   = 'main'
                          iv_sys_ts   = lv_sys_ts ) TO lt_meta.
    go_env->insert_test_data( i_data = lt_meta ).

    DATA(lt_conflicts) = mo_cut->check_conflicts(
      it_files  = lt_files
      iv_branch = 'main' ).

    cl_abap_unit_assert=>assert_initial(
      act = lt_conflicts
      msg = 'System already has incoming content — pull is idempotent, no conflict' ).
  ENDMETHOD.

  METHOD bdef_eof_roundtrip.
    DATA(lt_endings) = VALUE string_table(
      ( `` ) ( CONV string( cl_abap_char_utilities=>newline ) )
      ( CONV string( cl_abap_char_utilities=>cr_lf ) ) ).
    LOOP AT lt_endings INTO DATA(lv_ending).
      DATA(lt_files) = VALUE zif_abgagt_conflict_detector=>ty_file_entries(
        ( obj_type = 'BDEF' obj_name = 'ZE_SYNC'
          content = |managed;{ lv_ending }| local_content = `managed;` ) ).
      go_env->clear_doubles( ).
      mo_cut->store_pull_metadata( it_files = lt_files iv_branch = 'test/cold' ).
      cl_abap_unit_assert=>assert_initial(
        mo_cut->check_conflicts( it_files = lt_files iv_branch = 'test/cold' ) ).
    ENDLOOP.
  ENDMETHOD.

  METHOD bdef_branch_matrix.
    DATA(lt_users) = VALUE string_table( ( CONV string( sy-uname ) ) ( `COLLEAGUE` ) ).
    DATA lt_meta TYPE STANDARD TABLE OF zabgagt_obj_meta WITH EMPTY KEY.
    LOOP AT lt_users INTO DATA(lv_user).
      CLEAR lt_meta.
      APPEND make_meta_row(
        iv_obj_type = 'BDEF' iv_obj_name = 'ZE_SYNC'
        iv_git_sha = mo_cut->calculate_sha( |managed;{ cl_abap_char_utilities=>newline }| )
        iv_branch = 'main' iv_sys_ts = CONV #( '20260305103000' )
        iv_last_pulled_by = CONV #( lv_user ) ) TO lt_meta.
      go_env->clear_doubles( ).
      go_env->insert_test_data( lt_meta ).
      DATA(lt_files) = VALUE zif_abgagt_conflict_detector=>ty_file_entries(
        ( obj_type = 'BDEF' obj_name = 'ZE_SYNC' content = `managed;` local_content = `managed;` ) ).
      cl_abap_unit_assert=>assert_initial(
        mo_cut->check_conflicts( it_files = lt_files iv_branch = 'feature/other' ) ).
      lt_files[ 1 ]-content = |managed; strict ( 2 );{ cl_abap_char_utilities=>newline }|.
      DATA(lt_conflicts) = mo_cut->check_conflicts( it_files = lt_files iv_branch = 'feature/other' ).
      IF lv_user = sy-uname.
        cl_abap_unit_assert=>assert_initial( lt_conflicts ).
      ELSE.
        cl_abap_unit_assert=>assert_equals( act = lines( lt_conflicts ) exp = 1 ).
        cl_abap_unit_assert=>assert_equals( act = lt_conflicts[ 1 ]-conflict_type exp = 'BRANCH_SWITCH' ).
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD bdef_real_edits_abort.
    DATA(lt_files) = VALUE zif_abgagt_conflict_detector=>ty_file_entries(
      ( obj_type = 'BDEF' obj_name = 'ZE_SYNC'
        content = |managed;{ cl_abap_char_utilities=>newline }| local_content = `managed;` ) ).
    mo_cut->store_pull_metadata( it_files = lt_files iv_branch = 'main' ).
    lt_files[ 1 ]-content = `managed;`.
    lt_files[ 1 ]-local_content = |managed; strict ( 2 );{ cl_abap_char_utilities=>newline }|.
    DATA(lt_conflicts) = mo_cut->check_conflicts( it_files = lt_files iv_branch = 'main' ).
    cl_abap_unit_assert=>assert_equals( act = lines( lt_conflicts ) exp = 1 ).
    cl_abap_unit_assert=>assert_equals( act = lt_conflicts[ 1 ]-conflict_type exp = 'LOCAL_EDIT' ).
    lt_files[ 1 ]-content = `unmanaged;`.
    lt_conflicts = mo_cut->check_conflicts( it_files = lt_files iv_branch = 'feature/other' ).
    cl_abap_unit_assert=>assert_equals( act = lines( lt_conflicts ) exp = 1 ).
    cl_abap_unit_assert=>assert_equals( act = lt_conflicts[ 1 ]-conflict_type exp = 'SYSTEM_EDIT' ).
  ENDMETHOD.

  METHOD non_bdef_eof_not_normalized.
    DATA(lt_files) = VALUE zif_abgagt_conflict_detector=>ty_file_entries(
      ( obj_type = 'CLAS' obj_name = 'ZCL_SYNC'
        content = |source{ cl_abap_char_utilities=>newline }| local_content = `source` ) ).
    mo_cut->store_pull_metadata( it_files = lt_files iv_branch = 'main' ).
    DATA(lt_conflicts) = mo_cut->check_conflicts( it_files = lt_files iv_branch = 'main' ).
    cl_abap_unit_assert=>assert_equals( act = lines( lt_conflicts ) exp = 1 ).
    cl_abap_unit_assert=>assert_equals( act = lt_conflicts[ 1 ]-conflict_type exp = 'LOCAL_EDIT' ).
  ENDMETHOD.

  METHOD injected_comparison.
    DATA(lt_files) = VALUE zif_abgagt_conflict_detector=>ty_file_entries(
      ( obj_type = 'CLAS' obj_name = 'ZCL_SYNC' content = `before` local_content = `after` ) ).
    mo_cut->store_pull_metadata( it_files = lt_files iv_branch = 'main' ).
    DATA(lo_compare) = CAST zif_abgagt_source_compare(
      cl_abap_testdouble=>create( 'ZIF_ABGAGT_SOURCE_COMPARE' ) ).
    DATA(ls_source) = VALUE zif_abgagt_source_compare=>ty_source( comparable_source = `same` ).
    cl_abap_testdouble=>configure_call( lo_compare )->returning( ls_source ).
    lo_compare->prepare( iv_obj_type = 'CLAS' iv_source = `before` ).
    cl_abap_testdouble=>configure_call( lo_compare )->returning( ls_source ).
    lo_compare->prepare( iv_obj_type = 'CLAS' iv_source = `after` ).
    mo_cut = NEW zcl_abgagt_conflict_detector( io_source_compare = lo_compare ).
    cl_abap_unit_assert=>assert_initial(
      mo_cut->check_conflicts( it_files = lt_files iv_branch = 'main' ) ).
  ENDMETHOD.

  METHOD comparison_failure_aborts.
    DATA(lt_files) = VALUE zif_abgagt_conflict_detector=>ty_file_entries(
      ( obj_type = 'CLAS' obj_name = 'ZCL_SYNC' content = `source` local_content = `source` ) ).
    mo_cut->store_pull_metadata( it_files = lt_files iv_branch = 'main' ).
    DATA(lo_compare) = CAST zif_abgagt_source_compare(
      cl_abap_testdouble=>create( 'ZIF_ABGAGT_SOURCE_COMPARE' ) ).
    cl_abap_testdouble=>configure_call( lo_compare )->raise_exception( NEW zcx_abapgit_exception( ) ).
    lo_compare->prepare( iv_obj_type = 'CLAS' iv_source = `source` ).
    mo_cut = NEW zcl_abgagt_conflict_detector( io_source_compare = lo_compare ).
    TRY.
        mo_cut->check_conflicts( it_files = lt_files iv_branch = 'main' ).
        cl_abap_unit_assert=>fail( 'Comparison failure must abort, not return empty conflicts' ).
      CATCH zcx_abapgit_exception.
    ENDTRY.
  ENDMETHOD.

  METHOD bdef_extra_blank_line.
    DATA(lt_files) = VALUE zif_abgagt_conflict_detector=>ty_file_entries(
      ( obj_type = 'BDEF' obj_name = 'ZE_SYNC'
        content = |managed;{ cl_abap_char_utilities=>newline }|
        local_content = |managed;{ cl_abap_char_utilities=>newline }{ cl_abap_char_utilities=>newline }| ) ).
    mo_cut->store_pull_metadata( it_files = lt_files iv_branch = 'main' ).
    DATA(lt_conflicts) = mo_cut->check_conflicts( it_files = lt_files iv_branch = 'main' ).
    cl_abap_unit_assert=>assert_equals( act = lines( lt_conflicts ) exp = 1 ).
    cl_abap_unit_assert=>assert_equals( act = lt_conflicts[ 1 ]-conflict_type exp = 'LOCAL_EDIT' ).
  ENDMETHOD.

  METHOD hmac_known_vector.
    cl_abap_unit_assert=>assert_equals(
      act = to_lower( mo_cut->calculate_sha( `abc` ) )
      exp = `09f8dc5bbc67b44aad101cea8a7b7824867e71a7` ).
  ENDMETHOD.

  METHOD long_prefix_differs.
    DATA(lv_prefix) = repeat( val = `a` occ = 100 ).
    cl_abap_unit_assert=>assert_differs(
      act = mo_cut->calculate_sha( |{ lv_prefix }x| )
      exp = mo_cut->calculate_sha( |{ lv_prefix }y| ) ).
  ENDMETHOD.

  METHOD hash_failure_aborts.
    TEST-INJECTION fingerprint.
      zcx_abapgit_exception=>raise( 'Injected crypto failure' ).
    END-TEST-INJECTION.
    TRY.
        mo_cut->calculate_sha( `source` ).
        cl_abap_unit_assert=>fail( 'Hash failure must not return a weak fingerprint' ).
      CATCH zcx_abapgit_exception INTO DATA(lx_hash).
        cl_abap_unit_assert=>assert_char_cp(
          act = lx_hash->get_text( ) exp = '*Cannot fingerprint source*Injected crypto failure*' ).
    ENDTRY.
  ENDMETHOD.

  METHOD first_pull_hash_failure.
    TEST-INJECTION fingerprint.
      zcx_abapgit_exception=>raise( 'Injected crypto failure' ).
    END-TEST-INJECTION.
    DATA(lt_files) = VALUE zif_abgagt_conflict_detector=>ty_file_entries(
      ( obj_type = 'CLAS' obj_name = 'ZCL_FIRST' content = `source` ) ).
    TRY.
        mo_cut->check_conflicts( it_files = lt_files iv_branch = 'main' ).
        cl_abap_unit_assert=>fail( 'First-pull hash failure must abort before import' ).
      CATCH zcx_abapgit_exception INTO DATA(lx_hash).
        cl_abap_unit_assert=>assert_char_cp(
          act = lx_hash->get_text( ) exp = '*Cannot fingerprint source*Injected crypto failure*' ).
    ENDTRY.
  ENDMETHOD.

  METHOD invalid_hash_aborts.
    TEST-INJECTION fingerprint.
      lv_hash = 'sha_6_source'.
    END-TEST-INJECTION.
    TRY.
        mo_cut->calculate_sha( `source` ).
        cl_abap_unit_assert=>fail( 'Malformed hash output must abort' ).
      CATCH zcx_abapgit_exception INTO DATA(lx_hash).
        cl_abap_unit_assert=>assert_char_cp(
          act = lx_hash->get_text( ) exp = '*Invalid HMAC-SHA1 fingerprint result*' ).
    ENDTRY.
  ENDMETHOD.

  METHOD untrusted_baseline_aborts.
    check_untrusted_baseline( iv_hash = `sha_6_source` iv_kind = `legacy fallback` ).
    check_untrusted_baseline( iv_hash = `` iv_kind = `empty` ).
    check_untrusted_baseline( iv_hash = `malformed` iv_kind = `malformed` ).
  ENDMETHOD.

  METHOD check_untrusted_baseline.
    go_env->clear_doubles( ).
    DATA lt_meta TYPE STANDARD TABLE OF zabgagt_obj_meta WITH EMPTY KEY.
    lt_meta = VALUE #( ( obj_type = 'CLAS' obj_name = 'ZCL_TEST' last_git_sha = iv_hash
                        last_branch = 'main' last_pulled_at = CONV #( '20261220010000' ) ) ).
    go_env->insert_test_data( lt_meta ).
    DATA(lt_files) = VALUE zif_abgagt_conflict_detector=>ty_file_entries(
      ( obj_type = 'CLAS' obj_name = 'ZCL_TEST' content = `source` local_content = `source` ) ).
    TRY.
        mo_cut->check_conflicts( it_files = lt_files iv_branch = 'main' ).
        cl_abap_unit_assert=>fail( 'An untrusted baseline must abort even an idempotent pull' ).
      CATCH zcx_abapgit_exception INTO DATA(lx_baseline).
        DATA(lv_message) = lx_baseline->get_text( ).
        cl_abap_unit_assert=>assert_char_cp(
          act = lv_message exp = |*Untrusted conflict baseline*ZCL_TEST ({ iv_kind })*| ).
        cl_abap_unit_assert=>assert_char_cp( act = lv_message exp = '*cannot verify local edits*No import.*' ).
        cl_abap_unit_assert=>assert_char_cp( act = lv_message exp = '*approve file-scoped --conflict-mode ignore.*' ).
    ENDTRY.
    SELECT SINGLE last_git_sha, last_branch, last_pulled_at FROM zabgagt_obj_meta
      WHERE obj_type = 'CLAS' AND obj_name = 'ZCL_TEST' INTO @DATA(ls_after).
    cl_abap_unit_assert=>assert_equals( act = ls_after-last_git_sha exp = lt_meta[ 1 ]-last_git_sha ).
    cl_abap_unit_assert=>assert_equals( act = ls_after-last_branch exp = lt_meta[ 1 ]-last_branch ).
    cl_abap_unit_assert=>assert_equals( act = ls_after-last_pulled_at exp = lt_meta[ 1 ]-last_pulled_at ).
  ENDMETHOD.

  METHOD baseline_guidance_length.
    DATA(lv_name) = CONV tadir-obj_name( repeat( val = `Z` occ = 40 ) ).
    DATA lt_meta TYPE STANDARD TABLE OF zabgagt_obj_meta WITH EMPTY KEY.
    lt_meta = VALUE #( ( obj_type = 'PROG' obj_name = lv_name last_git_sha = 'sha_6_source' ) ).
    go_env->insert_test_data( lt_meta ).
    TRY.
        mo_cut->check_conflicts( it_files = VALUE #( ( obj_type = 'PROG' obj_name = lv_name
          content = `source` local_content = `source` ) ) iv_branch = 'main' ).
        cl_abap_unit_assert=>fail( 'An untrusted baseline must abort' ).
      CATCH zcx_abapgit_exception INTO DATA(lx_error).
        DATA(lv_message) = lx_error->get_text( ).
        cl_abap_unit_assert=>assert_true( act = xsdbool( strlen( lv_message ) <= 200 ) ).
        cl_abap_unit_assert=>assert_char_cp( act = lv_message exp = |*{ lv_name } (legacy fallback)*| ).
        cl_abap_unit_assert=>assert_char_cp( act = lv_message exp = '*approve file-scoped --conflict-mode ignore.*' ).
    ENDTRY.
  ENDMETHOD.

  METHOD recovery_requires_success.
    TEST-INJECTION fingerprint.
      IF iv_content = `bad`.
        zcx_abapgit_exception=>raise( 'Injected crypto failure' ).
      ENDIF.
      lv_hash = '0123456789012345678901234567890123456789'.
    END-TEST-INJECTION.
    DATA lt_meta TYPE STANDARD TABLE OF zabgagt_obj_meta WITH EMPTY KEY.
    lt_meta = VALUE #( ( obj_type = 'CLAS' obj_name = 'ZCL_TEST' last_git_sha = 'sha_6_source'
                        last_branch = 'old' last_pulled_at = CONV #( '20261220010000' ) ) ).
    go_env->insert_test_data( lt_meta ).
    DATA(lt_files) = VALUE zif_abgagt_conflict_detector=>ty_file_entries(
      ( obj_type = 'CLAS' obj_name = 'ZCL_TEST' content = `good` )
      ( obj_type = 'CLAS' obj_name = 'ZCL_SECOND' content = `bad` ) ).
    TRY.
        mo_cut->store_pull_metadata( it_files = lt_files iv_branch = 'main' ).
        cl_abap_unit_assert=>fail( 'Failed metadata batch must not refresh the legacy baseline' ).
      CATCH zcx_abapgit_exception.
    ENDTRY.
    SELECT COUNT( * ) FROM zabgagt_obj_meta INTO @DATA(lv_count).
    cl_abap_unit_assert=>assert_equals( act = lv_count exp = 1 ).
    SELECT SINGLE last_git_sha, last_branch, last_pulled_at FROM zabgagt_obj_meta
      WHERE obj_type = 'CLAS' AND obj_name = 'ZCL_TEST' INTO @DATA(ls_after).
    cl_abap_unit_assert=>assert_equals( act = ls_after-last_git_sha exp = lt_meta[ 1 ]-last_git_sha ).
    cl_abap_unit_assert=>assert_equals( act = ls_after-last_branch exp = lt_meta[ 1 ]-last_branch ).
    cl_abap_unit_assert=>assert_equals( act = ls_after-last_pulled_at exp = lt_meta[ 1 ]-last_pulled_at ).
    DELETE lt_files INDEX 2.
    mo_cut->store_pull_metadata( it_files = lt_files iv_branch = 'main' ).
    SELECT SINGLE last_git_sha, last_branch FROM zabgagt_obj_meta
      WHERE obj_type = 'CLAS' AND obj_name = 'ZCL_TEST' INTO @DATA(ls_refreshed).
    cl_abap_unit_assert=>assert_equals( act = ls_refreshed-last_git_sha exp = '0123456789012345678901234567890123456789' ).
    cl_abap_unit_assert=>assert_equals( act = ls_refreshed-last_branch exp = 'main' ).
  ENDMETHOD.

  METHOD same_user_edit_protected.
    DATA(lt_files) = VALUE zif_abgagt_conflict_detector=>ty_file_entries(
      ( obj_type = 'CLAS' obj_name = 'ZCL_TEST' content = `old` local_content = `old` ) ).
    mo_cut->store_pull_metadata( it_files = lt_files iv_branch = 'main' ).
    lt_files[ 1 ]-content = `new in Git`.
    lt_files[ 1 ]-local_content = `my local edit`.
    DATA(lt_conflicts) = mo_cut->check_conflicts( it_files = lt_files iv_branch = 'feature/work' ).
    cl_abap_unit_assert=>assert_equals( act = lines( lt_conflicts ) exp = 1 ).
    cl_abap_unit_assert=>assert_equals( act = lt_conflicts[ 1 ]-conflict_type exp = 'SYSTEM_EDIT' ).
    cl_abap_unit_assert=>assert_initial( lt_conflicts[ 1 ]-sys_changed_by ).
    cl_abap_unit_assert=>assert_initial( lt_conflicts[ 1 ]-sys_changed_at ).
  ENDMETHOD.

  METHOD hash_failure_preserves_batch.
    TEST-INJECTION fingerprint.
      IF iv_content = `bad`.
        zcx_abapgit_exception=>raise( 'Injected crypto failure' ).
      ENDIF.
      lv_hash = '0123456789012345678901234567890123456789'.
    END-TEST-INJECTION.
    DATA(lt_files) = VALUE zif_abgagt_conflict_detector=>ty_file_entries(
      ( obj_type = 'CLAS' obj_name = 'ZCL_FIRST' content = `good` )
      ( obj_type = 'CLAS' obj_name = 'ZCL_SECOND' content = `bad` ) ).
    TRY.
        mo_cut->store_pull_metadata( it_files = lt_files iv_branch = 'main' ).
        cl_abap_unit_assert=>fail( 'Hash failure must abort metadata storage' ).
      CATCH zcx_abapgit_exception.
    ENDTRY.
    SELECT COUNT( * ) FROM zabgagt_obj_meta INTO @DATA(lv_count).
    cl_abap_unit_assert=>assert_equals( act = lv_count exp = 0 ).
  ENDMETHOD.

  "-------------------------------------------------------------------
  " Helpers
  "-------------------------------------------------------------------
  METHOD make_file.
    rs_file-obj_type      = iv_obj_type.
    rs_file-obj_name      = iv_obj_name.
    rs_file-content       = iv_content.
    rs_file-local_content = iv_local_content.
  ENDMETHOD.

  METHOD make_meta_row.
    rs_row-obj_type        = iv_obj_type.
    rs_row-obj_name        = iv_obj_name.
    rs_row-last_git_sha    = iv_git_sha.
    rs_row-last_branch     = iv_branch.
    rs_row-sys_changed_at  = iv_sys_ts.
    rs_row-last_pulled_by  = iv_last_pulled_by.
  ENDMETHOD.

ENDCLASS.
