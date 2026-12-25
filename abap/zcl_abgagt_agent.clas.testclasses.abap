*"* use this source file for your test class implementation
*"* local test class

"----------------------------------------------------------------------
" Local log double — implements zif_abapgit_log with configurable state
"----------------------------------------------------------------------
CLASS ltcl_log_double DEFINITION FOR TESTING.
  PUBLIC SECTION.
    INTERFACES zif_abapgit_log.
    DATA mv_status   TYPE sy-msgty.
    DATA mt_messages TYPE zif_abapgit_log=>ty_log_outs.
ENDCLASS.

CLASS ltcl_log_double IMPLEMENTATION.
  METHOD zif_abapgit_log~get_status.
    rv_status = mv_status.
  ENDMETHOD.
  METHOD zif_abapgit_log~get_messages.
    rt_msg = mt_messages.
  ENDMETHOD.
  METHOD zif_abapgit_log~add.
  ENDMETHOD.
  METHOD zif_abapgit_log~add_exception.
  ENDMETHOD.
  METHOD zif_abapgit_log~add_error.
  ENDMETHOD.
  METHOD zif_abapgit_log~add_warning.
  ENDMETHOD.
  METHOD zif_abapgit_log~add_info.
  ENDMETHOD.
  METHOD zif_abapgit_log~add_success.
  ENDMETHOD.
  METHOD zif_abapgit_log~count.
  ENDMETHOD.
  METHOD zif_abapgit_log~clear.
  ENDMETHOD.
  METHOD zif_abapgit_log~merge_with.
  ENDMETHOD.
  METHOD zif_abapgit_log~set_title.
  ENDMETHOD.
  METHOD zif_abapgit_log~get_title.
  ENDMETHOD.
  METHOD zif_abapgit_log~clone.
  ENDMETHOD.
  METHOD zif_abapgit_log~get_item_status.
  ENDMETHOD.
  METHOD zif_abapgit_log~get_log_level.
  ENDMETHOD.
ENDCLASS.

"----------------------------------------------------------------------
" Alias-based repo double — mimics ZCL_ABAPGIT_REPO_ONLINE where
" DESERIALIZE / DESERIALIZE_CHECKS are exposed via ALIASES.
" This is the production pattern that triggered the RTTI bug:
"   methods[ name = 'DESERIALIZE' ]-parameters is EMPTY for aliases;
"   the fixed code checks ZIF_ABAPGIT_REPO~DESERIALIZE instead.
"----------------------------------------------------------------------
CLASS ltcl_repo_with_aliases DEFINITION FOR TESTING.
  PUBLIC SECTION.
    INTERFACES zif_abapgit_repo.
    " Declare aliases exactly as production code does
    ALIASES deserialize
      FOR zif_abapgit_repo~deserialize.
    ALIASES deserialize_checks
      FOR zif_abapgit_repo~deserialize_checks.
    ALIASES get_log
      FOR zif_abapgit_repo~get_log.
    ALIASES create_new_log
      FOR zif_abapgit_repo~create_new_log.
    " Configurable log double returned by get_log / create_new_log
    DATA mo_log TYPE REF TO ltcl_log_double.
ENDCLASS.

CLASS ltcl_repo_with_aliases IMPLEMENTATION.
  METHOD zif_abapgit_repo~get_log.
    ri_log = mo_log.
  ENDMETHOD.
  METHOD zif_abapgit_repo~create_new_log.
    ri_log = mo_log.
  ENDMETHOD.
  METHOD zif_abapgit_repo~deserialize_checks.
    rs_checks = VALUE #( ).
  ENDMETHOD.
  METHOD zif_abapgit_repo~deserialize.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_key.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_name.
  ENDMETHOD.
  METHOD zif_abapgit_repo~is_offline.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_package.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_local_settings.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_tadir_objects.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_files_local_filtered.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_files_local.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_files_remote.
  ENDMETHOD.
  METHOD zif_abapgit_repo~refresh.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_dot_abapgit.
  ENDMETHOD.
  METHOD zif_abapgit_repo~set_dot_abapgit.
  ENDMETHOD.
  METHOD zif_abapgit_repo~find_remote_dot_abapgit.
  ENDMETHOD.
  METHOD zif_abapgit_repo~checksums.
  ENDMETHOD.
  METHOD zif_abapgit_repo~has_remote_source.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_dot_apack.
  ENDMETHOD.
  METHOD zif_abapgit_repo~delete_checks.
  ENDMETHOD.
  METHOD zif_abapgit_repo~set_files_remote.
  ENDMETHOD.
  METHOD zif_abapgit_repo~set_local_settings.
  ENDMETHOD.
  METHOD zif_abapgit_repo~switch_repo_type.
  ENDMETHOD.
  METHOD zif_abapgit_repo~refresh_local_object.
  ENDMETHOD.
  METHOD zif_abapgit_repo~refresh_local_objects.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_data_config.
  ENDMETHOD.
  METHOD zif_abapgit_repo~bind_listener.
  ENDMETHOD.
ENDCLASS.

"----------------------------------------------------------------------
" RTTI provider mock — returns a pre-configured cl_abap_objectdescr.
" Inject into ZCL_ABGAGT_AGENT via io_rtti to control which descriptor
" filter_param_available() sees without depending on the real class type.
"----------------------------------------------------------------------
CLASS ltcl_rtti_mock DEFINITION FOR TESTING.
  PUBLIC SECTION.
    INTERFACES zif_abgagt_rtti_provider.
    DATA mo_desc       TYPE REF TO cl_abap_objectdescr.
    DATA mo_class_desc TYPE REF TO cl_abap_classdescr.
ENDCLASS.

CLASS ltcl_rtti_mock IMPLEMENTATION.
  METHOD zif_abgagt_rtti_provider~describe_object.
    ro_desc = mo_desc.
  ENDMETHOD.
  METHOD zif_abgagt_rtti_provider~describe_class.
    ro_desc = mo_class_desc.
  ENDMETHOD.
ENDCLASS.

"----------------------------------------------------------------------
" Conflict-detector spy — records calls to store_pull_metadata so tests
" can assert it was invoked with the correct file entries.
"----------------------------------------------------------------------
CLASS ltcl_det_spy DEFINITION FOR TESTING.
  PUBLIC SECTION.
    INTERFACES zif_abgagt_conflict_detector.
    " Captured arguments of last store_pull_metadata call
    DATA mt_stored_files  TYPE zif_abgagt_conflict_detector=>ty_file_entries.
    DATA mv_stored_branch TYPE string.
    DATA mv_store_called  TYPE abap_bool.
ENDCLASS.

CLASS ltcl_det_spy IMPLEMENTATION.
  METHOD zif_abgagt_conflict_detector~store_pull_metadata.
    mv_store_called = abap_true.
    mt_stored_files = it_files.
    mv_stored_branch = iv_branch.
  ENDMETHOD.
  METHOD zif_abgagt_conflict_detector~check_conflicts.
    " No conflicts by default
  ENDMETHOD.
  METHOD zif_abgagt_conflict_detector~get_conflict_report.
  ENDMETHOD.
  METHOD zif_abgagt_conflict_detector~calculate_sha.
    rv_sha = 'test_sha'.
  ENDMETHOD.
ENDCLASS.

"----------------------------------------------------------------------
" Repo double for local-read-failure test.
" get_files_remote returns a configured file list.
" get_files_local always raises zcx_abapgit_exception.
" All other methods have stub implementations.
"----------------------------------------------------------------------
CLASS ltcl_repo_local_fails DEFINITION FOR TESTING.
  PUBLIC SECTION.
    INTERFACES zif_abapgit_repo.
    DATA mo_log    TYPE REF TO ltcl_log_double.
    DATA mt_remote TYPE zif_abapgit_git_definitions=>ty_files_tt.
    DATA mv_deserialize_called TYPE abap_bool.
ENDCLASS.

CLASS ltcl_repo_local_fails IMPLEMENTATION.
  METHOD zif_abapgit_repo~get_log.
    ri_log = mo_log.
  ENDMETHOD.
  METHOD zif_abapgit_repo~create_new_log.
    ri_log = mo_log.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_files_remote.
    rt_files = mt_remote.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_files_local.
    RAISE EXCEPTION TYPE zcx_abapgit_exception.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_files_local_filtered.
    RAISE EXCEPTION TYPE zcx_abapgit_exception.
  ENDMETHOD.
  METHOD zif_abapgit_repo~deserialize_checks.
    rs_checks = VALUE #( ).
  ENDMETHOD.
  METHOD zif_abapgit_repo~deserialize.
    mv_deserialize_called = abap_true.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_key.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_name.
  ENDMETHOD.
  METHOD zif_abapgit_repo~is_offline.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_package.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_local_settings.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_tadir_objects.
  ENDMETHOD.
  METHOD zif_abapgit_repo~refresh.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_dot_abapgit.
  ENDMETHOD.
  METHOD zif_abapgit_repo~set_dot_abapgit.
  ENDMETHOD.
  METHOD zif_abapgit_repo~find_remote_dot_abapgit.
  ENDMETHOD.
  METHOD zif_abapgit_repo~checksums.
  ENDMETHOD.
  METHOD zif_abapgit_repo~has_remote_source.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_dot_apack.
  ENDMETHOD.
  METHOD zif_abapgit_repo~delete_checks.
  ENDMETHOD.
  METHOD zif_abapgit_repo~set_files_remote.
  ENDMETHOD.
  METHOD zif_abapgit_repo~set_local_settings.
  ENDMETHOD.
  METHOD zif_abapgit_repo~switch_repo_type.
  ENDMETHOD.
  METHOD zif_abapgit_repo~refresh_local_object.
  ENDMETHOD.
  METHOD zif_abapgit_repo~refresh_local_objects.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_data_config.
  ENDMETHOD.
  METHOD zif_abapgit_repo~bind_listener.
  ENDMETHOD.
ENDCLASS.

"----------------------------------------------------------------------
" Repo spy — like ltcl_repo_local_fails but get_files_local succeeds
" and returns mt_local (ty_files_item_tt).  Used to test XML-only type
" content matching.
"----------------------------------------------------------------------
CLASS ltcl_repo_spy DEFINITION FOR TESTING.
  PUBLIC SECTION.
    INTERFACES zif_abapgit_repo.
    DATA mo_log    TYPE REF TO ltcl_log_double.
    DATA mt_remote TYPE zif_abapgit_git_definitions=>ty_files_tt.
    DATA mt_local  TYPE zif_abapgit_definitions=>ty_files_item_tt.
    DATA mv_deserialize_called TYPE abap_bool.
    DATA mv_remote_failure TYPE c LENGTH 1.
ENDCLASS.

CLASS ltcl_repo_spy IMPLEMENTATION.
  METHOD zif_abapgit_repo~get_log.
    ri_log = mo_log.
  ENDMETHOD.
  METHOD zif_abapgit_repo~create_new_log.
    ri_log = mo_log.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_files_remote.
    IF mv_remote_failure = 'A'.
      zcx_abapgit_exception=>raise( 'Remote source unavailable' ).
    ELSEIF mv_remote_failure = 'R'.
      RAISE EXCEPTION TYPE cx_sy_zerodivide.
    ENDIF.
    rt_files = mt_remote.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_files_local.
    rt_files = mt_local.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_files_local_filtered.
    rt_files = mt_local.
  ENDMETHOD.
  METHOD zif_abapgit_repo~deserialize_checks.
    rs_checks = VALUE #( ).
  ENDMETHOD.
  METHOD zif_abapgit_repo~deserialize.
    mv_deserialize_called = abap_true.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_key.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_name.
  ENDMETHOD.
  METHOD zif_abapgit_repo~is_offline.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_package.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_local_settings.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_tadir_objects.
  ENDMETHOD.
  METHOD zif_abapgit_repo~refresh.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_dot_abapgit.
  ENDMETHOD.
  METHOD zif_abapgit_repo~set_dot_abapgit.
  ENDMETHOD.
  METHOD zif_abapgit_repo~find_remote_dot_abapgit.
  ENDMETHOD.
  METHOD zif_abapgit_repo~checksums.
  ENDMETHOD.
  METHOD zif_abapgit_repo~has_remote_source.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_dot_apack.
  ENDMETHOD.
  METHOD zif_abapgit_repo~delete_checks.
  ENDMETHOD.
  METHOD zif_abapgit_repo~set_files_remote.
  ENDMETHOD.
  METHOD zif_abapgit_repo~set_local_settings.
  ENDMETHOD.
  METHOD zif_abapgit_repo~switch_repo_type.
  ENDMETHOD.
  METHOD zif_abapgit_repo~refresh_local_object.
  ENDMETHOD.
  METHOD zif_abapgit_repo~refresh_local_objects.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_data_config.
  ENDMETHOD.
  METHOD zif_abapgit_repo~bind_listener.
  ENDMETHOD.
ENDCLASS.

"----------------------------------------------------------------------
" File policy double: fails during remote validation
"----------------------------------------------------------------------
CLASS ltcl_source_policy_fails DEFINITION FINAL.
  PUBLIC SECTION.
    INTERFACES zif_abgagt_source_file_policy.
    DATA mv_validate_called TYPE abap_bool.
ENDCLASS.

CLASS ltcl_source_policy_fails IMPLEMENTATION.
  METHOD zif_abgagt_source_file_policy~accepts_source_extension.
    rv_accepted = abap_true.
  ENDMETHOD.
  METHOD zif_abgagt_source_file_policy~validate_remote.
    mv_validate_called = abap_true.
    zcx_abapgit_exception=>raise( iv_text = 'Policy rejected remote files' ).
  ENDMETHOD.
  METHOD zif_abgagt_source_file_policy~validate_local.
  ENDMETHOD.
  METHOD zif_abgagt_source_file_policy~handle_local_read_failure.
  ENDMETHOD.
  METHOD zif_abgagt_source_file_policy~handle_decode_failure.
  ENDMETHOD.
ENDCLASS.

"----------------------------------------------------------------------
" Main test class
"----------------------------------------------------------------------
CLASS ltcl_agent DEFINITION FOR TESTING DURATION SHORT RISK LEVEL HARMLESS.
  PRIVATE SECTION.
    DATA mo_cut  TYPE REF TO zcl_abgagt_agent.
    DATA mo_repo TYPE REF TO zif_abapgit_repo.
    DATA mo_det  TYPE REF TO zif_abgagt_conflict_detector.
    DATA mo_log  TYPE REF TO ltcl_log_double.

    METHODS setup RAISING zcx_abapgit_exception.

    " --- parse_file_to_object ---
    METHODS test_parse_file_class      FOR TESTING.
    METHODS test_parse_file_interface  FOR TESTING.
    METHODS test_parse_file_cds_view   FOR TESTING.
    METHODS test_parse_file_with_path  FOR TESTING.
    METHODS test_parse_file_invalid    FOR TESTING.

    " --- pull ---
    METHODS test_pull_no_url           FOR TESTING RAISING zcx_abapgit_exception.
    METHODS test_pull_success          FOR TESTING RAISING zcx_abapgit_exception.
    METHODS test_pull_with_errors      FOR TESTING RAISING zcx_abapgit_exception.
    METHODS test_pull_activated_objs   FOR TESTING RAISING zcx_abapgit_exception.
    METHODS test_pull_failed_objects   FOR TESTING RAISING zcx_abapgit_exception.
    METHODS test_pull_transport        FOR TESTING RAISING zcx_abapgit_exception.
    METHODS test_pull_conflict_ignored FOR TESTING RAISING zcx_abapgit_exception.
    METHODS test_file_policy_delegation FOR TESTING RAISING zcx_abapgit_exception.
    METHODS partial_meta_success FOR TESTING RAISING zcx_abapgit_exception.
    METHODS partial_meta_ambiguous FOR TESTING RAISING zcx_abapgit_exception.
    METHODS partial_meta_failed_only FOR TESTING RAISING zcx_abapgit_exception.
    METHODS partial_meta_unknown FOR TESTING RAISING zcx_abapgit_exception.
    METHODS full_meta_success FOR TESTING RAISING zcx_abapgit_exception.
    METHODS intf_source_precedence FOR TESTING RAISING zcx_abapgit_exception.
    METHODS check_metadata_checkpoint
      IMPORTING it_messages TYPE zif_abapgit_log=>ty_log_outs
                iv_expected_count TYPE i
                iv_status TYPE sy-msgty DEFAULT 'E'
      RAISING zcx_abapgit_exception.

    " --- RTTI alias parameter detection ---
    METHODS test_rtti_alias_filter_param FOR TESTING.
    METHODS test_pull_alias_repo_filter  FOR TESTING RAISING zcx_abapgit_exception.

    " --- get_repo_status ---
    METHODS test_get_repo_status_found FOR TESTING.

    " Failed conflict-source reads must not import or checkpoint.
    METHODS local_read_failure_stops FOR TESTING RAISING zcx_abapgit_exception.
    METHODS remote_read_failure_stops FOR TESTING RAISING zcx_abapgit_exception.

    " --- XML-only types in build_file_entries_from_remote ---
    METHODS test_xml_tabl_in_entries   FOR TESTING RAISING zcx_abapgit_exception.
    METHODS test_xml_dtel_in_entries   FOR TESTING RAISING zcx_abapgit_exception.
    METHODS test_abapgit_xml_excluded  FOR TESTING RAISING zcx_abapgit_exception.
    METHODS test_xml_local_content     FOR TESTING RAISING zcx_abapgit_exception.
ENDCLASS.

CLASS ltcl_agent IMPLEMENTATION.

  METHOD setup.
    mo_log = NEW ltcl_log_double( ).
    mo_log->mv_status = zif_abapgit_log=>c_status-ok.

    mo_repo ?= cl_abap_testdouble=>create( 'ZIF_ABAPGIT_REPO' ).
    mo_det  ?= cl_abap_testdouble=>create( 'ZIF_ABGAGT_CONFLICT_DETECTOR' ).

    " Default: get_log / create_new_log return mo_log
    cl_abap_testdouble=>configure_call( mo_repo )->returning( mo_log ).
    mo_repo->get_log( ).
    cl_abap_testdouble=>configure_call( mo_repo )->returning( mo_log ).
    mo_repo->create_new_log( ).

    " Default: no conflicts
    DATA lt_empty TYPE zif_abgagt_conflict_detector=>ty_conflicts.
    cl_abap_testdouble=>configure_call( mo_det )->returning( lt_empty ).
    mo_det->check_conflicts( it_files = VALUE #( ) iv_branch = '' ).

    mo_cut = NEW zcl_abgagt_agent(
      io_repo              = mo_repo
      io_conflict_detector = mo_det ).
  ENDMETHOD.

  "--------------------------------------------------------------------
  " parse_file_to_object — class file
  "--------------------------------------------------------------------
  METHOD test_parse_file_class.
    DATA lv_type TYPE string.
    DATA lv_name TYPE string.

    zcl_abgagt_util=>get_instance( )->parse_file_to_object(
      EXPORTING iv_file     = 'zcl_my_class.clas.abap'
      IMPORTING ev_obj_type = lv_type
                ev_obj_name = lv_name ).

    cl_abap_unit_assert=>assert_equals(
      act = lv_type exp = 'CLAS'
      msg = 'Object type must be CLAS' ).
    cl_abap_unit_assert=>assert_equals(
      act = lv_name exp = 'ZCL_MY_CLASS'
      msg = 'Object name must be ZCL_MY_CLASS' ).
  ENDMETHOD.

  "--------------------------------------------------------------------
  " parse_file_to_object — interface file
  "--------------------------------------------------------------------
  METHOD test_parse_file_interface.
    DATA lv_type TYPE string.
    DATA lv_name TYPE string.

    zcl_abgagt_util=>get_instance( )->parse_file_to_object(
      EXPORTING iv_file     = 'zif_my_intf.intf.abap'
      IMPORTING ev_obj_type = lv_type
                ev_obj_name = lv_name ).

    cl_abap_unit_assert=>assert_equals(
      act = lv_type exp = 'INTF'
      msg = 'Object type must be INTF' ).
    cl_abap_unit_assert=>assert_equals(
      act = lv_name exp = 'ZIF_MY_INTF'
      msg = 'Object name must be ZIF_MY_INTF' ).
  ENDMETHOD.

  "--------------------------------------------------------------------
  " parse_file_to_object — CDS view (.asddls)
  "--------------------------------------------------------------------
  METHOD test_parse_file_cds_view.
    DATA lv_type TYPE string.
    DATA lv_name TYPE string.

    zcl_abgagt_util=>get_instance( )->parse_file_to_object(
      EXPORTING iv_file     = 'zc_my_view.ddls.asddls'
      IMPORTING ev_obj_type = lv_type
                ev_obj_name = lv_name ).

    cl_abap_unit_assert=>assert_equals(
      act = lv_type exp = 'DDLS'
      msg = 'Object type must be DDLS' ).
  ENDMETHOD.

  "--------------------------------------------------------------------
  " parse_file_to_object — path prefix is stripped
  "--------------------------------------------------------------------
  METHOD test_parse_file_with_path.
    DATA lv_type TYPE string.
    DATA lv_name TYPE string.

    zcl_abgagt_util=>get_instance( )->parse_file_to_object(
      EXPORTING iv_file     = 'src/zcl_foo.clas.abap'
      IMPORTING ev_obj_type = lv_type
                ev_obj_name = lv_name ).

    cl_abap_unit_assert=>assert_equals(
      act = lv_name exp = 'ZCL_FOO'
      msg = 'Path prefix must be stripped; name must be ZCL_FOO' ).
  ENDMETHOD.

  "--------------------------------------------------------------------
  " parse_file_to_object — invalid extension → exports are initial
  "--------------------------------------------------------------------
  METHOD test_parse_file_invalid.
    DATA lv_type TYPE string.
    DATA lv_name TYPE string.

    zcl_abgagt_util=>get_instance( )->parse_file_to_object(
      EXPORTING iv_file     = 'invalid.xyz'
      IMPORTING ev_obj_type = lv_type
                ev_obj_name = lv_name ).

    cl_abap_unit_assert=>assert_initial(
      act = lv_type msg = 'Type must be initial for invalid file' ).
    cl_abap_unit_assert=>assert_initial(
      act = lv_name msg = 'Name must be initial for invalid file' ).
  ENDMETHOD.

  "--------------------------------------------------------------------
  " pull — empty URL returns failure immediately
  "--------------------------------------------------------------------
  METHOD test_pull_no_url.
    DATA(ls_result) = mo_cut->zif_abgagt_agent~pull(
      iv_url = '' ).

    cl_abap_unit_assert=>assert_false(
      act = ls_result-success
      msg = 'Pull with empty URL must fail' ).
    cl_abap_unit_assert=>assert_char_cp(
      act = ls_result-message exp = '*URL is required*'
      msg = 'Error message must mention URL' ).
  ENDMETHOD.

  "--------------------------------------------------------------------
  " pull — repo injected, log ok → success
  "--------------------------------------------------------------------
  METHOD test_pull_success.
    DATA ls_check TYPE zif_abapgit_definitions=>ty_deserialize_checks.
    cl_abap_testdouble=>configure_call( mo_repo )->returning( ls_check ).
    mo_repo->deserialize_checks( ).

    DATA(ls_result) = mo_cut->zif_abgagt_agent~pull(
      iv_url = 'https://example.com/repo.git' ).

    cl_abap_unit_assert=>assert_true(
      act = ls_result-success
      msg = 'Pull must succeed when log has no errors' ).
    cl_abap_unit_assert=>assert_char_cp(
      act = ls_result-message exp = '*Pull completed successfully*'
      msg = 'Success message expected' ).
  ENDMETHOD.

  "--------------------------------------------------------------------
  " pull — log reports error → success = false, error_detail populated
  "--------------------------------------------------------------------
  METHOD test_pull_with_errors.
    mo_log->mv_status = zif_abapgit_log=>c_status-error.
    DATA ls_msg TYPE zif_abapgit_log=>ty_log_out.
    ls_msg-type = 'E'.
    ls_msg-text = 'Syntax error in class'.
    APPEND ls_msg TO mo_log->mt_messages.

    DATA ls_check TYPE zif_abapgit_definitions=>ty_deserialize_checks.
    cl_abap_testdouble=>configure_call( mo_repo )->returning( ls_check ).
    mo_repo->deserialize_checks( ).

    DATA(ls_result) = mo_cut->zif_abgagt_agent~pull(
      iv_url = 'https://example.com/repo.git' ).

    cl_abap_unit_assert=>assert_false(
      act = ls_result-success
      msg = 'Pull must fail when log contains errors' ).
    cl_abap_unit_assert=>assert_char_cp(
      act = ls_result-error_detail exp = '*Syntax error in class*'
      msg = 'Error detail must contain log message text' ).
  ENDMETHOD.

  "--------------------------------------------------------------------
  " pull — S log entry with obj_type/obj_name → activated_count = 1
  "--------------------------------------------------------------------
  METHOD test_pull_activated_objs.
    DATA ls_msg TYPE zif_abapgit_log=>ty_log_out.
    ls_msg-type     = 'S'.
    ls_msg-text     = 'Activated'.
    ls_msg-obj_type = 'CLAS'.
    ls_msg-obj_name = 'ZCL_MY_CLASS'.
    APPEND ls_msg TO mo_log->mt_messages.

    DATA ls_check TYPE zif_abapgit_definitions=>ty_deserialize_checks.
    cl_abap_testdouble=>configure_call( mo_repo )->returning( ls_check ).
    mo_repo->deserialize_checks( ).

    DATA(ls_result) = mo_cut->zif_abgagt_agent~pull(
      iv_url = 'https://example.com/repo.git' ).

    cl_abap_unit_assert=>assert_equals(
      act = ls_result-activated_count exp = 1
      msg = 'activated_count must be 1' ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_result-activated_objects[ 1 ]-obj_type exp = 'CLAS'
      msg = 'Activated object type must be CLAS' ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_result-activated_objects[ 1 ]-obj_name exp = 'ZCL_MY_CLASS'
      msg = 'Activated object name must be ZCL_MY_CLASS' ).
  ENDMETHOD.

  "--------------------------------------------------------------------
  " pull — E log entry with obj_type/obj_name → failed_count = 1
  "--------------------------------------------------------------------
  METHOD test_pull_failed_objects.
    mo_log->mv_status = zif_abapgit_log=>c_status-error.
    DATA ls_msg TYPE zif_abapgit_log=>ty_log_out.
    ls_msg-type     = 'E'.
    ls_msg-text     = 'Activation failed'.
    ls_msg-obj_type = 'CLAS'.
    ls_msg-obj_name = 'ZCL_BAD'.
    APPEND ls_msg TO mo_log->mt_messages.

    DATA ls_check TYPE zif_abapgit_definitions=>ty_deserialize_checks.
    cl_abap_testdouble=>configure_call( mo_repo )->returning( ls_check ).
    mo_repo->deserialize_checks( ).

    DATA(ls_result) = mo_cut->zif_abgagt_agent~pull(
      iv_url = 'https://example.com/repo.git' ).

    cl_abap_unit_assert=>assert_equals(
      act = ls_result-failed_count exp = 1
      msg = 'failed_count must be 1' ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_result-failed_objects[ 1 ]-obj_name exp = 'ZCL_BAD'
      msg = 'Failed object name must be ZCL_BAD' ).
  ENDMETHOD.

  "--------------------------------------------------------------------
  " pull — transport request is echoed back in result
  "--------------------------------------------------------------------
  METHOD test_pull_transport.
    DATA ls_check TYPE zif_abapgit_definitions=>ty_deserialize_checks.
    cl_abap_testdouble=>configure_call( mo_repo )->returning( ls_check ).
    mo_repo->deserialize_checks( ).

    DATA(ls_result) = mo_cut->zif_abgagt_agent~pull(
      iv_url               = 'https://example.com/repo.git'
      iv_transport_request = 'DEVK900001' ).

    cl_abap_unit_assert=>assert_equals(
      act = ls_result-transport_request exp = 'DEVK900001'
      msg = 'Transport request must be echoed in result' ).
  ENDMETHOD.

  "--------------------------------------------------------------------
  " pull — conflict detected but mode = 'ignore' → pull proceeds, success
  "--------------------------------------------------------------------
  METHOD test_pull_conflict_ignored.
    DATA lt_conflicts TYPE zif_abgagt_conflict_detector=>ty_conflicts.
    DATA ls_conflict  TYPE zif_abgagt_conflict_detector=>ty_conflict.
    ls_conflict-obj_type      = 'CLAS'.
    ls_conflict-obj_name      = 'ZCL_CONFLICTED'.
    ls_conflict-conflict_type = 'SYSTEM_EDIT'.
    APPEND ls_conflict TO lt_conflicts.

    " Override default (empty) conflict return to return a real conflict
    cl_abap_testdouble=>configure_call( mo_det )->returning( lt_conflicts ).
    mo_det->check_conflicts( it_files = VALUE #( ) iv_branch = '' ).

    DATA ls_check TYPE zif_abapgit_definitions=>ty_deserialize_checks.
    cl_abap_testdouble=>configure_call( mo_repo )->returning( ls_check ).
    mo_repo->deserialize_checks( ).

    DATA(ls_result) = mo_cut->zif_abgagt_agent~pull(
      iv_url           = 'https://example.com/repo.git'
      iv_conflict_mode = 'ignore' ).

    cl_abap_unit_assert=>assert_true(
      act = ls_result-success
      msg = 'Pull must succeed when conflict_mode = ignore' ).
  ENDMETHOD.

  "--------------------------------------------------------------------
  " get_repo_status — repo injected → 'Found'
  "--------------------------------------------------------------------
  METHOD test_get_repo_status_found.
    DATA(lv_status) = mo_cut->zif_abgagt_agent~get_repo_status(
      iv_url = 'https://example.com/repo.git' ).

    cl_abap_unit_assert=>assert_equals(
      act = lv_status exp = 'Found'
      msg = 'Status must be Found when repo is injected' ).
  ENDMETHOD.

  "--------------------------------------------------------------------
  " RTTI alias detection — verifies filter_param_available() logic.
  "
  " Confirms that ZIF_ABAPGIT_REPO~DESERIALIZE exposes II_OBJ_FILTER
  " in the RTTI of ltcl_repo_with_aliases (which uses ALIASES just
  " like the production ZCL_ABAPGIT_REPO_ONLINE does), and that the
  " alias entry DESERIALIZE also appears in the methods table.
  "--------------------------------------------------------------------
  METHOD test_rtti_alias_filter_param.
    DATA lo_alias_repo TYPE REF TO ltcl_repo_with_aliases.
    lo_alias_repo = NEW ltcl_repo_with_aliases( ).

    DATA(lo_descr) = CAST cl_abap_objectdescr(
                       cl_abap_typedescr=>describe_by_object_ref( lo_alias_repo ) ).

    " The interface-prefixed name MUST have II_OBJ_FILTER — this is
    " what filter_param_available() checks.
    DATA(lv_prefixed_has_filter) = xsdbool(
      line_exists(
        lo_descr->methods[
          name = 'ZIF_ABAPGIT_REPO~DESERIALIZE' ]-parameters[
          name = 'II_OBJ_FILTER' ] ) ).

    cl_abap_unit_assert=>assert_true(
      act = lv_prefixed_has_filter
      msg = 'ZIF_ABAPGIT_REPO~DESERIALIZE must expose II_OBJ_FILTER in RTTI' ).

    " The alias entry itself MUST appear in the methods table
    cl_abap_unit_assert=>assert_true(
      act = xsdbool( line_exists(
              lo_descr->methods[ name = 'DESERIALIZE' ] ) )
      msg = 'Alias DESERIALIZE must appear in the methods table' ).
  ENDMETHOD.

  "--------------------------------------------------------------------
  " End-to-end pull with alias-based repo — verifies filtered path.
  "
  " filter_param_available() calls describe_by_object_ref( mo_repo )
  " directly. By injecting ltcl_repo_with_aliases as io_repo, the
  " RTTI check sees the real descriptor of the alias-based class and
  " detects II_OBJ_FILTER on ZIF_ABAPGIT_REPO~DESERIALIZE — taking
  " the filtered dynamic CALL METHOD path.
  "--------------------------------------------------------------------
  METHOD test_pull_alias_repo_filter.
    DATA lo_alias_log TYPE REF TO ltcl_log_double.
    lo_alias_log = NEW ltcl_log_double( ).
    lo_alias_log->mv_status = zif_abapgit_log=>c_status-ok.

    DATA lo_alias_repo TYPE REF TO ltcl_repo_with_aliases.
    lo_alias_repo = NEW ltcl_repo_with_aliases( ).
    lo_alias_repo->mo_log = lo_alias_log.

    " Wire RTTI mock with the real descriptor of the alias-based repo.
    " This simulates the production RTTI lookup (ZCL_ABAPGIT_REPO_ONLINE)
    " without depending on the actual installed abapGit version.
    DATA lo_rtti_mock TYPE REF TO ltcl_rtti_mock.
    lo_rtti_mock = NEW ltcl_rtti_mock( ).
    lo_rtti_mock->mo_desc = CAST cl_abap_objectdescr(
                              cl_abap_typedescr=>describe_by_object_ref( lo_alias_repo ) ).
    lo_rtti_mock->mo_class_desc = CAST cl_abap_classdescr(
                                    cl_abap_typedescr=>describe_by_name( 'ZCL_ABAPGIT_OBJECT_FILTER_OBJ' ) ).

    DATA lo_det TYPE REF TO zif_abgagt_conflict_detector.
    lo_det ?= cl_abap_testdouble=>create( 'ZIF_ABGAGT_CONFLICT_DETECTOR' ).
    DATA lt_no_conflicts TYPE zif_abgagt_conflict_detector=>ty_conflicts.
    cl_abap_testdouble=>configure_call( lo_det )->returning( lt_no_conflicts ).
    lo_det->check_conflicts( it_files = VALUE #( ) iv_branch = '' ).

    DATA lo_cut TYPE REF TO zcl_abgagt_agent.
    lo_cut = NEW zcl_abgagt_agent(
      io_repo              = lo_alias_repo
      io_conflict_detector = lo_det
      io_rtti              = lo_rtti_mock ).

    DATA(ls_result) = lo_cut->zif_abgagt_agent~pull(
      iv_url   = 'https://example.com/repo.git'
      it_files = VALUE string_table( ( `src/zcl_foo.clas.abap` ) ) ).

    cl_abap_unit_assert=>assert_true(
      act = ls_result-success
      msg = 'Pull via alias-based repo with --files must succeed' ).
  ENDMETHOD.

  "--------------------------------------------------------------------
  " store_pull_metadata is called even when get_files_local raises.
  "
  " Regression test for the bug where RETURN inside the CATCH block
  " discarded rt_entries, causing store_pull_metadata to be skipped
  " and ZABGAGT_OBJ_META (incl. DEVCLASS) to stay permanently stale.
  "
  " Setup:
  "   - get_files_remote returns one .clas.abap file
  "   - get_files_local raises zcx_abapgit_exception
  "   - deserialize_checks / pull succeed (log status OK)
  "
  " Expected: stop before deserialization and preserve the old checkpoint.
  "--------------------------------------------------------------------
  METHOD local_read_failure_stops.
    " A hand-written double avoids exception-queue ordering in repeated local reads.

    " Set up the manual repo double
    DATA lo_repo TYPE REF TO ltcl_repo_local_fails.
    lo_repo = NEW ltcl_repo_local_fails( ).
    lo_repo->mo_log = NEW ltcl_log_double( ).
    lo_repo->mo_log->mv_status = zif_abapgit_log=>c_status-ok.

    " One CLAS file in the remote
    DATA ls_remote TYPE zif_abapgit_git_definitions=>ty_file.
    ls_remote-path     = '/src/'.
    ls_remote-filename = 'zcl_meta_test.clas.abap'.
    ls_remote-data     = cl_abap_codepage=>convert_to( source = 'class source' codepage = 'UTF-8' ).
    APPEND ls_remote TO lo_repo->mt_remote.

    " No checkpoint may be advanced when the local source cannot be read.
    DATA lo_spy TYPE REF TO ltcl_det_spy.
    lo_spy = NEW ltcl_det_spy( ).

    DATA lo_cut TYPE REF TO zcl_abgagt_agent.
    lo_cut = NEW zcl_abgagt_agent(
      io_repo              = lo_repo
      io_conflict_detector = lo_spy ).

    DATA(ls_result) = lo_cut->zif_abgagt_agent~pull(
      iv_url = 'https://example.com/repo.git' ).

    cl_abap_unit_assert=>assert_false( ls_result-success ).
    cl_abap_unit_assert=>assert_true(
      xsdbool( ls_result-message CS 'Cannot read local sources for conflict checking; no import' ) ).
    cl_abap_unit_assert=>assert_false( lo_repo->mv_deserialize_called ).
    cl_abap_unit_assert=>assert_false( lo_spy->mv_store_called ).
  ENDMETHOD.

  METHOD remote_read_failure_stops.
    DO 4 TIMES.
      DATA(lo_repo) = NEW ltcl_repo_spy( ).
      lo_repo->mo_log = NEW ltcl_log_double( ).
      lo_repo->mv_remote_failure = COND #( WHEN sy-index <= 2 THEN 'A' ELSE 'R' ).
      DATA(lv_mode) = COND string( WHEN sy-index MOD 2 = 0 THEN 'ignore' ELSE 'abort' ).
      DATA(lo_spy) = NEW ltcl_det_spy( ).
      DATA(ls_result) = NEW zcl_abgagt_agent( io_repo = lo_repo io_conflict_detector = lo_spy
        )->zif_abgagt_agent~pull( iv_url = 'https://example.com/repo.git' iv_conflict_mode = lv_mode ).
      cl_abap_unit_assert=>assert_false( ls_result-success ).
      cl_abap_unit_assert=>assert_true(
        xsdbool( ls_result-message CS 'Cannot read remote sources for conflict checking; no import' ) ).
      cl_abap_unit_assert=>assert_false( lo_repo->mv_deserialize_called ).
      cl_abap_unit_assert=>assert_false( lo_spy->mv_store_called ).
    ENDDO.
  ENDMETHOD.

  "--------------------------------------------------------------------
  " XML-only TABL file is included in build_file_entries_from_remote.
  "
  " Remote has one .tabl.xml file.  Expected: rt_entries contains
  " exactly one entry with obj_type = 'TABL' and obj_name = 'ZMY_TABLE'.
  "--------------------------------------------------------------------
  METHOD test_xml_tabl_in_entries.
    DATA lo_repo TYPE REF TO ltcl_repo_spy.
    lo_repo = NEW ltcl_repo_spy( ).
    lo_repo->mo_log = NEW ltcl_log_double( ).
    lo_repo->mo_log->mv_status = zif_abapgit_log=>c_status-ok.

    DATA ls_remote TYPE zif_abapgit_git_definitions=>ty_file.
    ls_remote-path     = '/src/'.
    ls_remote-filename = 'zmy_table.tabl.xml'.
    ls_remote-data     = cl_abap_codepage=>convert_to( source = '<tabl/>' codepage = 'UTF-8' ).
    APPEND ls_remote TO lo_repo->mt_remote.

    DATA lo_spy TYPE REF TO ltcl_det_spy.
    lo_spy = NEW ltcl_det_spy( ).

    DATA lo_cut TYPE REF TO zcl_abgagt_agent.
    lo_cut = NEW zcl_abgagt_agent(
      io_repo              = lo_repo
      io_conflict_detector = lo_spy ).

    lo_cut->zif_abgagt_agent~pull( iv_url = 'https://example.com/repo.git' ).

    cl_abap_unit_assert=>assert_true(
      act = lo_spy->mv_store_called
      msg = 'store_pull_metadata must be called for TABL XML file' ).

    cl_abap_unit_assert=>assert_equals(
      act = lines( lo_spy->mt_stored_files ) exp = 1
      msg = 'Exactly one entry must be stored for TABL file' ).

    cl_abap_unit_assert=>assert_equals(
      act = lo_spy->mt_stored_files[ 1 ]-obj_type exp = 'TABL'
      msg = 'obj_type must be TABL for .tabl.xml file' ).

    cl_abap_unit_assert=>assert_equals(
      act = lo_spy->mt_stored_files[ 1 ]-obj_name exp = 'ZMY_TABLE'
      msg = 'obj_name must be ZMY_TABLE for zmy_table.tabl.xml' ).
  ENDMETHOD.

  "--------------------------------------------------------------------
  " XML-only DTEL file is included in build_file_entries_from_remote.
  "--------------------------------------------------------------------
  METHOD test_xml_dtel_in_entries.
    DATA lo_repo TYPE REF TO ltcl_repo_spy.
    lo_repo = NEW ltcl_repo_spy( ).
    lo_repo->mo_log = NEW ltcl_log_double( ).
    lo_repo->mo_log->mv_status = zif_abapgit_log=>c_status-ok.

    DATA ls_remote TYPE zif_abapgit_git_definitions=>ty_file.
    ls_remote-path     = '/src/'.
    ls_remote-filename = 'zmy_dtel.dtel.xml'.
    ls_remote-data     = cl_abap_codepage=>convert_to( source = '<dtel/>' codepage = 'UTF-8' ).
    APPEND ls_remote TO lo_repo->mt_remote.

    DATA lo_spy TYPE REF TO ltcl_det_spy.
    lo_spy = NEW ltcl_det_spy( ).

    DATA lo_cut TYPE REF TO zcl_abgagt_agent.
    lo_cut = NEW zcl_abgagt_agent(
      io_repo              = lo_repo
      io_conflict_detector = lo_spy ).

    lo_cut->zif_abgagt_agent~pull( iv_url = 'https://example.com/repo.git' ).

    cl_abap_unit_assert=>assert_true(
      act = lo_spy->mv_store_called
      msg = 'store_pull_metadata must be called for DTEL XML file' ).

    cl_abap_unit_assert=>assert_equals(
      act = lo_spy->mt_stored_files[ 1 ]-obj_type exp = 'DTEL'
      msg = 'obj_type must be DTEL for .dtel.xml file' ).

    cl_abap_unit_assert=>assert_equals(
      act = lo_spy->mt_stored_files[ 1 ]-obj_name exp = 'ZMY_DTEL'
      msg = 'obj_name must be ZMY_DTEL for zmy_dtel.dtel.xml' ).
  ENDMETHOD.

  "--------------------------------------------------------------------
  " .abapgit.xml is NOT included in file entries (parse_file_to_object
  " returns initial for it; the IS INITIAL guard silently skips it).
  "--------------------------------------------------------------------
  METHOD test_abapgit_xml_excluded.
    DATA lo_repo TYPE REF TO ltcl_repo_local_fails.
    lo_repo = NEW ltcl_repo_local_fails( ).
    lo_repo->mo_log = NEW ltcl_log_double( ).
    lo_repo->mo_log->mv_status = zif_abapgit_log=>c_status-ok.

    DATA ls_remote TYPE zif_abapgit_git_definitions=>ty_file.
    ls_remote-path     = '/'.
    ls_remote-filename = '.abapgit.xml'.
    ls_remote-data     = cl_abap_codepage=>convert_to( source = '<abapgit/>' codepage = 'UTF-8' ).
    APPEND ls_remote TO lo_repo->mt_remote.

    DATA lo_spy TYPE REF TO ltcl_det_spy.
    lo_spy = NEW ltcl_det_spy( ).

    DATA lo_cut TYPE REF TO zcl_abgagt_agent.
    lo_cut = NEW zcl_abgagt_agent(
      io_repo              = lo_repo
      io_conflict_detector = lo_spy ).

    lo_cut->zif_abgagt_agent~pull( iv_url = 'https://example.com/repo.git' ).

    " store_pull_metadata should be called with an empty list (nothing parsed)
    " OR not called at all — either way, no entry for .abapgit.xml must exist.
    DATA lv_abapgit_entry_found TYPE abap_bool VALUE abap_false.
    IF lo_spy->mv_store_called = abap_true.
      LOOP AT lo_spy->mt_stored_files INTO DATA(ls_entry).
        IF ls_entry-obj_name CS 'ABAPGIT'.
          lv_abapgit_entry_found = abap_true.
        ENDIF.
      ENDLOOP.
    ENDIF.

    cl_abap_unit_assert=>assert_false(
      act = lv_abapgit_entry_found
      msg = '.abapgit.xml must not produce a file entry in metadata' ).
  ENDMETHOD.

  "--------------------------------------------------------------------
  " local_content is populated for XML-only types (TABL).
  "
  " Remote has zmy_table.tabl.xml; local (ABAP system) also has it.
  " Expected: the file entry has local_content matching the local body.
  "--------------------------------------------------------------------
  METHOD test_xml_local_content.
    DATA lo_repo TYPE REF TO ltcl_repo_spy.
    lo_repo = NEW ltcl_repo_spy( ).
    lo_repo->mo_log = NEW ltcl_log_double( ).
    lo_repo->mo_log->mv_status = zif_abapgit_log=>c_status-ok.

    " Remote file
    DATA ls_remote TYPE zif_abapgit_git_definitions=>ty_file.
    ls_remote-path     = '/src/'.
    ls_remote-filename = 'zmy_table.tabl.xml'.
    ls_remote-data     = cl_abap_codepage=>convert_to( source = '<tabl/>' codepage = 'UTF-8' ).
    APPEND ls_remote TO lo_repo->mt_remote.

    " Local file (same name, different content — simulates in-system version)
    DATA ls_local TYPE zif_abapgit_definitions=>ty_file_item.
    ls_local-item-obj_type      = 'TABL'.
    ls_local-item-obj_name      = 'ZMY_TABLE'.
    ls_local-file-filename      = 'zmy_table.tabl.xml'.
    ls_local-file-data          = cl_abap_codepage=>convert_to( source = '<tabl local/>' codepage = 'UTF-8' ).
    APPEND ls_local TO lo_repo->mt_local.

    DATA lo_spy TYPE REF TO ltcl_det_spy.
    lo_spy = NEW ltcl_det_spy( ).

    DATA lo_cut TYPE REF TO zcl_abgagt_agent.
    lo_cut = NEW zcl_abgagt_agent(
      io_repo              = lo_repo
      io_conflict_detector = lo_spy ).

    lo_cut->zif_abgagt_agent~pull( iv_url = 'https://example.com/repo.git' ).

    cl_abap_unit_assert=>assert_equals(
      act = lo_spy->mt_stored_files[ 1 ]-local_content exp = '<tabl local/>'
      msg = 'local_content must be populated from the local XML file' ).
  ENDMETHOD.

  METHOD partial_meta_success.
    check_metadata_checkpoint( iv_expected_count = 1 it_messages = VALUE #(
      ( type = 'S' obj_type = 'INTF' obj_name = 'ZIF_CHECKPOINT' text = 'Activated' )
      ( type = 'E' obj_type = 'CLAS' obj_name = 'ZCL_CHECKPOINT' text = 'Activation failed' ) ) ).
  ENDMETHOD.

  METHOD partial_meta_ambiguous.
    check_metadata_checkpoint( iv_expected_count = 0 it_messages = VALUE #(
      ( type = 'S' obj_type = 'INTF' obj_name = 'ZIF_CHECKPOINT' )
      ( type = 'E' obj_type = 'INTF' obj_name = 'ZIF_CHECKPOINT' )
      ( type = 'S' obj_type = 'CLAS' obj_name = 'ZCL_CHECKPOINT' )
      ( type = 'A' obj_type = 'CLAS' obj_name = 'ZCL_CHECKPOINT' ) ) ).
  ENDMETHOD.

  METHOD partial_meta_failed_only.
    check_metadata_checkpoint( iv_expected_count = 0 it_messages = VALUE #(
      ( type = 'E' obj_type = 'CLAS' obj_name = 'ZCL_CHECKPOINT' ) ) ).
  ENDMETHOD.

  METHOD partial_meta_unknown.
    check_metadata_checkpoint( iv_expected_count = 0 it_messages = VALUE #(
      ( type = 'E' obj_type = 'CLAS' obj_name = 'ZCL_CHECKPOINT' )
      ( type = 'S' obj_type = 'INTF' obj_name = 'ZIF_NOT_IN_GIT' )
      ( type = 'S' obj_type = 'INTF' )
      ( type = 'S' obj_name = 'ZIF_CHECKPOINT' )
      ( type = 'S' ) ) ).
  ENDMETHOD.

  METHOD full_meta_success.
    " No success identities are required on the unchanged full-success path.
    check_metadata_checkpoint( iv_expected_count = 4 iv_status = 'S' it_messages = VALUE #( ) ).
  ENDMETHOD.

  METHOD check_metadata_checkpoint.
    DATA(lo_repo) = NEW ltcl_repo_spy( ).
    lo_repo->mo_log = NEW ltcl_log_double( ).
    lo_repo->mo_log->mv_status = iv_status.
    lo_repo->mo_log->mt_messages = it_messages.
    DATA(lv_intf_source) = |INTERFACE zif_checkpoint PUBLIC. ENDINTERFACE.{ cl_abap_char_utilities=>newline }|.
    lo_repo->mt_remote = VALUE #(
      ( path = '/src/' filename = 'zif_checkpoint.intf.abap'
        data = cl_abap_codepage=>convert_to( lv_intf_source ) )
      ( path = '/src/' filename = 'zcl_checkpoint.clas.abap'
        data = cl_abap_codepage=>convert_to( `failed class source` ) )
      ( path = '/src/' filename = 'zif_checkpoint.clas.abap'
        data = cl_abap_codepage=>convert_to( `same name, different type` ) )
      ( path = '/src/' filename = 'zif_unreported.intf.abap'
        data = cl_abap_codepage=>convert_to( `unreported interface source` ) ) ).
    DATA(lo_spy) = NEW ltcl_det_spy( ).
    DATA(ls_result) = NEW zcl_abgagt_agent( io_repo = lo_repo io_conflict_detector = lo_spy
      )->zif_abgagt_agent~pull( iv_url = 'https://example.com/repo.git' iv_branch = 'test/checkpoint' ).

    cl_abap_unit_assert=>assert_true( lo_repo->mv_deserialize_called ).
    cl_abap_unit_assert=>assert_equals( act = ls_result-success exp = xsdbool( iv_status = 'S' ) ).
    cl_abap_unit_assert=>assert_equals( act = lines( lo_spy->mt_stored_files ) exp = iv_expected_count ).
    cl_abap_unit_assert=>assert_equals( act = lo_spy->mv_store_called exp = xsdbool( iv_expected_count > 0 ) ).
    IF iv_expected_count > 0.
      cl_abap_unit_assert=>assert_equals( act = lo_spy->mv_stored_branch exp = 'test/checkpoint' ).
      cl_abap_unit_assert=>assert_equals(
        act = lo_spy->mt_stored_files[ obj_type = 'INTF' obj_name = 'ZIF_CHECKPOINT' ]-content
        exp = lv_intf_source ).
    ENDIF.
    IF iv_status = 'E'.
      cl_abap_unit_assert=>assert_equals( act = ls_result-message exp = 'Pull completed with errors' ).
      cl_abap_unit_assert=>assert_initial( ls_result-local_xml_files ).
      cl_abap_unit_assert=>assert_not_initial( ls_result-failed_objects ).
      cl_abap_unit_assert=>assert_equals( act = ls_result-log_messages
        exp = VALUE zif_abgagt_agent=>ty_object_list( FOR ls_message IN it_messages
          ( type = ls_message-type id = ls_message-id number = ls_message-number text = ls_message-text
            obj_type = ls_message-obj_type obj_name = ls_message-obj_name ) ) ).
    ELSE.
      cl_abap_unit_assert=>assert_true( xsdbool( line_exists(
        lo_spy->mt_stored_files[ obj_type = 'CLAS' obj_name = 'ZCL_CHECKPOINT' ] ) ) ).
      cl_abap_unit_assert=>assert_true( xsdbool( line_exists(
        lo_spy->mt_stored_files[ obj_type = 'CLAS' obj_name = 'ZIF_CHECKPOINT' ] ) ) ).
      cl_abap_unit_assert=>assert_true( xsdbool( line_exists(
        lo_spy->mt_stored_files[ obj_type = 'INTF' obj_name = 'ZIF_UNREPORTED' ] ) ) ).
    ENDIF.
  ENDMETHOD.

  METHOD intf_source_precedence.
    DATA(lv_git_source) = |INTERFACE zif_checkpoint PUBLIC. ENDINTERFACE.{ cl_abap_char_utilities=>newline }|.
    DATA(lv_local_source) = `INTERFACE zif_checkpoint PUBLIC. ENDINTERFACE.`.
    DO 2 TIMES.
      DATA(lo_repo) = NEW ltcl_repo_spy( ).
      lo_repo->mo_log = NEW ltcl_log_double( ).
      lo_repo->mo_log->mv_status = zif_abapgit_log=>c_status-ok.
      lo_repo->mt_remote = VALUE #(
        ( path = '/src/' filename = 'zif_checkpoint.intf.xml'
          data = cl_abap_codepage=>convert_to( `<interface metadata/>` ) )
        ( path = '/src/' filename = 'zif_checkpoint.intf.abap'
          data = cl_abap_codepage=>convert_to( lv_git_source ) ) ).
      lo_repo->mt_local = VALUE #(
        ( item-obj_type = 'INTF' item-obj_name = 'ZIF_CHECKPOINT'
          file-filename = 'zif_checkpoint.intf.xml'
          file-data = cl_abap_codepage=>convert_to( `<native metadata/>` ) )
        ( item-obj_type = 'INTF' item-obj_name = 'ZIF_CHECKPOINT'
          file-filename = 'zif_checkpoint.intf.abap'
          file-data = cl_abap_codepage=>convert_to( lv_local_source ) ) ).
      IF sy-index = 2.
        " Source must win both when inserted before XML and when replacing XML.
        SORT lo_repo->mt_remote BY filename.
        SORT lo_repo->mt_local BY file-filename.
      ENDIF.
      DATA(lo_spy) = NEW ltcl_det_spy( ).
      NEW zcl_abgagt_agent( io_repo = lo_repo io_conflict_detector = lo_spy
        )->zif_abgagt_agent~pull( iv_url = 'https://example.com/repo.git' ).
      cl_abap_unit_assert=>assert_equals( act = lines( lo_spy->mt_stored_files ) exp = 1 ).
      cl_abap_unit_assert=>assert_equals( act = lo_spy->mt_stored_files[ 1 ]-obj_type exp = 'INTF' ).
      cl_abap_unit_assert=>assert_equals( act = lo_spy->mt_stored_files[ 1 ]-content exp = lv_git_source ).
      cl_abap_unit_assert=>assert_equals( act = lo_spy->mt_stored_files[ 1 ]-local_content exp = lv_local_source ).
    ENDDO.
  ENDMETHOD.

  METHOD test_file_policy_delegation.
    DATA(lo_repo) = NEW ltcl_repo_spy( ).
    lo_repo->mo_log = NEW ltcl_log_double( ).
    APPEND VALUE #( path = '/src/' filename = 'zcl_test.clas.abap'
      data = cl_abap_codepage=>convert_to( source = 'CLASS zcl_test DEFINITION. ENDCLASS.' ) )
      TO lo_repo->mt_remote.

    DATA(lo_policy) = NEW ltcl_source_policy_fails( ).
    DATA(ls_result) = NEW zcl_abgagt_agent(
      io_repo = lo_repo io_source_file_policy = lo_policy
      )->zif_abgagt_agent~pull( iv_url = 'https://example.com/repo.git' ).

    cl_abap_unit_assert=>assert_true( lo_policy->mv_validate_called ).
    cl_abap_unit_assert=>assert_false( ls_result-success ).
    cl_abap_unit_assert=>assert_false( lo_repo->mv_deserialize_called ).
  ENDMETHOD.

ENDCLASS.
