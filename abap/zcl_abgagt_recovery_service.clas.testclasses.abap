"* Local tests use isolated SQL doubles, never real customizing rows.
CLASS lcl_recovery_domain DEFINITION FINAL.
  PUBLIC SECTION.
    INTERFACES zif_abgagt_command.
    INTERFACES zif_abgagt_recoverable.
    DATA policy TYPE zif_abgagt_recoverable=>ty_policy.
    DATA conflict TYPE abap_bool.
    DATA fail_after_write TYPE abap_bool.
    DATA wrong_count TYPE abap_bool.
    DATA invalid_receipt TYPE abap_bool.
    DATA apply_count TYPE i.
    DATA recovery_count TYPE i.
    DATA release_count TYPE i.
    DATA policy_request TYPE string.
    METHODS constructor.
ENDCLASS.
CLASS lcl_recovery_domain IMPLEMENTATION.
  METHOD constructor.
    policy = VALUE #( recovery_relevant = abap_true atomic_supported = abap_true adapter_version = 1
      max_items = 100 max_payload_bytes = 524288 retention_mode = 'days' retention_days = 90 ).
  ENDMETHOD.
  METHOD zif_abgagt_command~get_name.
    rv_name = 'PROBE'.
  ENDMETHOD.
  METHOD zif_abgagt_command~execute.
    rv_result = '{}'.
  ENDMETHOD.
  METHOD zif_abgagt_recoverable~get_operation_policy.
    IF policy_request IS NOT INITIAL AND iv_request_json <> policy_request.
      zcx_abapgit_exception=>raise( 'UNSUPPORTED_OPERATION: policy must use new recovery options' ).
    ENDIF.
    rs_policy = policy.
  ENDMETHOD.
  METHOD zif_abgagt_recoverable~prepare.
    rs_proposal = VALUE #( target_kind = 'TABU' target_name = 'T005' target_summary = 'Two test countries'
      item_count = 2 item_ids = VALUE #( ( `1` ) ( `2` ) ) payload_json = '{"keys":["ZZZ","ZZY"]}'
      recovery_options = VALUE #( subset_supported = abap_true local_change_allowed = abap_true ) ).
  ENDMETHOD.
  METHOD zif_abgagt_recoverable~describe.
    rs_preview = VALUE #( view_type = 'table_rows' view_version = 1
      data_json = '{"items":[{"item_id":"1"},{"item_id":"2"}]}' ).
  ENDMETHOD.
  METHOD zif_abgagt_recoverable~validate_execution.
    IF conflict = abap_true.
      rt_conflicts = VALUE #( ( item_id = '2' reason = 'ROW_CHANGED' ) ).
    ENDIF.
  ENDMETHOD.
  METHOD zif_abgagt_recoverable~apply.
    apply_count += 1.
    DELETE FROM t005 WHERE land1 = 'ZZZ' OR land1 = 'ZZY'.
    rs_effects = VALUE #( affected_items = sy-dbcnt receipt_json = '{"affected_items":2}' ).
    IF wrong_count = abap_true.
      rs_effects-affected_items = 1.
    ENDIF.
    IF invalid_receipt = abap_true.
      rs_effects-receipt_json = 'not JSON'.
    ENDIF.
    IF fail_after_write = abap_true.
      zcx_abapgit_exception=>raise( 'EXECUTION_ERROR: injected failure after target write' ).
    ENDIF.
  ENDMETHOD.
  METHOD zif_abgagt_recoverable~prepare_recovery.
    rs_proposal = is_source.
    rs_proposal-item_ids = it_item_ids.
    rs_proposal-item_count = lines( it_item_ids ).
    IF policy_request IS NOT INITIAL.
      rs_proposal-payload_json = iv_request_json.
    ENDIF.
  ENDMETHOD.
  METHOD zif_abgagt_recoverable~validate_recovery.
    SELECT land1 FROM t005 WHERE land1 = 'ZZZ' OR land1 = 'ZZY' INTO TABLE @DATA(lt_existing).
    LOOP AT is_proposal-item_ids INTO DATA(lv_id).
      DATA(lv_country) = CONV land1( COND string( WHEN lv_id = '1' THEN 'ZZZ' ELSE 'ZZY' ) ).
      IF line_exists( lt_existing[ land1 = lv_country ] ).
        APPEND VALUE #( item_id = lv_id reason = 'KEY_PRESENT' message = lv_country ) TO rt_conflicts.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.
  METHOD zif_abgagt_recoverable~apply_recovery.
    recovery_count += 1.
    DATA lt_countries TYPE STANDARD TABLE OF t005 WITH EMPTY KEY.
    LOOP AT is_proposal-item_ids INTO DATA(lv_id).
      APPEND VALUE #( land1 = COND #( WHEN lv_id = '1' THEN 'ZZZ' ELSE 'ZZY' ) ) TO lt_countries.
    ENDLOOP.
    INSERT t005 FROM TABLE @lt_countries.
    rs_effects = VALUE #( affected_items = sy-dbcnt receipt_json = '{"restored":true}' ).
    IF fail_after_write = abap_true.
      zcx_abapgit_exception=>raise( 'EXECUTION_ERROR: injected recovery failure' ).
    ENDIF.
  ENDMETHOD.
  METHOD zif_abgagt_recoverable~release_locks.
    release_count += 1.
  ENDMETHOD.
ENDCLASS.
CLASS ltcl_recovery_service DEFINITION FINAL FOR TESTING DURATION SHORT RISK LEVEL HARMLESS.
  PRIVATE SECTION.
    CLASS-DATA environment TYPE REF TO if_osql_test_environment.
    DATA domain TYPE REF TO lcl_recovery_domain.
    DATA service TYPE REF TO zif_abgagt_recovery_service.
    CLASS-METHODS class_setup.
    CLASS-METHODS class_teardown.
    METHODS setup.
    METHODS record RETURNING VALUE(rs_result) TYPE zif_abgagt_recovery_service=>ty_result.
    METHODS raw_id IMPORTING iv_id TYPE string RETURNING VALUE(rv_uuid) TYPE sysuuid_x16.
    METHODS countries RETURNING VALUE(rv_count) TYPE i.
    METHODS atomic_record FOR TESTING.
    METHODS record_conflict FOR TESTING.
    METHODS record_failure_rolls_back FOR TESTING.
    METHODS count_failure_rolls_back FOR TESTING.
    METHODS invalid_receipt_rolls_back FOR TESTING.
    METHODS legacy_committed_snapshot FOR TESTING RAISING zcx_abapgit_exception.
    METHODS direct_subset_recovery FOR TESTING.
    METHODS repeat_recovery FOR TESTING.
    METHODS recovery_conflict FOR TESTING.
    METHODS recovery_failure_rolls_back FOR TESTING.
    METHODS selection_rejected FOR TESTING.
    METHODS source_is_immutable FOR TESTING.
    METHODS new_recovery_options FOR TESTING.
    METHODS description_recorded FOR TESTING.
    METHODS historical_notes_recoverable FOR TESTING RAISING cx_abap_message_digest.
    METHODS annotations_invalid FOR TESTING.
    METHODS corrupted_snapshot FOR TESTING.
    METHODS changed_description FOR TESTING.
    METHODS corrupted_outcome FOR TESTING.
    METHODS deadline_rejects_recovery FOR TESTING.
    METHODS housekeeping_admin FOR TESTING.
    METHODS housekeeping_dry_run FOR TESTING.
    METHODS housekeeping_preserves_audit FOR TESTING.
    METHODS housekeeping_batch FOR TESTING.
    METHODS housekeeping_empty_snapshot FOR TESTING.
    METHODS permanent_retention FOR TESTING.
    METHODS frozen_retention FOR TESTING.
    METHODS record_uncertainty FOR TESTING.
    METHODS recovery_uncertainty FOR TESTING.
    METHODS history_paging FOR TESTING.
    METHODS history_applied_time FOR TESTING.
    METHODS history_identity_and_owner FOR TESTING.
    METHODS invalid_history FOR TESTING.
ENDCLASS.
CLASS ltcl_recovery_service IMPLEMENTATION.
  METHOD class_setup.
    environment = cl_osql_test_environment=>create( i_dependency_list = VALUE #( ( 'ZABGAGT_OP' ) ( 'T005' ) ) ).
  ENDMETHOD.
  METHOD class_teardown.
    environment->destroy( ).
  ENDMETHOD.
  METHOD setup.
    TEST-INJECTION recovery_clock.
      rv_timestamp = lcl_recovery_test_state=>now.
    END-TEST-INJECTION.
    TEST-INJECTION recovery_admin.
      IF lcl_recovery_test_state=>allow_admin <> abap_true.
        zcx_abapgit_exception=>raise( 'NOT_AUTHORIZED: administrator required' ).
      ENDIF.
    END-TEST-INJECTION.
    environment->clear_doubles( ).
    lcl_recovery_test_state=>now = '20260101120000.1234567'.
    lcl_recovery_test_state=>allow_admin = abap_false.
    domain = NEW #( ).
    DATA(lo_factory) = CAST zif_abgagt_cmd_factory( cl_abap_testdouble=>create( 'ZIF_ABGAGT_CMD_FACTORY' ) ).
    cl_abap_testdouble=>configure_call( lo_factory )->returning( CAST zif_abgagt_command( domain ) )->times( 50 ).
    lo_factory->get_command( 'PROBE' ).
    service = NEW zcl_abgagt_recovery_service( io_factory = lo_factory ).
    DATA lt_countries TYPE STANDARD TABLE OF t005 WITH EMPTY KEY.
    lt_countries = VALUE #( ( land1 = 'ZZZ' ) ( land1 = 'ZZY' ) ).
    environment->insert_test_data( lt_countries ).
    COMMIT WORK AND WAIT.
  ENDMETHOD.
  METHOD record.
    rs_result = service->record( iv_command = 'probe' iv_operation = 'delete' iv_request_json = '{}' ).
    cl_abap_unit_assert=>assert_true( rs_result-success ).
  ENDMETHOD.
  METHOD raw_id.
    TRY.
        cl_system_uuid=>convert_uuid_c36_static( EXPORTING uuid = CONV sysuuid_c36( to_upper( iv_id ) ) IMPORTING uuid_x16 = rv_uuid ).
      CATCH cx_uuid_error INTO DATA(lx_error).
        cl_abap_unit_assert=>fail( lx_error->get_text( ) ).
    ENDTRY.
  ENDMETHOD.
  METHOD countries.
    SELECT COUNT( * ) FROM t005 INTO @rv_count.
  ENDMETHOD.
  METHOD atomic_record.
    DATA(ls_result) = record( ).
    cl_abap_unit_assert=>assert_equals( act = ls_result-status exp = 'APPLIED' ).
    cl_abap_unit_assert=>assert_equals( act = countries( ) exp = 0 ).
    cl_abap_unit_assert=>assert_equals( act = domain->apply_count exp = 1 ).
    cl_abap_unit_assert=>assert_equals( act = ls_result-recover_until exp = '2026-04-01T12:00:00.1234567Z' ).
    cl_abap_unit_assert=>assert_equals( act = ls_result-applied_at exp = '2026-01-01T12:00:00.1234567Z' ).
    SELECT SINGLE op_id, payload, payload_sha, requested_by FROM zabgagt_op WHERE op_id = @( raw_id( ls_result-operation_id ) ) INTO @DATA(ls_row).
    cl_abap_unit_assert=>assert_equals( act = xstrlen( ls_row-op_id ) exp = 16 ).
    cl_abap_unit_assert=>assert_equals( act = ls_row-payload_sha exp = ls_result-digest ).
    cl_abap_unit_assert=>assert_equals( act = ls_row-requested_by exp = sy-uname ).
    cl_abap_unit_assert=>assert_not_initial( ls_row-payload ).
  ENDMETHOD.
  METHOD record_conflict.
    domain->conflict = abap_true.
    DATA(ls_result) = service->record( iv_command = 'probe' iv_operation = 'delete' iv_request_json = '{}' ).
    cl_abap_unit_assert=>assert_equals( act = ls_result-code exp = 'STALE' ).
    cl_abap_unit_assert=>assert_equals( act = countries( ) exp = 2 ).
    SELECT COUNT( * ) FROM zabgagt_op INTO @DATA(lv_count).
    cl_abap_unit_assert=>assert_equals( act = lv_count exp = 0 ).
    cl_abap_unit_assert=>assert_equals( act = domain->apply_count exp = 0 ).
  ENDMETHOD.
  METHOD record_failure_rolls_back.
    domain->fail_after_write = abap_true.
    DATA(ls_result) = service->record( iv_command = 'probe' iv_operation = 'delete' iv_request_json = '{}' ).
    cl_abap_unit_assert=>assert_false( ls_result-success ).
    cl_abap_unit_assert=>assert_equals( act = countries( ) exp = 2 ).
    SELECT COUNT( * ) FROM zabgagt_op INTO @DATA(lv_count).
    cl_abap_unit_assert=>assert_equals( act = lv_count exp = 0 ).
    cl_abap_unit_assert=>assert_not_initial( domain->release_count ).
  ENDMETHOD.
  METHOD count_failure_rolls_back.
    domain->wrong_count = abap_true.
    DATA(ls_result) = service->record( iv_command = 'probe' iv_operation = 'delete' iv_request_json = '{}' ).
    cl_abap_unit_assert=>assert_false( ls_result-success ).
    cl_abap_unit_assert=>assert_equals( act = countries( ) exp = 2 ).
    SELECT COUNT( * ) FROM zabgagt_op INTO @DATA(lv_count).
    cl_abap_unit_assert=>assert_equals( act = lv_count exp = 0 ).
  ENDMETHOD.
  METHOD invalid_receipt_rolls_back.
    domain->invalid_receipt = abap_true.
    DATA(ls_result) = service->record( iv_command = 'probe' iv_operation = 'delete' iv_request_json = '{}' ).
    cl_abap_unit_assert=>assert_false( ls_result-success ).
    cl_abap_unit_assert=>assert_equals( act = countries( ) exp = 2 ).
    SELECT COUNT( * ) FROM zabgagt_op INTO @DATA(lv_count).
    cl_abap_unit_assert=>assert_equals( act = lv_count exp = 0 ).
  ENDMETHOD.
  METHOD legacy_committed_snapshot.
    DATA(ls_record) = record( ).
    DATA(lv_uuid) = raw_id( ls_record-operation_id ).
    UPDATE zabgagt_op SET receipt = '{"affected_items":2}' WHERE op_id = @lv_uuid.
    DATA(ls_result) = service->get_status( ls_record-operation_id ).
    cl_abap_unit_assert=>assert_true( ls_result-success ).
    ls_result = service->recover( iv_operation_id = ls_record-operation_id iv_request_json = '{}' ).
    cl_abap_unit_assert=>assert_true( ls_result-success ).
    cl_abap_unit_assert=>assert_equals( act = ls_result-status exp = 'RECOVERED' ).
    cl_abap_unit_assert=>assert_equals( act = countries( ) exp = 2 ).
  ENDMETHOD.
  METHOD direct_subset_recovery.
    DATA(ls_original) = record( ).
    DATA(ls_partial) = service->recover( iv_operation_id = ls_original-operation_id it_item_ids = VALUE #( ( `2` ) ) iv_request_json = '{}' ).
    cl_abap_unit_assert=>assert_true( ls_partial-success ).
    cl_abap_unit_assert=>assert_equals( act = ls_partial-operation_id exp = ls_original-operation_id ).
    cl_abap_unit_assert=>assert_equals( act = countries( ) exp = 1 ).
    cl_abap_unit_assert=>assert_equals( act = ls_partial-status exp = 'APPLIED' ).
    DATA(ls_all) = service->recover( iv_operation_id = ls_original-operation_id iv_request_json = '{}' ).
    cl_abap_unit_assert=>assert_true( ls_all-success ).
    cl_abap_unit_assert=>assert_equals( act = ls_all-status exp = 'RECOVERED' ).
    cl_abap_unit_assert=>assert_equals( act = countries( ) exp = 2 ).
    SELECT COUNT( * ) FROM zabgagt_op INTO @DATA(lv_count).
    cl_abap_unit_assert=>assert_equals( act = lv_count exp = 1 ).
  ENDMETHOD.
  METHOD repeat_recovery.
    DATA(ls_original) = record( ).
    DATA(ls_first) = service->recover( iv_operation_id = ls_original-operation_id it_item_ids = VALUE #( ( `2` ) ( `1` ) ) iv_request_json = '{}' ).
    cl_abap_unit_assert=>assert_true( ls_first-success ).
    DATA(ls_again) = service->recover( iv_operation_id = ls_original-operation_id iv_request_json = '{}' ).
    cl_abap_unit_assert=>assert_true( ls_again-success ).
    cl_abap_unit_assert=>assert_equals( act = domain->recovery_count exp = 1 ).
    cl_abap_unit_assert=>assert_equals( act = countries( ) exp = 2 ).
  ENDMETHOD.
  METHOD recovery_conflict.
    DATA(ls_original) = record( ).
    INSERT t005 FROM @( VALUE t005( land1 = 'ZZY' ) ).
    COMMIT WORK AND WAIT.
    DATA(ls_result) = service->recover( iv_operation_id = ls_original-operation_id iv_request_json = '{}' ).
    cl_abap_unit_assert=>assert_equals( act = ls_result-code exp = 'RECOVERY_CONFLICT' ).
    cl_abap_unit_assert=>assert_equals( act = countries( ) exp = 1 ).
    cl_abap_unit_assert=>assert_equals( act = domain->recovery_count exp = 0 ).
    DATA(ls_status) = service->get_status( ls_original-operation_id ).
    cl_abap_unit_assert=>assert_initial( ls_status-recovered_item_ids ).
  ENDMETHOD.
  METHOD recovery_failure_rolls_back.
    DATA(ls_original) = record( ).
    domain->fail_after_write = abap_true.
    DATA(ls_result) = service->recover( iv_operation_id = ls_original-operation_id iv_request_json = '{}' ).
    cl_abap_unit_assert=>assert_false( ls_result-success ).
    cl_abap_unit_assert=>assert_equals( act = countries( ) exp = 0 ).
    DATA(ls_status) = service->get_status( ls_original-operation_id ).
    cl_abap_unit_assert=>assert_initial( ls_status-recovered_item_ids ).
  ENDMETHOD.
  METHOD selection_rejected.
    DATA(ls_original) = record( ).
    DATA(ls_result) = service->recover( iv_operation_id = ls_original-operation_id it_item_ids = VALUE #( ( `99` ) ) iv_request_json = '{}' ).
    cl_abap_unit_assert=>assert_equals( act = ls_result-code exp = 'INVALID_REQUEST' ).
    ls_result = service->recover( iv_operation_id = ls_original-operation_id it_item_ids = VALUE #( ( `1` ) ( `1` ) ) iv_request_json = '{}' ).
    cl_abap_unit_assert=>assert_equals( act = ls_result-code exp = 'INVALID_REQUEST' ).
    cl_abap_unit_assert=>assert_equals( act = countries( ) exp = 0 ).
  ENDMETHOD.
  METHOD source_is_immutable.
    DATA(ls_original) = record( ).
    SELECT SINGLE payload FROM zabgagt_op WHERE op_id = @( raw_id( ls_original-operation_id ) ) INTO @DATA(lv_before).
    DATA(ls_recovered) = service->recover( iv_operation_id = ls_original-operation_id iv_request_json = '{}' ).
    SELECT SINGLE payload FROM zabgagt_op WHERE op_id = @( raw_id( ls_original-operation_id ) ) INTO @DATA(lv_after).
    cl_abap_unit_assert=>assert_equals( act = lv_after exp = lv_before ).
    cl_abap_unit_assert=>assert_equals( act = ls_recovered-digest exp = ls_original-digest ).
    cl_abap_unit_assert=>assert_equals( act = ls_recovered-recover_until exp = ls_original-recover_until ).
    cl_abap_unit_assert=>assert_equals( act = ls_recovered-applied_at exp = ls_original-applied_at ).
  ENDMETHOD.
  METHOD new_recovery_options.
    DATA(ls_original) = record( ).
    domain->policy_request = '{"transport":"DEVK900001"}'.
    DATA(ls_result) = service->recover( iv_operation_id = ls_original-operation_id iv_request_json = domain->policy_request ).
    cl_abap_unit_assert=>assert_true( ls_result-success ).
  ENDMETHOD.
  METHOD description_recorded.
    DATA(ls_result) = service->record( iv_command = 'probe' iv_operation = 'delete' iv_request_json = '{}'
      is_annotations = VALUE #( description = ' Reason ' ) ).
    cl_abap_unit_assert=>assert_true( ls_result-success ).
    cl_abap_unit_assert=>assert_equals( act = ls_result-description exp = 'Reason' ).
    DATA(ls_preview) = service->get_status( iv_operation_id = ls_result-operation_id iv_with_preview = abap_true ).
    cl_abap_unit_assert=>assert_true( ls_preview-success ).
    cl_abap_unit_assert=>assert_equals( act = ls_preview-description exp = 'Reason' ).
    SELECT SINGLE payload FROM zabgagt_op WHERE op_id = @( raw_id( ls_result-operation_id ) ) INTO @DATA(lv_payload).
    cl_abap_unit_assert=>assert_false( xsdbool( lv_payload CS '"notes"' OR lv_payload CS '"created_at"' ) ).
  ENDMETHOD.
  METHOD historical_notes_recoverable.
    DATA(ls_original) = service->record( iv_command = 'probe' iv_operation = 'delete' iv_request_json = '{}'
      is_annotations = VALUE #( description = 'Reason' ) ).
    cl_abap_unit_assert=>assert_true( ls_original-success ).
    DATA(lv_id) = raw_id( ls_original-operation_id ).
    SELECT SINGLE payload FROM zabgagt_op WHERE op_id = @lv_id INTO @DATA(lv_payload).
    REPLACE FIRST OCCURRENCE OF '"annotations":{"description":"Reason"}' IN lv_payload
      WITH '"annotations":{"description":"Reason","notes":"Historical details"}'.
    cl_abap_unit_assert=>assert_equals( act = sy-subrc exp = 0 ).
    lv_payload = replace( val = lv_payload sub = '{' with = '{"created_at":20260101120000.1234567,' occ = 1 ).
    cl_abap_message_digest=>calculate_hash_for_raw(
      EXPORTING if_algorithm = 'SHA256' if_data = cl_abap_message_digest=>string_to_xstring( lv_payload )
      IMPORTING ef_hashstring = DATA(lv_digest) ).
    lv_digest = to_lower( lv_digest ).
    UPDATE zabgagt_op SET payload = @lv_payload, payload_sha = @lv_digest WHERE op_id = @lv_id.
    COMMIT WORK AND WAIT.
    DATA(ls_preview) = service->get_status( iv_operation_id = ls_original-operation_id iv_with_preview = abap_true ).
    cl_abap_unit_assert=>assert_true( ls_preview-success ).
    DATA(ls_recovered) = service->recover( iv_operation_id = ls_original-operation_id iv_request_json = '{}' ).
    cl_abap_unit_assert=>assert_true( ls_recovered-success ).
    cl_abap_unit_assert=>assert_equals( act = countries( ) exp = 2 ).
    SELECT SINGLE payload, payload_sha FROM zabgagt_op WHERE op_id = @lv_id INTO @DATA(ls_stored).
    cl_abap_unit_assert=>assert_equals( act = ls_stored-payload exp = lv_payload ).
    cl_abap_unit_assert=>assert_equals( act = ls_stored-payload_sha exp = lv_digest ).
  ENDMETHOD.
  METHOD annotations_invalid.
    DATA(ls_result) = service->record( iv_command = 'probe' iv_operation = 'delete' iv_request_json = '{}'
      is_annotations = VALUE #( description = |First{ cl_abap_char_utilities=>newline }second| ) ).
    cl_abap_unit_assert=>assert_equals( act = ls_result-code exp = 'INVALID_REQUEST' ).
    cl_abap_unit_assert=>assert_equals( act = countries( ) exp = 2 ).
    SELECT COUNT( * ) FROM zabgagt_op INTO @DATA(lv_count).
    cl_abap_unit_assert=>assert_equals( act = lv_count exp = 0 ).
  ENDMETHOD.
  METHOD corrupted_snapshot.
    DATA(ls_original) = record( ).
    UPDATE zabgagt_op SET payload = '{}' WHERE op_id = @( raw_id( ls_original-operation_id ) ).
    COMMIT WORK AND WAIT.
    DATA(ls_result) = service->recover( iv_operation_id = ls_original-operation_id iv_request_json = '{}' ).
    cl_abap_unit_assert=>assert_equals( act = ls_result-code exp = 'INTEGRITY_ERROR' ).
    cl_abap_unit_assert=>assert_equals( act = countries( ) exp = 0 ).
  ENDMETHOD.
  METHOD changed_description.
    DATA(ls_original) = record( ).
    UPDATE zabgagt_op SET description = 'Changed' WHERE op_id = @( raw_id( ls_original-operation_id ) ).
    COMMIT WORK AND WAIT.
    DATA(ls_result) = service->recover( iv_operation_id = ls_original-operation_id iv_request_json = '{}' ).
    cl_abap_unit_assert=>assert_equals( act = ls_result-code exp = 'INTEGRITY_ERROR' ).
  ENDMETHOD.
  METHOD corrupted_outcome.
    DATA(ls_original) = record( ).
    UPDATE zabgagt_op SET receipt = '{}' WHERE op_id = @( raw_id( ls_original-operation_id ) ).
    COMMIT WORK AND WAIT.
    DATA(ls_result) = service->recover( iv_operation_id = ls_original-operation_id iv_request_json = '{}' ).
    cl_abap_unit_assert=>assert_equals( act = ls_result-code exp = 'INTEGRITY_ERROR' ).
    cl_abap_unit_assert=>assert_equals( act = countries( ) exp = 0 ).
  ENDMETHOD.
  METHOD deadline_rejects_recovery.
    DATA(ls_original) = record( ).
    lcl_recovery_test_state=>now = '20260401120000.1234567'.
    DATA(ls_result) = service->recover( iv_operation_id = ls_original-operation_id iv_request_json = '{}' ).
    cl_abap_unit_assert=>assert_equals( act = ls_result-code exp = 'RECOVERY_EXPIRED' ).
    DATA(ls_preview) = service->get_status( iv_operation_id = ls_original-operation_id iv_with_preview = abap_true ).
    cl_abap_unit_assert=>assert_equals( act = ls_preview-code exp = 'RECOVERY_EXPIRED' ).
    cl_abap_unit_assert=>assert_initial( ls_preview-preview ).
  ENDMETHOD.
  METHOD housekeeping_admin.
    DATA(ls_result) = service->housekeeping( ).
    cl_abap_unit_assert=>assert_equals( act = ls_result-code exp = 'NOT_AUTHORIZED' ).
  ENDMETHOD.
  METHOD housekeeping_dry_run.
    DATA(ls_original) = record( ).
    lcl_recovery_test_state=>now = '20260402120000.1234567'.
    lcl_recovery_test_state=>allow_admin = abap_true.
    DATA(ls_result) = service->housekeeping( ).
    cl_abap_unit_assert=>assert_true( ls_result-success ).
    cl_abap_unit_assert=>assert_equals( act = ls_result-eligible exp = 1 ).
    cl_abap_unit_assert=>assert_equals( act = ls_result-purged exp = 0 ).
    SELECT SINGLE payload FROM zabgagt_op WHERE op_id = @( raw_id( ls_original-operation_id ) ) INTO @DATA(lv_payload).
    cl_abap_unit_assert=>assert_not_initial( lv_payload ).
  ENDMETHOD.
  METHOD housekeeping_preserves_audit.
    DATA(ls_original) = record( ).
    lcl_recovery_test_state=>now = '20260402120000.1234567'.
    lcl_recovery_test_state=>allow_admin = abap_true.
    DATA(ls_cleanup) = service->housekeeping( abap_false ).
    cl_abap_unit_assert=>assert_equals( act = ls_cleanup-purged exp = 1 ).
    DATA(ls_status) = service->get_status( ls_original-operation_id ).
    cl_abap_unit_assert=>assert_true( ls_status-success ).
    cl_abap_unit_assert=>assert_equals( act = ls_status-backup_state exp = 'PURGED' ).
    cl_abap_unit_assert=>assert_not_initial( ls_status-receipt_json ).
    cl_abap_unit_assert=>assert_equals( act = countries( ) exp = 0 ).
  ENDMETHOD.
  METHOD housekeeping_batch.
    DATA(ls_first) = record( ).
    DATA lt_countries TYPE STANDARD TABLE OF t005 WITH EMPTY KEY.
    lt_countries = VALUE #( ( land1 = 'ZZZ' ) ( land1 = 'ZZY' ) ).
    environment->insert_test_data( lt_countries ).
    DATA(ls_second) = record( ).
    lcl_recovery_test_state=>now = '20260402120000.1234567'.
    lcl_recovery_test_state=>allow_admin = abap_true.
    DATA(ls_result) = service->housekeeping( abap_false ).
    cl_abap_unit_assert=>assert_true( ls_result-success ).
    cl_abap_unit_assert=>assert_equals( act = ls_result-eligible exp = 2 ).
    cl_abap_unit_assert=>assert_equals( act = ls_result-purged exp = 2 ).
    cl_abap_unit_assert=>assert_equals( act = ls_result-failed exp = 0 ).
    DATA(ls_first_status) = service->get_status( ls_first-operation_id ).
    DATA(ls_second_status) = service->get_status( ls_second-operation_id ).
    cl_abap_unit_assert=>assert_equals( act = ls_first_status-backup_state exp = 'PURGED' ).
    cl_abap_unit_assert=>assert_equals( act = ls_second_status-backup_state exp = 'PURGED' ).
    DATA(ls_repeat) = service->housekeeping( abap_false ).
    cl_abap_unit_assert=>assert_equals( act = ls_repeat-purged exp = 0 ).
  ENDMETHOD.
  METHOD housekeeping_empty_snapshot.
    DATA(ls_original) = record( ).
    DATA(lv_id) = raw_id( ls_original-operation_id ).
    DATA(lv_empty) = VALUE string( ).
    UPDATE zabgagt_op SET payload = @lv_empty WHERE op_id = @lv_id.
    COMMIT WORK AND WAIT.
    lcl_recovery_test_state=>now = '20260402120000.1234567'.
    lcl_recovery_test_state=>allow_admin = abap_true.
    DATA(ls_result) = service->housekeeping( abap_false ).
    cl_abap_unit_assert=>assert_true( ls_result-success ).
    cl_abap_unit_assert=>assert_equals( act = ls_result-skipped exp = 1 ).
    cl_abap_unit_assert=>assert_equals( act = ls_result-purged exp = 0 ).
  ENDMETHOD.
  METHOD permanent_retention.
    domain->policy-retention_mode = 'until_admin_purge'.
    domain->policy-retention_days = 0.
    DATA(ls_original) = record( ).
    lcl_recovery_test_state=>now = '20990101120000.1234567'.
    lcl_recovery_test_state=>allow_admin = abap_true.
    DATA(ls_cleanup) = service->housekeeping( abap_false ).
    cl_abap_unit_assert=>assert_equals( act = ls_cleanup-eligible exp = 0 ).
    DATA(ls_status) = service->get_status( ls_original-operation_id ).
    cl_abap_unit_assert=>assert_equals( act = ls_status-backup_state exp = 'AVAILABLE' ).
  ENDMETHOD.
  METHOD frozen_retention.
    DATA(ls_original) = record( ).
    domain->policy-retention_days = 30.
    DATA(ls_recovered) = service->recover( iv_operation_id = ls_original-operation_id iv_request_json = '{}' ).
    cl_abap_unit_assert=>assert_equals( act = ls_recovered-recovery_policy-days exp = 90 ).
    cl_abap_unit_assert=>assert_equals( act = ls_recovered-recover_until exp = ls_original-recover_until ).
  ENDMETHOD.
  METHOD record_uncertainty.
    TEST-INJECTION target_commit.
      sy-subrc = 4.
    END-TEST-INJECTION.
    DATA(ls_result) = service->record( iv_command = 'probe' iv_operation = 'delete' iv_request_json = '{}' ).
    cl_abap_unit_assert=>assert_equals( act = ls_result-status exp = 'UNCERTAIN' ).
    cl_abap_unit_assert=>assert_not_initial( ls_result-operation_id ).
  ENDMETHOD.
  METHOD recovery_uncertainty.
    DATA(ls_original) = record( ).
    TEST-INJECTION recovery_commit.
      sy-subrc = 4.
    END-TEST-INJECTION.
    DATA(ls_result) = service->recover( iv_operation_id = ls_original-operation_id iv_request_json = '{}' ).
    cl_abap_unit_assert=>assert_equals( act = ls_result-status exp = 'UNCERTAIN' ).
    cl_abap_unit_assert=>assert_equals( act = ls_result-operation_id exp = ls_original-operation_id ).
  ENDMETHOD.
  METHOD history_paging.
    DATA(lv_older) = raw_id( '8ce3444a-0207-4b38-985f-04c22db1f131' ).
    DATA(lv_newer) = raw_id( '8ce3444a-0207-4b38-985f-04c22db1f132' ).
    DATA lt_rows TYPE STANDARD TABLE OF zabgagt_op WITH EMPTY KEY.
    lt_rows = VALUE #(
      ( op_id = lv_older requested_by = sy-uname applied_at = lcl_recovery_test_state=>now target_kind = 'TABU' target_name = 'ZCFG' description = 'Older' status = 'APPLIED' item_count = 1 backup_state = 'AVAILABLE' recover_until = '20251201120000' )
      ( op_id = lv_newer requested_by = sy-uname applied_at = lcl_recovery_test_state=>now target_kind = 'TABU' target_name = 'ZCFG' description = 'Newer' status = 'RECOVERED' item_count = 1 backup_state = 'PURGED' ) ).
    environment->insert_test_data( lt_rows ).
    DATA(ls_page) = service->list( iv_object_type = 'tabu' iv_object_name = 'zcfg' iv_limit = 1 ).
    cl_abap_unit_assert=>assert_true( ls_page-success ).
    cl_abap_unit_assert=>assert_equals( act = ls_page-items[ 1 ]-description exp = 'Newer' ).
    DATA(ls_next) = service->list( iv_object_type = 'TABU' iv_object_name = 'ZCFG' iv_limit = 1 iv_before_id = ls_page-next_before ).
    cl_abap_unit_assert=>assert_equals( act = ls_next-items[ 1 ]-backup_state exp = 'EXPIRED' ).
    cl_abap_unit_assert=>assert_initial( ls_next-next_before ).
  ENDMETHOD.
  METHOD history_applied_time.
    DATA(lv_newer) = raw_id( '8ce3444a-0207-4b38-985f-04c22db1f131' ).
    DATA(lv_older) = raw_id( '8ce3444a-0207-4b38-985f-04c22db1f132' ).
    DATA lt_rows TYPE STANDARD TABLE OF zabgagt_op WITH EMPTY KEY.
    lt_rows = VALUE #(
      ( op_id = lv_newer requested_by = sy-uname applied_at = '20260102120000.1234567' target_kind = 'TABU' target_name = 'ZCFG' description = 'Newer' item_count = 1 )
      ( op_id = lv_older requested_by = sy-uname applied_at = '20260101120000.1234567' target_kind = 'TABU' target_name = 'ZCFG' description = 'Older' item_count = 1 ) ).
    environment->insert_test_data( lt_rows ).
    DATA(ls_page) = service->list( iv_object_type = 'TABU' iv_limit = 1 ).
    cl_abap_unit_assert=>assert_true( ls_page-success ).
    cl_abap_unit_assert=>assert_equals( act = ls_page-items[ 1 ]-description exp = 'Newer' ).
    cl_abap_unit_assert=>assert_equals( act = ls_page-items[ 1 ]-applied_at exp = '2026-01-02T12:00:00.1234567Z' ).
    DATA(ls_next) = service->list( iv_object_type = 'TABU' iv_limit = 1 iv_before_id = ls_page-next_before ).
    cl_abap_unit_assert=>assert_equals( act = ls_next-items[ 1 ]-description exp = 'Older' ).
    cl_abap_unit_assert=>assert_initial( ls_next-next_before ).
  ENDMETHOD.
  METHOD history_identity_and_owner.
    DATA(lv_table) = raw_id( '8ce3444a-0207-4b38-985f-04c22db1f131' ).
    DATA(lv_class) = raw_id( '8ce3444a-0207-4b38-985f-04c22db1f132' ).
    DATA(lv_other) = raw_id( '8ce3444a-0207-4b38-985f-04c22db1f133' ).
    DATA lt_rows TYPE STANDARD TABLE OF zabgagt_op WITH EMPTY KEY.
    lt_rows = VALUE #(
      ( op_id = lv_table requested_by = sy-uname target_kind = 'TABU' target_name = 'ZCFG' item_count = 1 )
      ( op_id = lv_class requested_by = sy-uname target_kind = 'CLAS' target_name = 'ZCFG' item_count = 1 )
      ( op_id = lv_other requested_by = 'OTHER' target_kind = 'TABU' target_name = 'ZCFG' item_count = 1 ) ).
    environment->insert_test_data( lt_rows ).
    DATA(ls_name) = service->list( iv_object_name = 'ZCFG' ).
    cl_abap_unit_assert=>assert_equals( act = lines( ls_name-items ) exp = 2 ).
    DATA(ls_type) = service->list( iv_object_type = 'TABU' ).
    cl_abap_unit_assert=>assert_equals( act = lines( ls_type-items ) exp = 1 ).
    DATA(ls_cursor) = service->list( iv_object_type = 'TABU' iv_before_id = '8ce3444a-0207-4b38-985f-04c22db1f132' ).
    cl_abap_unit_assert=>assert_equals( act = ls_cursor-code exp = 'NOT_FOUND' ).
  ENDMETHOD.
  METHOD invalid_history.
    DATA(ls_result) = service->list( ).
    cl_abap_unit_assert=>assert_equals( act = ls_result-code exp = 'INVALID_REQUEST' ).
    ls_result = service->list( iv_object_type = 'TABLE' ).
    cl_abap_unit_assert=>assert_equals( act = ls_result-code exp = 'INVALID_REQUEST' ).
    ls_result = service->list( iv_object_name = 'ZCFG' iv_limit = 101 ).
    cl_abap_unit_assert=>assert_equals( act = ls_result-code exp = 'INVALID_REQUEST' ).
    ls_result = service->list( iv_object_name = 'ZCFG' iv_before_id = '8ce3444a-0207-4b38-985f-04c22db1f131extra' ).
    cl_abap_unit_assert=>assert_equals( act = ls_result-code exp = 'INVALID_REQUEST' ).
  ENDMETHOD.
ENDCLASS.
