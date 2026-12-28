*"* use this source file for your ABAP unit test classes
*"* local test class
CLASS ltcl_customize DEFINITION FINAL FOR TESTING DURATION SHORT RISK LEVEL HARMLESS.
  PRIVATE SECTION.
    METHODS parse_set FOR TESTING RAISING zcx_abapgit_exception.
    METHODS parse_delete FOR TESTING RAISING zcx_abapgit_exception.
    METHODS review_false FOR TESTING RAISING zcx_abapgit_exception.
    METHODS default_review FOR TESTING RAISING zcx_abapgit_exception.
    METHODS reject_legacy FOR TESTING.
    METHODS reject_bad_shapes FOR TESTING.
    METHODS typed_false_dispatch FOR TESTING RAISING cx_static_check.
    METHODS typed_delete_dispatch FOR TESTING RAISING cx_static_check.
    METHODS typed_empty_set FOR TESTING RAISING cx_static_check.
    METHODS typed_empty_delete FOR TESTING RAISING cx_static_check.
    METHODS invalid_receipt_uncertain FOR TESTING RAISING cx_static_check.
ENDCLASS.

CLASS ltcl_customize IMPLEMENTATION.
  METHOD parse_set.
    DATA(ls_params) = zcl_abgagt_command_customize=>parse_params(
      `{"action":"record_set","table_name":"zcfg","field_values":[{"field":"key","value":"001"},{"field":"value","value":"A=B"},{"field":"empty","value":""}],"no_transport":true}` ).
    cl_abap_unit_assert=>assert_equals( act = ls_params-table_name exp = 'ZCFG' ).
    cl_abap_unit_assert=>assert_equals( act = ls_params-field_values[ 1 ]-field exp = 'KEY' ).
    cl_abap_unit_assert=>assert_equals( act = ls_params-field_values[ 1 ]-value exp = '001' ).
    cl_abap_unit_assert=>assert_equals( act = ls_params-field_values[ 2 ]-value exp = 'A=B' ).
    cl_abap_unit_assert=>assert_initial( ls_params-field_values[ 3 ]-value ).
    cl_abap_unit_assert=>assert_true( ls_params-no_transport ).
  ENDMETHOD.
  METHOD parse_delete.
    DATA(ls_params) = zcl_abgagt_command_customize=>parse_params(
      `{"action":"record_delete","table_name":"ZCFG","keys":[[{"field":"key","value":"9007199254740993"}],[{"field":"key","value":"0000"}]]}` ).
    cl_abap_unit_assert=>assert_equals( act = lines( ls_params-keys ) exp = 2 ).
    DATA(lt_key) = ls_params-keys[ 1 ].
    cl_abap_unit_assert=>assert_equals( act = lt_key[ 1 ]-value exp = '9007199254740993' ).
    cl_abap_unit_assert=>assert_equals( act = lt_key[ 1 ]-field exp = 'KEY' ).
  ENDMETHOD.
  METHOD review_false.
    TRY.
        zcl_abgagt_command_customize=>parse_params(
          `{"action":"record_set","table_name":"ZCFG","field_values":[{"field":"KEY","value":"A"}],"approval_required":false}` ).
        cl_abap_unit_assert=>fail( 'Obsolete review flag accepted' ).
      CATCH zcx_abapgit_exception INTO DATA(lx_error).
        cl_abap_unit_assert=>assert_char_cp( act = lx_error->get_text( ) exp = 'INVALID_REQUEST:*' ).
    ENDTRY.
  ENDMETHOD.
  METHOD default_review.
    DATA(ls_params) = zcl_abgagt_command_customize=>parse_params(
      `{"action":"record_set","table_name":"ZCFG","field_values":[{"field":"KEY","value":"A"}]}` ).
    cl_abap_unit_assert=>assert_equals( act = ls_params-action exp = 'record_set' ).
  ENDMETHOD.
  METHOD reject_legacy.
    TRY.
        zcl_abgagt_command_customize=>parse_params( `{"table_name":"ZCFG","field_values":[{"field":"KEY","value":"A"}]}` ).
        cl_abap_unit_assert=>fail( 'Legacy immediate-write request must fail' ).
      CATCH zcx_abapgit_exception INTO DATA(lx_error).
        cl_abap_unit_assert=>assert_char_cp( act = lx_error->get_text( ) exp = 'INVALID_REQUEST:*' ).
    ENDTRY.
  ENDMETHOD.
  METHOD reject_bad_shapes.
    DATA(lt_invalid) = VALUE string_table(
      ( `[]` ) ( `{}` )
      ( `{"action":"record_set","action":"record_delete","table_name":"ZCFG"}` )
      ( `{"action":"record_set","table_name":"ZCFG","field_values":[]}` )
      ( `{"action":"record_delete","table_name":"ZCFG","keys":[]}` )
      ( `{"action":"record_delete","table_name":"ZCFG","keys":[[]]}` )
      ( `{"action":"record_delete","table_name":"ZCFG","keys":[{"KEY":"A"}]}` )
      ( `{"action":"record_set","table_name":"ZCFG","field_values":[{"field":"KEY","value":1}]}` )
      ( `{"action":"record_set","table_name":"ZCFG","field_values":[{"field":"KEY","value":"A","value":"B"}]}` )
      ( `{"action":"record_set","table_name":"ZCFG","field_values":[{"field":"KEY"}]}` )
      ( `{"action":"record_set","table_name":"ZCFG","field_values":[{"field":"","value":"A"}]}` )
      ( `{"action":"record_set","table_name":"ZCFG","field_values":[{"field":"KEY","value":"A"},{"field":"key","value":"B"}]}` )
      ( `{"action":"record_set","table_name":"ZCFG","field_values":[{"field":"KEY","value":"A"}],"notes":"Removed parameter"}` )
      ( `{"action":"record_set","table_name":"ZCFG","field_values":[{"field":"KEY","value":"A"}],"notes":""}` )
      ( `{"action":"record_set","table_name":"ZCFG","field_values":[{"field":"KEY","value":"A"}],"approval_required":false}` )
      ( `{"action":"record_set","table_name":"ZCFG","field_values":[{"field":"KEY","value":"A"}],"where":"1=1"}` )
      ( `{"action":"record_set","table_name":"ZCFG","field_values":[{"field":"KEY","value":"A"}],"transport":"DEVK900001","no_transport":true}` )
      ( `{"action":"record_set","table_name":"ZCFG' OR 1=1","field_values":[{"field":"KEY","value":"A"}]}` ) ).
    LOOP AT lt_invalid INTO DATA(lv_json).
      TRY.
          zcl_abgagt_command_customize=>parse_params( lv_json ).
          cl_abap_unit_assert=>fail( 'Invalid request accepted' ).
        CATCH zcx_abapgit_exception INTO DATA(lx_error).
          cl_abap_unit_assert=>assert_char_cp( act = lx_error->get_text( ) exp = 'INVALID_REQUEST:*' ).
      ENDTRY.
    ENDLOOP.
  ENDMETHOD.
  METHOD typed_false_dispatch.
    DATA(lo_service) = CAST zif_abgagt_recovery_service( cl_abap_testdouble=>create( 'ZIF_ABGAGT_RECOVERY_SERVICE' ) ).
    DATA(ls_result) = VALUE zif_abgagt_recovery_service=>ty_result( success = abap_true command = 'customize' operation = 'set'
      operation_id = '8ce3444a-0207-4b38-985f-04c22db1f133' status = 'APPLIED' item_count = 1
      description = 'Reason' ).
    cl_abap_testdouble=>configure_call( lo_service )->returning( ls_result ).
    DATA(ls_params) = VALUE zcl_abgagt_command_customize=>ty_customize_params( action = 'record_set' table_name = 'ZCFG'
      field_values = VALUE #( ( field = 'KEY' value = 'A' ) ) no_transport = abap_true
      description = 'Reason' ).
    lo_service->record( iv_command = 'customize' iv_operation = 'set'
      iv_request_json = /ui2/cl_json=>serialize( data = ls_params pretty_name = /ui2/cl_json=>pretty_mode-low_case )
      is_annotations = VALUE #( description = 'Reason' ) ).
    DATA(lo_command) = NEW zcl_abgagt_command_customize( lo_service ).
    DATA(lv_json) = lo_command->zif_abgagt_command~execute( ls_params ).
    cl_abap_unit_assert=>assert_char_cp( act = lv_json exp = '*"status":"APPLIED"*' ).
    cl_abap_unit_assert=>assert_false( xsdbool( lv_json CS 'approval_required' ) ).
    cl_abap_unit_assert=>assert_char_cp( act = lv_json exp = '*"description":"Reason"*' ).
    cl_abap_unit_assert=>assert_false( xsdbool( lv_json CS '"notes"' ) ).
    cl_abap_testdouble=>verify_expectations( lo_service ).
  ENDMETHOD.
  METHOD typed_delete_dispatch.
    DATA(lo_service) = CAST zif_abgagt_recovery_service( cl_abap_testdouble=>create( 'ZIF_ABGAGT_RECOVERY_SERVICE' ) ).
    DATA(ls_params) = VALUE zcl_abgagt_command_customize=>ty_customize_params( action = 'record_delete' table_name = 'ZCFG'
      keys = VALUE #( ( VALUE #( ( field = 'KEY' value = 'A' ) ) ) ) no_transport = abap_true ).
    DATA(ls_result) = VALUE zif_abgagt_recovery_service=>ty_result( success = abap_true command = 'customize' operation = 'delete' status = 'APPLIED' item_count = 1 ).
    cl_abap_testdouble=>configure_call( lo_service )->returning( ls_result ).
    lo_service->record( iv_command = 'customize' iv_operation = 'delete'
      iv_request_json = /ui2/cl_json=>serialize( data = ls_params pretty_name = /ui2/cl_json=>pretty_mode-low_case )
      is_annotations = VALUE zif_abgagt_recovery_service=>ty_annotations( ) ).
    DATA(lo_command) = NEW zcl_abgagt_command_customize( lo_service ).
    cl_abap_unit_assert=>assert_char_cp( act = lo_command->zif_abgagt_command~execute( ls_params ) exp = '*"operation":"delete"*' ).
  ENDMETHOD.
  METHOD typed_empty_set.
    DATA(lo_service) = CAST zif_abgagt_recovery_service( cl_abap_testdouble=>create( 'ZIF_ABGAGT_RECOVERY_SERVICE' ) ).
    DATA(ls_result) = VALUE zif_abgagt_recovery_service=>ty_result( success = abap_true command = 'customize' operation = 'set'
      status = 'APPLIED' item_count = 1 ).
    cl_abap_testdouble=>configure_call( lo_service )->returning( ls_result ).
    DATA(ls_params) = VALUE zcl_abgagt_command_customize=>ty_customize_params( action = 'record_set' table_name = 'zcfg'
      field_values = VALUE #( ( field = 'KEY' value = '001' ) ( field = 'EMPTY' value = '' )
        ( field = 'SPECIAL' value = `A"B\C` ) ( field = 'TRAIL' value = |X  | ) ( field = 'SPACES' value = |   | ) )
      no_transport = abap_true description = `Reason "quoted"` ).
    DATA(lv_request) =
      `{"action":"record_set","table_name":"ZCFG","field_values":[{"field":"KEY","value":"001"},` &&
      `{"field":"EMPTY","value":""},{"field":"SPECIAL","value":"A\"B\\C"},` &&
      `{"field":"TRAIL","value":"X  "},{"field":"SPACES","value":"   "}],"keys":[],"transport":"","no_transport":true,` &&
      `"description":"Reason \"quoted\""}`.
    lo_service->record( iv_command = 'customize' iv_operation = 'set' iv_request_json = lv_request
      is_annotations = VALUE #( description = `Reason "quoted"` ) ).
    DATA(lo_command) = NEW zcl_abgagt_command_customize( lo_service ).
    DATA(lv_json) = lo_command->zif_abgagt_command~execute( ls_params ).
    cl_abap_unit_assert=>assert_char_cp( act = lv_json exp = '*"status":"APPLIED"*' ).
    cl_abap_testdouble=>verify_expectations( lo_service ).
    DATA(ls_parsed) = zcl_abgagt_command_customize=>parse_params( lv_request ).
    cl_abap_unit_assert=>assert_equals( act = ls_parsed-field_values[ 1 ]-value exp = '001' ).
    cl_abap_unit_assert=>assert_initial( ls_parsed-field_values[ 2 ]-value ).
    cl_abap_unit_assert=>assert_equals( act = ls_parsed-field_values[ 3 ]-value exp = `A"B\C` ).
    cl_abap_unit_assert=>assert_equals( act = strlen( ls_parsed-field_values[ 4 ]-value ) exp = 3 ).
    cl_abap_unit_assert=>assert_equals( act = ls_parsed-field_values[ 4 ]-value exp = |X  | ).
    cl_abap_unit_assert=>assert_equals( act = strlen( ls_parsed-field_values[ 5 ]-value ) exp = 3 ).
    cl_abap_unit_assert=>assert_equals( act = ls_parsed-field_values[ 5 ]-value exp = |   | ).
    cl_abap_unit_assert=>assert_equals( act = ls_parsed-description exp = `Reason "quoted"` ).
    TRY.
        zcl_abgagt_command_customize=>parse_params(
          `{"action":"record_set","table_name":"ZCFG","field_values":[{"field":"KEY"}]}` ).
        cl_abap_unit_assert=>fail( 'Missing value member must still reject' ).
      CATCH zcx_abapgit_exception INTO DATA(lx_error).
        cl_abap_unit_assert=>assert_char_cp( act = lx_error->get_text( ) exp = 'INVALID_REQUEST:*' ).
    ENDTRY.
  ENDMETHOD.
  METHOD typed_empty_delete.
    DATA(lo_service) = CAST zif_abgagt_recovery_service( cl_abap_testdouble=>create( 'ZIF_ABGAGT_RECOVERY_SERVICE' ) ).
    DATA(ls_params) = VALUE zcl_abgagt_command_customize=>ty_customize_params( action = 'record_delete' table_name = 'ZCFG'
      keys = VALUE #( ( VALUE #( ( field = 'KEY' value = '' ) ( field = 'OTHER' value = '001' ) ) )
        ( VALUE #( ( field = 'KEY' value = |   | ) ( field = 'OTHER' value = |X  | ) ) ) ) no_transport = abap_false ).
    DATA(lv_request) =
      `{"action":"record_delete","table_name":"ZCFG","field_values":[],"keys":[` &&
      `[{"field":"KEY","value":""},{"field":"OTHER","value":"001"}],` &&
      `[{"field":"KEY","value":"   "},{"field":"OTHER","value":"X  "}]],` &&
      `"transport":"","no_transport":false,"description":""}`.
    cl_abap_testdouble=>configure_call( lo_service )->returning( VALUE zif_abgagt_recovery_service=>ty_result(
      success = abap_true command = 'customize' operation = 'delete' status = 'APPLIED' item_count = 2 ) ).
    lo_service->record( iv_command = 'customize' iv_operation = 'delete' iv_request_json = lv_request
      is_annotations = VALUE zif_abgagt_recovery_service=>ty_annotations( ) ).
    DATA(lo_command) = NEW zcl_abgagt_command_customize( lo_service ).
    cl_abap_unit_assert=>assert_char_cp( act = lo_command->zif_abgagt_command~execute( ls_params ) exp = '*"status":"APPLIED"*' ).
    cl_abap_testdouble=>verify_expectations( lo_service ).
    DATA(ls_parsed) = zcl_abgagt_command_customize=>parse_params( lv_request ).
    cl_abap_unit_assert=>assert_equals( act = ls_parsed exp = ls_params ).
  ENDMETHOD.
  METHOD invalid_receipt_uncertain.
    DATA(lo_service) = CAST zif_abgagt_recovery_service( cl_abap_testdouble=>create( 'ZIF_ABGAGT_RECOVERY_SERVICE' ) ).
    DATA(ls_params) = VALUE zcl_abgagt_command_customize=>ty_customize_params( action = 'record_set' table_name = 'ZCFG'
      field_values = VALUE #( ( field = 'KEY' value = 'A' ) ) no_transport = abap_true ).
    cl_abap_testdouble=>configure_call( lo_service )->returning( VALUE zif_abgagt_recovery_service=>ty_result(
      success = abap_true status = 'APPLIED' operation_id = '8ce3444a-0207-4b38-985f-04c22db1f133'
      item_count = 1 receipt_json = 'invalid' ) ).
    lo_service->record( iv_command = 'customize' iv_operation = 'set'
      iv_request_json = /ui2/cl_json=>serialize( data = ls_params pretty_name = /ui2/cl_json=>pretty_mode-low_case )
      is_annotations = VALUE zif_abgagt_recovery_service=>ty_annotations( ) ).
    DATA(lo_command) = NEW zcl_abgagt_command_customize( lo_service ).
    DATA(lv_json) = lo_command->zif_abgagt_command~execute( ls_params ).
    DATA(ls_result) = VALUE zif_abgagt_recovery_service=>ty_result( ).
    /ui2/cl_json=>deserialize( EXPORTING json = lv_json CHANGING data = ls_result ).
    cl_abap_unit_assert=>assert_false( ls_result-success ).
    cl_abap_unit_assert=>assert_equals( act = ls_result-status exp = 'UNCERTAIN' ).
    cl_abap_unit_assert=>assert_equals( act = ls_result-operation_id exp = '8ce3444a-0207-4b38-985f-04c22db1f133' ).
  ENDMETHOD.
ENDCLASS.

CLASS ltcl_customize_domain DEFINITION FINAL FOR TESTING DURATION SHORT RISK LEVEL HARMLESS.
  PRIVATE SECTION.
    CLASS-DATA environment TYPE REF TO if_osql_test_environment.
    CLASS-DATA headers TYPE STANDARD TABLE OF dd02l WITH EMPTY KEY.
    CLASS-DATA fields TYPE STANDARD TABLE OF dd03l WITH EMPTY KEY.
    DATA adapter TYPE REF TO zif_abgagt_recoverable.
    CLASS-METHODS class_setup.
    CLASS-METHODS class_teardown.
    METHODS setup.
    METHODS teardown.
    METHODS delete_proposal RETURNING VALUE(rs_proposal) TYPE zif_abgagt_recoverable=>ty_proposal RAISING zcx_abapgit_exception.
    METHODS row_count RETURNING VALUE(rv_count) TYPE i.
    METHODS prepare_no_write FOR TESTING RAISING zcx_abapgit_exception.
    METHODS delete_restore_subset FOR TESTING RAISING zcx_abapgit_exception.
    METHODS changed_row_conflicts FOR TESTING RAISING zcx_abapgit_exception.
    METHODS restore_collision FOR TESTING RAISING zcx_abapgit_exception.
    METHODS missing_key_no_write FOR TESTING.
    METHODS duplicate_key_no_write FOR TESTING.
    METHODS set_replace_and_restore FOR TESTING RAISING zcx_abapgit_exception.
    METHODS prepare_empty_value FOR TESTING RAISING cx_static_check.
    METHODS cross_client_closed FOR TESTING.
    METHODS system_closed FOR TESTING.
    METHODS repository_only_closed FOR TESTING RAISING zcx_abapgit_exception.
    METHODS restore_does_not_inherit_local FOR TESTING RAISING zcx_abapgit_exception.
    METHODS transport_and_new_restore FOR TESTING RAISING zcx_abapgit_exception.
    METHODS policy_change_is_stale FOR TESTING RAISING zcx_abapgit_exception.
    METHODS restore_after_retention_change FOR TESTING RAISING zcx_abapgit_exception.
    METHODS shared_defaults FOR TESTING RAISING zcx_abapgit_exception.
    METHODS shared_retention FOR TESTING RAISING zcx_abapgit_exception.
    METHODS invalid_shared_retention FOR TESTING.
ENDCLASS.

CLASS ltcl_customize_domain IMPLEMENTATION.
  METHOD class_setup.
    " Only dictionary metadata is read before the doubles; real country rows are never read or changed.
    SELECT tabname, as4local, as4vers, tabclass, contflag, clidep FROM dd02l
      WHERE tabname = 'T005' AND as4local = 'A' AND as4vers = '0000'
      INTO CORRESPONDING FIELDS OF TABLE @headers.
    SELECT tabname, fieldname, as4local, as4vers, position, keyflag, datatype, inttype, intlen, leng, decimals, rollname FROM dd03l
      WHERE tabname = 'T005' AND as4local = 'A' AND as4vers = '0000'
      INTO CORRESPONDING FIELDS OF TABLE @fields.
    environment = cl_osql_test_environment=>create( i_dependency_list = VALUE #( ( 'T005' ) ( 'DD02L' ) ( 'DD03L' ) ( 'TVARVC' ) ( 'E070' ) ( 'E070C' ) ( 'E071K' ) ) ).
  ENDMETHOD.
  METHOD class_teardown.
    environment->destroy( ).
  ENDMETHOD.
  METHOD setup.
    TEST-INJECTION customize_authority.
      " Authorization-independent domain behavior only; not a real permission test.
    END-TEST-INJECTION.
    TEST-INJECTION customize_client_parameters.
      lv_system_edit = lcl_customize_test_state=>system_mode.
      lv_cross_edit = lcl_customize_test_state=>cross_mode.
      cs_meta-client_edit = space.
      sy-subrc = 0.
    END-TEST-INJECTION.
    TEST-INJECTION customize_enqueue.
      sy-subrc = 0.
    END-TEST-INJECTION.
    TEST-INJECTION customize_dequeue.
      " No real T005 enqueue is acquired by these SQL-double tests.
    END-TEST-INJECTION.
    lcl_customize_test_state=>cross_mode = space.
    lcl_customize_test_state=>system_mode = space.
    environment->clear_doubles( ).
    environment->insert_test_data( i_data = headers ).
    environment->insert_test_data( i_data = fields ).
    DATA lt_rows TYPE STANDARD TABLE OF t005 WITH EMPTY KEY.
    lt_rows = VALUE #( ( land1 = 'Z01' intca = 'A1' ) ( land1 = 'Z02' intca = 'A2' ) ).
    environment->insert_test_data( i_data = lt_rows ).
    DATA lt_requests TYPE STANDARD TABLE OF e070 WITH EMPTY KEY.
    lt_requests = VALUE #( ( trkorr = 'DEVK900001' trfunction = 'W' trstatus = 'D' as4user = sy-uname )
      ( trkorr = 'DEVK900002' trfunction = 'Q' trstatus = 'D' as4user = sy-uname strkorr = 'DEVK900001' )
      ( trkorr = 'DEVK900003' trfunction = 'W' trstatus = 'D' as4user = sy-uname )
      ( trkorr = 'DEVK900004' trfunction = 'Q' trstatus = 'D' as4user = sy-uname strkorr = 'DEVK900003' ) ).
    environment->insert_test_data( i_data = lt_requests ).
    DATA lt_clients TYPE STANDARD TABLE OF e070c WITH EMPTY KEY.
    lt_clients = VALUE #( ( trkorr = 'DEVK900001' client = sy-mandt ) ( trkorr = 'DEVK900003' client = sy-mandt ) ).
    environment->insert_test_data( i_data = lt_clients ).
    adapter = NEW zcl_abgagt_command_customize( ).
  ENDMETHOD.
  METHOD teardown.
    adapter->release_locks( ).
  ENDMETHOD.
  METHOD row_count.
    SELECT COUNT( * ) FROM t005 WHERE land1 = 'Z01' OR land1 = 'Z02' INTO @rv_count.
  ENDMETHOD.
  METHOD delete_proposal.
    DATA(ls_params) = VALUE zcl_abgagt_command_customize=>ty_customize_params( action = 'record_delete' table_name = 'T005'
      keys = VALUE #( ( VALUE #( ( field = 'LAND1' value = 'Z01' ) ) ) ( VALUE #( ( field = 'LAND1' value = 'Z02' ) ) ) ) no_transport = abap_true ).
    rs_proposal = adapter->prepare( iv_operation = 'delete' iv_request_json =
      /ui2/cl_json=>serialize( data = ls_params pretty_name = /ui2/cl_json=>pretty_mode-low_case compress = abap_false ) ).
  ENDMETHOD.
  METHOD prepare_no_write.
    DATA(ls_proposal) = delete_proposal( ).
    cl_abap_unit_assert=>assert_equals( act = ls_proposal-target_kind exp = 'TABU' ).
    cl_abap_unit_assert=>assert_equals( act = ls_proposal-target_name exp = 'T005' ).
    cl_abap_unit_assert=>assert_equals( act = row_count( ) exp = 2 ).
    cl_abap_unit_assert=>assert_equals( act = ls_proposal-item_count exp = 2 ).
    cl_abap_unit_assert=>assert_equals( act = ls_proposal-item_ids exp = VALUE zif_abgagt_recoverable=>ty_item_ids( ( `1` ) ( `2` ) ) ).
    DATA(ls_preview) = adapter->describe( iv_operation = 'delete' is_proposal = ls_proposal ).
    cl_abap_unit_assert=>assert_equals( act = ls_preview-view_type exp = 'table_rows' ).
    cl_abap_unit_assert=>assert_char_cp( act = ls_preview-data_json exp = '*"INTCA"*"A1"*' ).
  ENDMETHOD.
  METHOD delete_restore_subset.
    DATA(ls_proposal) = delete_proposal( ).
    cl_abap_unit_assert=>assert_initial( adapter->validate_execution( iv_operation = 'delete' is_proposal = ls_proposal ) ).
    DATA(ls_effects) = adapter->apply( iv_operation = 'delete' is_proposal = ls_proposal ).
    adapter->release_locks( ).
    cl_abap_unit_assert=>assert_equals( act = ls_effects-affected_items exp = 2 ).
    cl_abap_unit_assert=>assert_equals( act = row_count( ) exp = 0 ).
    DATA(ls_restore) = adapter->prepare_recovery( iv_operation = 'delete' is_source = ls_proposal
      it_item_ids = VALUE #( ( `1` ) ) iv_request_json = '{"no_transport":true}' ).
    cl_abap_unit_assert=>assert_initial( adapter->validate_recovery( iv_operation = 'delete' is_proposal = ls_restore ) ).
    ls_effects = adapter->apply_recovery( iv_operation = 'delete' is_proposal = ls_restore ).
    cl_abap_unit_assert=>assert_equals( act = ls_effects-affected_items exp = 1 ).
    SELECT SINGLE intca FROM t005 WHERE land1 = 'Z01' INTO @DATA(lv_value).
    cl_abap_unit_assert=>assert_equals( act = lv_value exp = 'A1' ).
    cl_abap_unit_assert=>assert_equals( act = row_count( ) exp = 1 ).
  ENDMETHOD.
  METHOD changed_row_conflicts.
    DATA(ls_proposal) = delete_proposal( ).
    UPDATE t005 SET intca = 'XY' WHERE land1 = 'Z02'.
    DATA(lt_conflicts) = adapter->validate_execution( iv_operation = 'delete' is_proposal = ls_proposal ).
    cl_abap_unit_assert=>assert_equals( act = lines( lt_conflicts ) exp = 1 ).
    cl_abap_unit_assert=>assert_equals( act = lt_conflicts[ 1 ]-item_id exp = '2' ).
    cl_abap_unit_assert=>assert_equals( act = row_count( ) exp = 2 ).
  ENDMETHOD.
  METHOD restore_collision.
    DATA(ls_proposal) = delete_proposal( ).
    cl_abap_unit_assert=>assert_initial( adapter->validate_execution( iv_operation = 'delete' is_proposal = ls_proposal ) ).
    adapter->apply( iv_operation = 'delete' is_proposal = ls_proposal ).
    adapter->release_locks( ).
    DATA(ls_row) = VALUE t005( land1 = 'Z01' intca = 'XY' ).
    INSERT t005 FROM @ls_row.
    TRY.
        adapter->prepare_recovery( iv_operation = 'delete' is_source = ls_proposal it_item_ids = VALUE #( ( `1` ) ) iv_request_json = '{"no_transport":true}' ).
        cl_abap_unit_assert=>fail( 'Must not overwrite a recreated key' ).
      CATCH zcx_abapgit_exception INTO DATA(lx_error).
        cl_abap_unit_assert=>assert_char_cp( act = lx_error->get_text( ) exp = 'RECOVERY_CONFLICT:*' ).
    ENDTRY.
    SELECT SINGLE intca FROM t005 WHERE land1 = 'Z01' INTO @DATA(lv_value).
    cl_abap_unit_assert=>assert_equals( act = lv_value exp = 'XY' ).
  ENDMETHOD.
  METHOD missing_key_no_write.
    TRY.
        adapter->prepare( iv_operation = 'delete' iv_request_json =
          `{"action":"record_delete","table_name":"T005","keys":[[{"field":"LAND1","value":"Z01"}],[{"field":"LAND1","value":"Z99"}]],"no_transport":true}` ).
        cl_abap_unit_assert=>fail( 'Missing row must abort the whole preparation' ).
      CATCH zcx_abapgit_exception INTO DATA(lx_error).
        cl_abap_unit_assert=>assert_char_cp( act = lx_error->get_text( ) exp = 'NOT_FOUND:*' ).
    ENDTRY.
    cl_abap_unit_assert=>assert_equals( act = row_count( ) exp = 2 ).
  ENDMETHOD.
  METHOD duplicate_key_no_write.
    TRY.
        adapter->prepare( iv_operation = 'delete' iv_request_json =
          `{"action":"record_delete","table_name":"T005","keys":[[{"field":"LAND1","value":"Z01"}],[{"field":"LAND1","value":"Z01"}]],"no_transport":true}` ).
        cl_abap_unit_assert=>fail( 'Duplicate canonical key must abort preparation' ).
      CATCH zcx_abapgit_exception INTO DATA(lx_error).
        cl_abap_unit_assert=>assert_char_cp( act = lx_error->get_text( ) exp = 'INVALID_REQUEST:*' ).
    ENDTRY.
    cl_abap_unit_assert=>assert_equals( act = row_count( ) exp = 2 ).
  ENDMETHOD.
  METHOD prepare_empty_value.
    DATA(ls_params) = VALUE zcl_abgagt_command_customize=>ty_customize_params( action = 'record_set' table_name = 'T005'
      field_values = VALUE #( ( field = 'LAND1' value = 'Z01' ) ( field = 'INTCA' value = '' ) ) no_transport = abap_true ).
    DATA(lv_request) = /ui2/cl_json=>serialize( data = ls_params pretty_name = /ui2/cl_json=>pretty_mode-low_case compress = abap_false ).
    cl_abap_unit_assert=>assert_equals( act = lv_request exp =
      `{"action":"record_set","table_name":"T005","field_values":[{"field":"LAND1","value":"Z01"},{"field":"INTCA","value":""}],"keys":[],"transport":"","no_transport":true,"description":""}` ).
    DATA(lo_service) = CAST zif_abgagt_recovery_service( cl_abap_testdouble=>create( 'ZIF_ABGAGT_RECOVERY_SERVICE' ) ).
    cl_abap_testdouble=>configure_call( lo_service )->returning( VALUE zif_abgagt_recovery_service=>ty_result(
      success = abap_true command = 'customize' operation = 'set' status = 'APPLIED' item_count = 1 ) ).
    lo_service->record( iv_command = 'customize' iv_operation = 'set' iv_request_json = lv_request
      is_annotations = VALUE zif_abgagt_recovery_service=>ty_annotations( ) ).
    DATA(lo_command) = NEW zcl_abgagt_command_customize( lo_service ).
    cl_abap_unit_assert=>assert_char_cp( act = lo_command->zif_abgagt_command~execute( ls_params ) exp = '*"status":"APPLIED"*' ).
    cl_abap_testdouble=>verify_expectations( lo_service ).
    DATA(ls_proposal) = adapter->prepare( iv_operation = 'set' iv_request_json = lv_request ).
    cl_abap_unit_assert=>assert_equals( act = ls_proposal-target_name exp = 'T005' ).
    cl_abap_unit_assert=>assert_equals( act = ls_proposal-item_count exp = 1 ).
    cl_abap_unit_assert=>assert_equals( act = row_count( ) exp = 2 ).
    cl_abap_unit_assert=>assert_true( xsdbool( ls_proposal-payload_json CS '"field":"INTCA","value":" ' ) ).
  ENDMETHOD.
  METHOD set_replace_and_restore.
    DATA(ls_proposal) = adapter->prepare( iv_operation = 'set' iv_request_json =
      `{"action":"record_set","table_name":"T005","field_values":[{"field":"LAND1","value":"Z01"}],"no_transport":true}` ).
    cl_abap_unit_assert=>assert_initial( adapter->validate_execution( iv_operation = 'set' is_proposal = ls_proposal ) ).
    adapter->apply( iv_operation = 'set' is_proposal = ls_proposal ).
    adapter->release_locks( ).
    SELECT SINGLE intca FROM t005 WHERE land1 = 'Z01' INTO @DATA(lv_value).
    cl_abap_unit_assert=>assert_initial( lv_value ).
    DATA(ls_restore) = adapter->prepare_recovery( iv_operation = 'set' is_source = ls_proposal it_item_ids = VALUE #( ) iv_request_json = '{"no_transport":true}' ).
    cl_abap_unit_assert=>assert_initial( adapter->validate_recovery( iv_operation = 'set' is_proposal = ls_restore ) ).
    adapter->apply_recovery( iv_operation = 'set' is_proposal = ls_restore ).
    SELECT SINGLE intca FROM t005 WHERE land1 = 'Z01' INTO @lv_value.
    cl_abap_unit_assert=>assert_equals( act = lv_value exp = 'A1' ).
  ENDMETHOD.
  METHOD policy_change_is_stale.
    DATA(ls_proposal) = delete_proposal( ).
    DATA(ls_setting) = VALUE tvarvc( name = 'ZABGAGT_RECOVERY_DAYS' type = 'P' numb = '0000' low = '89' ).
    INSERT tvarvc FROM @ls_setting.
    TRY.
        adapter->validate_execution( iv_operation = 'delete' is_proposal = ls_proposal ).
        cl_abap_unit_assert=>fail( 'Changed administrator policy must invalidate a prepared operation' ).
      CATCH zcx_abapgit_exception INTO DATA(lx_error).
        cl_abap_unit_assert=>assert_char_cp( act = lx_error->get_text( ) exp = 'STALE:*' ).
    ENDTRY.
    cl_abap_unit_assert=>assert_equals( act = row_count( ) exp = 2 ).
  ENDMETHOD.
  METHOD restore_after_retention_change.
    DATA(ls_proposal) = delete_proposal( ).
    cl_abap_unit_assert=>assert_initial( adapter->validate_execution( iv_operation = 'delete' is_proposal = ls_proposal ) ).
    adapter->apply( iv_operation = 'delete' is_proposal = ls_proposal ).
    adapter->release_locks( ).
    DATA(ls_setting) = VALUE tvarvc( name = 'ZABGAGT_RECOVERY_DAYS' type = 'P' numb = '0000' low = '30' ).
    INSERT tvarvc FROM @ls_setting.
    DATA(ls_restore) = adapter->prepare_recovery( iv_operation = 'delete' is_source = ls_proposal
      it_item_ids = VALUE #( ) iv_request_json = '{"no_transport":true}' ).
    cl_abap_unit_assert=>assert_initial( adapter->validate_recovery( iv_operation = 'delete' is_proposal = ls_restore ) ).
    cl_abap_unit_assert=>assert_equals( act = ls_restore-item_count exp = 2 ).
    cl_abap_unit_assert=>assert_equals( act = row_count( ) exp = 0 ).
  ENDMETHOD.
  METHOD transport_and_new_restore.
    TEST-INJECTION customize_record_keys.
      " Delegate contract here; CTS transaction semantics stay in the CTS class tests.
      cl_abap_unit_assert=>assert_equals( act = lt_keys
        exp = VALUE string_table( ( |{ sy-mandt }Z01| ) ( |{ sy-mandt }Z02| ) ) ).
      cl_abap_unit_assert=>assert_equals( act = ls_snapshot-transport_request
        exp = COND string( WHEN ls_snapshot-transport = 'DEVK900002' THEN 'DEVK900001' ELSE 'DEVK900003' ) ).
      DATA lt_entries TYPE tredt_keys.
      lt_entries = VALUE #( FOR key IN lt_keys INDEX INTO position
        ( trkorr = ls_snapshot-transport as4pos = position pgmid = 'R3TR' object = 'TABU'
          objname = CONV #( ls_snapshot-table_name ) tabkey = CONV #( key ) ) ).
      INSERT e071k FROM TABLE @lt_entries.
    END-TEST-INJECTION.
    DATA(ls_proposal) = adapter->prepare( iv_operation = 'delete' iv_request_json =
      `{"action":"record_delete","table_name":"T005","keys":[[{"field":"LAND1","value":"Z01"}],[{"field":"LAND1","value":"Z02"}]],"transport":"DEVK900001"}` ).
    cl_abap_unit_assert=>assert_equals( act = row_count( ) exp = 2 ).
    cl_abap_unit_assert=>assert_initial( adapter->validate_execution( iv_operation = 'delete' is_proposal = ls_proposal ) ).
    DATA(ls_effects) = adapter->apply( iv_operation = 'delete' is_proposal = ls_proposal ).
    adapter->release_locks( ).
    cl_abap_unit_assert=>assert_char_cp( act = ls_effects-receipt_json exp = '*"transport":"DEVK900002"*' ).
    DATA(lv_key1) = CONV e071k-tabkey( |{ sy-mandt }Z01| ).
    DATA(lv_key2) = CONV e071k-tabkey( |{ sy-mandt }Z02| ).
    SELECT COUNT( * ) FROM e071k WHERE trkorr = 'DEVK900002' AND tabkey IN ( @lv_key1, @lv_key2 ) INTO @DATA(lv_keys).
    cl_abap_unit_assert=>assert_equals( act = lv_keys exp = 2 ).
    DATA(ls_restore) = adapter->prepare_recovery( iv_operation = 'delete' is_source = ls_proposal
      it_item_ids = VALUE #( ) iv_request_json = '{"transport":"DEVK900003"}' ).
    cl_abap_unit_assert=>assert_initial( adapter->validate_recovery( iv_operation = 'delete' is_proposal = ls_restore ) ).
    ls_effects = adapter->apply_recovery( iv_operation = 'delete' is_proposal = ls_restore ).
    adapter->release_locks( ).
    cl_abap_unit_assert=>assert_equals( act = row_count( ) exp = 2 ).
    cl_abap_unit_assert=>assert_char_cp( act = ls_effects-receipt_json exp = '*"transport":"DEVK900004"*' ).
  ENDMETHOD.
  METHOD restore_does_not_inherit_local.
    DATA(ls_proposal) = delete_proposal( ).
    cl_abap_unit_assert=>assert_initial( adapter->validate_execution( iv_operation = 'delete' is_proposal = ls_proposal ) ).
    adapter->apply( iv_operation = 'delete' is_proposal = ls_proposal ).
    adapter->release_locks( ).
    TRY.
        adapter->prepare_recovery( iv_operation = 'delete' is_source = ls_proposal it_item_ids = VALUE #( ) iv_request_json = '{}' ).
        cl_abap_unit_assert=>fail( 'New restore must not inherit the original explicit local override' ).
      CATCH zcx_abapgit_exception INTO DATA(lx_error).
        cl_abap_unit_assert=>assert_char_cp( act = lx_error->get_text( ) exp = 'TRANSPORT_ERROR:*' ).
    ENDTRY.
    cl_abap_unit_assert=>assert_equals( act = row_count( ) exp = 0 ).
  ENDMETHOD.
  METHOD cross_client_closed.
    UPDATE dd02l SET clidep = space WHERE tabname = 'T005'.
    DELETE FROM dd03l WHERE tabname = 'T005' AND datatype = 'CLNT'.
    lcl_customize_test_state=>cross_mode = '1'.
    TRY.
        delete_proposal( ).
        cl_abap_unit_assert=>fail( 'Closed cross-client customizing must fail' ).
      CATCH zcx_abapgit_exception INTO DATA(lx_error).
        cl_abap_unit_assert=>assert_char_cp( act = lx_error->get_text( ) exp = 'NOT_AUTHORIZED:*' ).
    ENDTRY.
    cl_abap_unit_assert=>assert_equals( act = row_count( ) exp = 2 ).
  ENDMETHOD.
  METHOD system_closed.
    lcl_customize_test_state=>system_mode = 'N'.
    TRY.
        delete_proposal( ).
        cl_abap_unit_assert=>fail( 'Closed system must fail' ).
      CATCH zcx_abapgit_exception INTO DATA(lx_error).
        cl_abap_unit_assert=>assert_char_cp( act = lx_error->get_text( ) exp = 'NOT_AUTHORIZED:*' ).
    ENDTRY.
    cl_abap_unit_assert=>assert_equals( act = row_count( ) exp = 2 ).
  ENDMETHOD.
  METHOD shared_defaults.
    DATA(ls_policy) = adapter->get_operation_policy( iv_operation = 'delete'
      iv_request_json = '{"table_name":"T005","no_transport":true}' ).
    cl_abap_unit_assert=>assert_equals( act = ls_policy-retention_days exp = 90 ).
    cl_abap_unit_assert=>assert_equals( act = ls_policy-max_items exp = 100 ).
    cl_abap_unit_assert=>assert_equals( act = ls_policy-max_payload_bytes exp = 1048576 ).
  ENDMETHOD.
  METHOD shared_retention.
    DATA(ls_setting) = VALUE tvarvc( name = 'ZABGAGT_RECOVERY_DAYS' type = 'P' numb = '0000' low = 'UNTIL_ADMIN_PURGE' ).
    INSERT tvarvc FROM @ls_setting.
    DATA(ls_policy) = adapter->get_operation_policy( iv_operation = 'delete'
      iv_request_json = '{"table_name":"T005","no_transport":true}' ).
    cl_abap_unit_assert=>assert_equals( act = ls_policy-retention_mode exp = 'until_admin_purge' ).
    cl_abap_unit_assert=>assert_initial( ls_policy-retention_days ).
  ENDMETHOD.
  METHOD invalid_shared_retention.
    DATA(ls_setting) = VALUE tvarvc( name = 'ZABGAGT_RECOVERY_DAYS' type = 'P' numb = '0000' low = '0' ).
    INSERT tvarvc FROM @ls_setting.
    TRY.
        delete_proposal( ).
        cl_abap_unit_assert=>fail( 'Invalid shared settings must not silently use defaults' ).
      CATCH zcx_abapgit_exception INTO DATA(lx_error).
        cl_abap_unit_assert=>assert_char_cp( act = lx_error->get_text( ) exp = 'INVALID_CONFIGURATION:*' ).
    ENDTRY.
    cl_abap_unit_assert=>assert_equals( act = row_count( ) exp = 2 ).
  ENDMETHOD.
  METHOD repository_only_closed.
    lcl_customize_test_state=>cross_mode = '2'.
    DATA(ls_proposal) = delete_proposal( ).
    cl_abap_unit_assert=>assert_equals( act = ls_proposal-item_count exp = 2 ).
    cl_abap_unit_assert=>assert_equals( act = row_count( ) exp = 2 ).
  ENDMETHOD.
ENDCLASS.
