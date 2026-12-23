CLASS zcl_abgagt_recovery_service DEFINITION PUBLIC FINAL CREATE PUBLIC.
  PUBLIC SECTION.
    INTERFACES zif_abgagt_recovery_service.
    METHODS constructor
      IMPORTING io_factory TYPE REF TO zif_abgagt_cmd_factory OPTIONAL.

  PRIVATE SECTION.
    TYPES: BEGIN OF ty_envelope,
             operation_id TYPE string,
             command TYPE string,
             operation TYPE string,
             adapter_version TYPE i,
             client TYPE mandt,
             requested_by TYPE syuname,
             created_at TYPE timestampl,
             annotations TYPE zif_abgagt_recovery_service=>ty_annotations,
             policy TYPE zif_abgagt_recoverable=>ty_policy,
             proposal TYPE zif_abgagt_recoverable=>ty_proposal,
           END OF ty_envelope.

    TYPES: BEGIN OF ty_outcome,
             item_ids TYPE zif_abgagt_recoverable=>ty_item_ids,
             recovered_ids TYPE zif_abgagt_recoverable=>ty_item_ids,
             execution_json TYPE string,
           END OF ty_outcome.

    TYPES: BEGIN OF ty_locked_operation,
             id TYPE sysuuid_x16,
             text TYPE string,
           END OF ty_locked_operation,
           ty_operation_ids TYPE STANDARD TABLE OF ty_locked_operation WITH EMPTY KEY.
    DATA mo_factory TYPE REF TO zif_abgagt_cmd_factory.
    METHODS get_adapter
      IMPORTING iv_command TYPE string
      RETURNING VALUE(ro_adapter) TYPE REF TO zif_abgagt_recoverable
      RAISING zcx_abapgit_exception.
    METHODS load_operation
      IMPORTING iv_operation_id TYPE string
      RETURNING VALUE(rs_row) TYPE zabgagt_op
      RAISING zcx_abapgit_exception.
    METHODS read_envelope
      IMPORTING is_row TYPE zabgagt_op
      RETURNING VALUE(rs_envelope) TYPE ty_envelope
      RAISING zcx_abapgit_exception.
    METHODS store_record
      IMPORTING is_envelope TYPE ty_envelope
      RETURNING VALUE(rs_row) TYPE zabgagt_op
      RAISING zcx_abapgit_exception.
    METHODS read_outcome
      IMPORTING is_row TYPE zabgagt_op
      RETURNING VALUE(rs_outcome) TYPE ty_outcome
      RAISING zcx_abapgit_exception.
    METHODS finish_change
      IMPORTING is_effects TYPE zif_abgagt_recoverable=>ty_effects
      CHANGING cs_row TYPE zabgagt_op cs_outcome TYPE ty_outcome
      RAISING zcx_abapgit_exception.
    METHODS make_result
      IMPORTING is_row TYPE zabgagt_op
      RETURNING VALUE(rs_result) TYPE zif_abgagt_recovery_service=>ty_result
      RAISING zcx_abapgit_exception.
    METHODS lock_operation
      IMPORTING iv_operation_id TYPE string
      RAISING zcx_abapgit_exception.
    METHODS unlock_operation IMPORTING iv_operation_id TYPE string.
    METHODS normalize_annotations
      IMPORTING is_annotations TYPE zif_abgagt_recovery_service=>ty_annotations
      RETURNING VALUE(rs_annotations) TYPE zif_abgagt_recovery_service=>ty_annotations
      RAISING zcx_abapgit_exception.
    METHODS check_policy
      IMPORTING is_policy TYPE zif_abgagt_recoverable=>ty_policy
      RAISING zcx_abapgit_exception.
    METHODS check_source
      IMPORTING is_row TYPE zabgagt_op
      RAISING zcx_abapgit_exception.
    METHODS check_admin RAISING zcx_abapgit_exception.
    METHODS remaining_items
      IMPORTING is_outcome TYPE ty_outcome it_requested TYPE zif_abgagt_recoverable=>ty_item_ids
      RETURNING VALUE(rt_ids) TYPE zif_abgagt_recoverable=>ty_item_ids
      RAISING zcx_abapgit_exception.
    METHODS collect_purge_candidate
      IMPORTING iv_operation_id TYPE string iv_dry_run TYPE abap_bool
      CHANGING cs_result TYPE zif_abgagt_recovery_service=>ty_housekeeping_result
               ct_ids TYPE ty_operation_ids.
    METHODS fingerprint
      IMPORTING iv_payload TYPE string
      RETURNING VALUE(rv_digest) TYPE string
      RAISING zcx_abapgit_exception.
    METHODS format_time
      IMPORTING iv_timestamp TYPE timestampl
      RETURNING VALUE(rv_time) TYPE string.
    METHODS get_now RETURNING VALUE(rv_timestamp) TYPE timestampl.
    METHODS uuid_to_raw
      IMPORTING iv_id TYPE string
      RETURNING VALUE(rv_uuid) TYPE sysuuid_x16
      RAISING zcx_abapgit_exception.
    METHODS uuid_to_text
      IMPORTING iv_uuid TYPE sysuuid_x16
      RETURNING VALUE(rv_id) TYPE string
      RAISING zcx_abapgit_exception.
    METHODS set_error
      IMPORTING ix_error TYPE REF TO cx_root
      CHANGING cs_result TYPE zif_abgagt_recovery_service=>ty_result.
ENDCLASS.

CLASS zcl_abgagt_recovery_service IMPLEMENTATION.
  METHOD constructor.
    mo_factory = COND #( WHEN io_factory IS BOUND THEN io_factory
                         ELSE zcl_abgagt_cmd_factory=>get_instance( ) ).
  ENDMETHOD.

  METHOD get_adapter.
    DATA(lo_command) = mo_factory->get_command( to_upper( iv_command ) ).
    IF lo_command IS NOT BOUND.
      zcx_abapgit_exception=>raise( 'UNSUPPORTED_OPERATION: command is not registered' ).
    ENDIF.
    TRY.
        ro_adapter ?= lo_command.
      CATCH cx_sy_move_cast_error.
        zcx_abapgit_exception=>raise( 'UNSUPPORTED_OPERATION: command has no recovery implementation' ).
    ENDTRY.
  ENDMETHOD.

  METHOD fingerprint.
    TRY.
        DATA(lv_bytes) = cl_abap_message_digest=>string_to_xstring( iv_payload ).
        cl_abap_message_digest=>calculate_hash_for_raw(
          EXPORTING if_algorithm = 'SHA256' if_data = lv_bytes
          IMPORTING ef_hashstring = rv_digest ).
      CATCH cx_root.
        zcx_abapgit_exception=>raise( 'INTEGRITY_ERROR: exact UTF-8 SHA-256 calculation failed' ).
    ENDTRY.
    rv_digest = to_lower( rv_digest ).
    IF strlen( rv_digest ) <> 64 OR rv_digest CN '0123456789abcdef'.
      zcx_abapgit_exception=>raise( 'INTEGRITY_ERROR: invalid SHA-256 result; no fallback permitted' ).
    ENDIF.
  ENDMETHOD.

  METHOD uuid_to_raw.
    IF iv_id IS INITIAL.
      RETURN.
    ENDIF.
    IF NOT matches( val = iv_id
      pcre = `\A[0-9a-fA-F]{8}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{12}\z` ).
      zcx_abapgit_exception=>raise( 'INVALID_REQUEST: invalid operation ID' ).
    ENDIF.
    TRY.
        cl_system_uuid=>convert_uuid_c36_static(
          EXPORTING uuid = CONV sysuuid_c36( to_upper( iv_id ) ) IMPORTING uuid_x16 = rv_uuid ).
      CATCH cx_uuid_error.
        zcx_abapgit_exception=>raise( 'INVALID_REQUEST: operation ID conversion failed' ).
    ENDTRY.
  ENDMETHOD.

  METHOD uuid_to_text.
    IF iv_uuid IS INITIAL.
      RETURN.
    ENDIF.
    TRY.
        DATA lv_id TYPE sysuuid_c36.
        cl_system_uuid=>convert_uuid_x16_static(
          EXPORTING uuid = iv_uuid IMPORTING uuid_c36 = lv_id ).
        rv_id = to_lower( lv_id ).
      CATCH cx_uuid_error.
        zcx_abapgit_exception=>raise( 'INTEGRITY_ERROR: stored operation ID conversion failed' ).
    ENDTRY.
  ENDMETHOD.

  METHOD load_operation.
    IF NOT matches( val = iv_operation_id
                    pcre = `\A[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}\z` ).
      zcx_abapgit_exception=>raise( 'INVALID_REQUEST: invalid operation ID' ).
    ENDIF.
    DATA(lv_uuid) = uuid_to_raw( iv_operation_id ).
    SELECT SINGLE mandt, op_id, command, operation, adapter_version, status,
      item_count, target_summary, target_kind, target_name, description, created_at, requested_by,
      applied_at, payload, payload_sha, receipt, backup_state, recover_until,
      retention_mode, retention_days, purged_at, purged_by
      FROM zabgagt_op WHERE op_id = @lv_uuid
      INTO CORRESPONDING FIELDS OF @rs_row.
    IF sy-subrc <> 0.
      zcx_abapgit_exception=>raise( 'NOT_FOUND: operation not found in the authenticated client' ).
    ENDIF.
    IF rs_row-requested_by <> sy-uname.
      AUTHORITY-CHECK OBJECT 'S_TABU_NAM' ID 'TABLE' FIELD 'ZABGAGT_OP' ID 'ACTVT' FIELD '03'.
      IF sy-subrc <> 0.
        zcx_abapgit_exception=>raise( 'NOT_AUTHORIZED: operation belongs to another user' ).
      ENDIF.
    ENDIF.
  ENDMETHOD.

  METHOD read_envelope.
    IF is_row-payload IS INITIAL OR fingerprint( is_row-payload ) <> is_row-payload_sha.
      zcx_abapgit_exception=>raise( 'INTEGRITY_ERROR: operation payload is absent or changed' ).
    ENDIF.
    TRY.
        /ui2/cl_json=>deserialize( EXPORTING json = is_row-payload CHANGING data = rs_envelope ).
      CATCH cx_root.
        zcx_abapgit_exception=>raise( 'INTEGRITY_ERROR: operation envelope cannot be decoded' ).
    ENDTRY.
    IF rs_envelope-operation_id <> uuid_to_text( is_row-op_id )
       OR rs_envelope-command <> is_row-command OR rs_envelope-operation <> is_row-operation
       OR rs_envelope-adapter_version <> is_row-adapter_version
       OR rs_envelope-client <> sy-mandt OR rs_envelope-requested_by <> is_row-requested_by
       OR rs_envelope-created_at <> is_row-created_at
       OR rs_envelope-proposal-item_count <> is_row-item_count
       OR rs_envelope-proposal-target_summary <> is_row-target_summary
       OR rs_envelope-proposal-target_kind <> is_row-target_kind
       OR rs_envelope-proposal-target_name <> is_row-target_name
       OR rs_envelope-annotations-description <> is_row-description
       OR rs_envelope-policy-retention_mode <> is_row-retention_mode
       OR rs_envelope-policy-retention_days <> is_row-retention_days.
      zcx_abapgit_exception=>raise( 'INTEGRITY_ERROR: journal metadata differs from the frozen envelope' ).
    ENDIF.
  ENDMETHOD.

  METHOD normalize_annotations.
    rs_annotations = is_annotations.
    IF strlen( is_annotations-description ) > 200 OR strlen( is_annotations-notes ) > 2000
       OR contains( val = is_annotations-description pcre = `[\x00-\x1f\x7f]` )
       OR contains( val = is_annotations-notes pcre = `[\x00-\x08\x0b\x0c\x0e-\x1f\x7f]` ).
      zcx_abapgit_exception=>raise( 'INVALID_REQUEST: annotations exceed text limits or contain unsafe controls' ).
    ENDIF.
    rs_annotations-description = shift_right( val = shift_left( val = is_annotations-description ) ).
    IF ( is_annotations-description IS NOT INITIAL AND rs_annotations-description IS INITIAL )
       OR ( is_annotations-notes IS NOT INITIAL AND matches( val = is_annotations-notes pcre = `\s*` ) ).
      zcx_abapgit_exception=>raise( 'INVALID_REQUEST: supplied annotations must not be blank' ).
    ENDIF.
  ENDMETHOD.

  METHOD check_policy.
    IF is_policy-recovery_relevant <> abap_true OR is_policy-atomic_supported <> abap_true
       OR is_policy-adapter_version <= 0 OR is_policy-max_items <= 0
       OR is_policy-max_payload_bytes <= 0.
      zcx_abapgit_exception=>raise( 'UNSUPPORTED_OPERATION: recovery or atomic execution is not supported' ).
    ENDIF.
    CASE is_policy-retention_mode.
      WHEN 'until_admin_purge'.
        IF is_policy-retention_days <> 0.
          zcx_abapgit_exception=>raise( 'INVALID_REQUEST: administrator-purge policy cannot have a deadline' ).
        ENDIF.
      WHEN 'days'.
        IF is_policy-retention_days <= 0 OR is_policy-retention_days > 36500.
          zcx_abapgit_exception=>raise( 'INVALID_REQUEST: invalid recovery retention interval' ).
        ENDIF.
      WHEN OTHERS.
        zcx_abapgit_exception=>raise( 'UNSUPPORTED_OPERATION: administrator must select a recovery policy' ).
    ENDCASE.
  ENDMETHOD.

  METHOD store_record.
    check_policy( is_envelope-policy ).
    IF is_envelope-proposal-item_count <= 0
       OR is_envelope-proposal-item_count > is_envelope-policy-max_items
       OR is_envelope-proposal-item_count <> lines( is_envelope-proposal-item_ids )
       OR is_envelope-proposal-payload_json IS INITIAL.
      zcx_abapgit_exception=>raise( 'BATCH_LIMIT_EXCEEDED: invalid or oversized proposal' ).
    ENDIF.
    DATA lt_ids TYPE HASHED TABLE OF string WITH UNIQUE KEY table_line.
    LOOP AT is_envelope-proposal-item_ids INTO DATA(lv_id).
      IF lv_id IS INITIAL OR matches( val = lv_id pcre = `\s*` )
         OR contains( val = lv_id pcre = `[\x00-\x1f\x7f]` ).
        zcx_abapgit_exception=>raise( 'INTEGRITY_ERROR: invalid proposal item identity' ).
      ENDIF.
      INSERT lv_id INTO TABLE lt_ids.
      IF sy-subrc <> 0.
        zcx_abapgit_exception=>raise( 'INTEGRITY_ERROR: duplicate proposal item identity' ).
      ENDIF.
    ENDLOOP.
    IF strlen( is_envelope-command ) > 30 OR strlen( is_envelope-operation ) > 20
       OR strlen( is_envelope-proposal-target_summary ) > 200
       OR NOT matches( val = is_envelope-proposal-target_kind pcre = `\A[A-Z0-9]{1,4}\z` )
       OR is_envelope-proposal-target_name IS INITIAL
       OR strlen( is_envelope-proposal-target_name ) > 120.
      zcx_abapgit_exception=>raise( 'UNSUPPORTED_OPERATION: proposal metadata exceeds journal capacity' ).
    ENDIF.
    rs_row = VALUE #( mandt = sy-mandt command = is_envelope-command
      operation = is_envelope-operation adapter_version = is_envelope-adapter_version
      status = 'APPLIED'
      item_count = is_envelope-proposal-item_count target_summary = is_envelope-proposal-target_summary
      target_kind = is_envelope-proposal-target_kind target_name = is_envelope-proposal-target_name
      description = is_envelope-annotations-description
      created_at = is_envelope-created_at requested_by = sy-uname
      backup_state = 'AVAILABLE'
      retention_mode = is_envelope-policy-retention_mode
      retention_days = is_envelope-policy-retention_days ).
    TRY.
        rs_row-op_id = cl_system_uuid=>create_uuid_x16_static( ).
      CATCH cx_root.
        zcx_abapgit_exception=>raise( 'EXECUTION_ERROR: operation ID generation failed' ).
    ENDTRY.
    IF rs_row-op_id IS INITIAL.
      zcx_abapgit_exception=>raise( 'EXECUTION_ERROR: operation ID generation returned an empty UUID' ).
    ENDIF.
    DATA(ls_envelope) = is_envelope.
    ls_envelope-operation_id = uuid_to_text( rs_row-op_id ).
    rs_row-payload = /ui2/cl_json=>serialize( data = ls_envelope compress = abap_true
      pretty_name = /ui2/cl_json=>pretty_mode-low_case ).
    TRY.
        DATA(lv_payload_bytes) = cl_abap_message_digest=>string_to_xstring( rs_row-payload ).
      CATCH cx_abap_message_digest.
        zcx_abapgit_exception=>raise( 'INTEGRITY_ERROR: exact UTF-8 envelope conversion failed' ).
    ENDTRY.
    IF xstrlen( lv_payload_bytes ) > is_envelope-policy-max_payload_bytes.
      zcx_abapgit_exception=>raise( 'BATCH_LIMIT_EXCEEDED: complete envelope exceeds the byte limit' ).
    ENDIF.
    rs_row-payload_sha = fingerprint( rs_row-payload ).
    INSERT zabgagt_op FROM @rs_row.
    IF sy-subrc <> 0.
      zcx_abapgit_exception=>raise( 'EXECUTION_ERROR: proposal could not be journaled' ).
    ENDIF.
  ENDMETHOD.

  METHOD read_outcome.
    TRY.
        /ui2/cl_json=>deserialize( EXPORTING json = is_row-receipt CHANGING data = rs_outcome ).
      CATCH cx_root.
        zcx_abapgit_exception=>raise( 'INTEGRITY_ERROR: recorded outcome cannot be decoded' ).
    ENDTRY.
    IF rs_outcome-item_ids IS INITIAL AND is_row-status = 'APPLIED' AND is_row-payload IS NOT INITIAL.
      " Preserve committed snapshots from the former workflow without rewriting their bytes.
      DATA: BEGIN OF ls_legacy, affected_items TYPE i, END OF ls_legacy.
      /ui2/cl_json=>deserialize( EXPORTING json = is_row-receipt CHANGING data = ls_legacy ).
      DATA(ls_original) = read_envelope( is_row ).
      IF ls_legacy-affected_items = is_row-item_count.
        rs_outcome-item_ids = ls_original-proposal-item_ids.
        rs_outcome-execution_json = is_row-receipt.
      ENDIF.
    ENDIF.
    IF lines( rs_outcome-item_ids ) <> is_row-item_count OR rs_outcome-execution_json IS INITIAL.
      zcx_abapgit_exception=>raise( 'INTEGRITY_ERROR: recorded outcome has invalid items' ).
    ENDIF.
    DATA lt_seen TYPE HASHED TABLE OF string WITH UNIQUE KEY table_line.
    LOOP AT rs_outcome-item_ids INTO DATA(lv_id).
      IF lv_id IS INITIAL.
        zcx_abapgit_exception=>raise( 'INTEGRITY_ERROR: empty recorded item' ).
      ENDIF.
      INSERT lv_id INTO TABLE lt_seen.
      IF sy-subrc <> 0.
        zcx_abapgit_exception=>raise( 'INTEGRITY_ERROR: duplicate recorded item' ).
      ENDIF.
    ENDLOOP.
    IF is_row-payload IS NOT INITIAL.
      DATA(ls_envelope) = read_envelope( is_row ).
      IF rs_outcome-item_ids <> ls_envelope-proposal-item_ids.
        zcx_abapgit_exception=>raise( 'INTEGRITY_ERROR: outcome items differ from the snapshot' ).
      ENDIF.
    ENDIF.
    CLEAR lt_seen.
    LOOP AT rs_outcome-recovered_ids INTO lv_id.
      IF NOT line_exists( rs_outcome-item_ids[ table_line = lv_id ] ).
        zcx_abapgit_exception=>raise( 'INTEGRITY_ERROR: unknown recovered item' ).
      ENDIF.
      INSERT lv_id INTO TABLE lt_seen.
      IF sy-subrc <> 0.
        zcx_abapgit_exception=>raise( 'INTEGRITY_ERROR: duplicate recovered item' ).
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD remaining_items.
    DATA(lt_requested) = COND zif_abgagt_recoverable=>ty_item_ids(
      WHEN it_requested IS INITIAL THEN is_outcome-item_ids ELSE it_requested ).
    DATA lt_seen TYPE HASHED TABLE OF string WITH UNIQUE KEY table_line.
    LOOP AT lt_requested INTO DATA(lv_id).
      IF NOT line_exists( is_outcome-item_ids[ table_line = lv_id ] ).
        zcx_abapgit_exception=>raise( 'INVALID_REQUEST: unknown recovery item' ).
      ENDIF.
      INSERT lv_id INTO TABLE lt_seen.
      IF sy-subrc <> 0.
        zcx_abapgit_exception=>raise( 'INVALID_REQUEST: duplicate recovery item' ).
      ENDIF.
    ENDLOOP.
    LOOP AT is_outcome-item_ids INTO lv_id.
      IF line_exists( lt_seen[ table_line = lv_id ] ) AND NOT line_exists( is_outcome-recovered_ids[ table_line = lv_id ] ).
        APPEND lv_id TO rt_ids.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD finish_change.
    TRY.
        DATA(lo_reader) = cl_sxml_string_reader=>create( cl_abap_codepage=>convert_to( is_effects-receipt_json ) ).
        DATA(lo_node) = lo_reader->read_next_node( ).
        IF lo_node IS NOT BOUND OR lo_node->type <> if_sxml_node=>co_nt_element_open.
          zcx_abapgit_exception=>raise( 'EXECUTION_ERROR: domain receipt must be an object' ).
        ENDIF.
        DATA(lo_open) = CAST if_sxml_open_element( lo_node ).
        IF lo_open->qname-name <> 'object'.
          zcx_abapgit_exception=>raise( 'EXECUTION_ERROR: domain receipt must be an object' ).
        ENDIF.
        WHILE lo_reader->node_type <> if_sxml_node=>co_nt_final.
          lo_reader->next_node( ).
        ENDWHILE.
      CATCH cx_root.
        zcx_abapgit_exception=>raise( 'EXECUTION_ERROR: domain receipt is invalid; nothing committed' ).
    ENDTRY.
    cs_outcome-execution_json = is_effects-receipt_json.
    cs_row-receipt = /ui2/cl_json=>serialize( data = cs_outcome compress = abap_true
      pretty_name = /ui2/cl_json=>pretty_mode-low_case ).
    UPDATE zabgagt_op FROM @cs_row.
    IF sy-subrc <> 0.
      zcx_abapgit_exception=>raise( 'EXECUTION_ERROR: outcome could not be recorded' ).
    ENDIF.
  ENDMETHOD.

  METHOD format_time.
    IF iv_timestamp IS INITIAL.
      RETURN.
    ENDIF.
    rv_time = |{ iv_timestamp TIMESTAMP = ISO TIMEZONE = 'UTC' }Z|.
    REPLACE ALL OCCURRENCES OF ',' IN rv_time WITH '.'.
  ENDMETHOD.

  METHOD get_now.
    TEST-SEAM recovery_clock.
      GET TIME STAMP FIELD rv_timestamp.
    END-TEST-SEAM.
  ENDMETHOD.

  METHOD make_result.
    rs_result = VALUE #( success = abap_true command = is_row-command operation = is_row-operation
      operation_id = uuid_to_text( is_row-op_id ) status = is_row-status
      target_summary = is_row-target_summary item_count = is_row-item_count
      target_kind = CONV #( is_row-target_kind ) target_name = is_row-target_name description = is_row-description
      recovery_policy = VALUE #( mode = CONV #( is_row-retention_mode ) days = is_row-retention_days )
      executed_at = format_time( is_row-applied_at ) backup_state = is_row-backup_state
      recover_until = format_time( is_row-recover_until ) digest = is_row-payload_sha
      receipt_json = `` ).
    IF is_row-status <> 'APPLIED' AND is_row-status <> 'RECOVERED'.
      rs_result-message = 'Historical preparation only; direct recovery requires a committed change'.
      RETURN.
    ENDIF.
    DATA(ls_outcome) = read_outcome( is_row ).
    rs_result-item_ids = ls_outcome-item_ids.
    rs_result-recovered_item_ids = ls_outcome-recovered_ids.
    rs_result-receipt_json = ls_outcome-execution_json.
    IF is_row-payload IS NOT INITIAL.
      TRY.
          DATA(ls_envelope) = read_envelope( is_row ).
          rs_result-recovery_policy = VALUE #( mode = ls_envelope-policy-retention_mode
            days = ls_envelope-policy-retention_days ).
          rs_result-item_ids = ls_envelope-proposal-item_ids.
          IF is_row-status <> 'RECOVERED'.
            rs_result-recovery_options = ls_envelope-proposal-recovery_options.
          ENDIF.
        CATCH zcx_abapgit_exception INTO DATA(lx_error).
          rs_result-success = abap_false.
          rs_result-code = 'INTEGRITY_ERROR'.
          rs_result-error = lx_error->get_text( ).
      ENDTRY.
    ENDIF.
    DATA(lv_now) = get_now( ).
    IF is_row-backup_state = 'AVAILABLE' AND is_row-recover_until IS NOT INITIAL
       AND lv_now >= is_row-recover_until.
      rs_result-backup_state = 'EXPIRED'.
      CLEAR: rs_result-item_ids, rs_result-recovery_options.
    ENDIF.
  ENDMETHOD.

  METHOD lock_operation.
    DATA(lv_key) = CONV rstable-varkey( |{ sy-mandt }{ iv_operation_id }| ).
    CALL FUNCTION 'ENQUEUE_E_TABLE'
      EXPORTING tabname = 'ZABGAGT_OP' varkey = lv_key _scope = '1' _wait = abap_false
      EXCEPTIONS foreign_lock = 1 system_failure = 2 OTHERS = 3.
    IF sy-subrc <> 0.
      zcx_abapgit_exception=>raise( 'STALE: operation is busy; no execution was attempted' ).
    ENDIF.
  ENDMETHOD.

  METHOD unlock_operation.
    DATA(lv_key) = CONV rstable-varkey( |{ sy-mandt }{ iv_operation_id }| ).
    CALL FUNCTION 'DEQUEUE_E_TABLE'
      EXPORTING tabname = 'ZABGAGT_OP' varkey = lv_key _scope = '1'.
  ENDMETHOD.

  METHOD check_source.
    DATA(lv_now) = get_now( ).
    IF is_row-status <> 'APPLIED' AND is_row-status <> 'RECOVERED'.
      zcx_abapgit_exception=>raise( 'UNSUPPORTED_OPERATION: recovery requires a recorded change' ).
    ENDIF.
    IF is_row-backup_state = 'PURGED'.
      zcx_abapgit_exception=>raise( 'RECOVERY_PURGED: source recovery payload has been purged' ).
    ENDIF.
    IF is_row-backup_state <> 'AVAILABLE' OR is_row-payload IS INITIAL.
      zcx_abapgit_exception=>raise( 'INTEGRITY_ERROR: source recovery payload is unavailable' ).
    ENDIF.
    IF is_row-recover_until IS NOT INITIAL AND lv_now >= is_row-recover_until.
      zcx_abapgit_exception=>raise( 'RECOVERY_EXPIRED: source recovery deadline has passed' ).
    ENDIF.
  ENDMETHOD.

  METHOD check_admin.
    TEST-SEAM recovery_admin.
      AUTHORITY-CHECK OBJECT 'S_TABU_NAM' ID 'TABLE' FIELD 'ZABGAGT_OP' ID 'ACTVT' FIELD '02'.
      IF sy-subrc <> 0.
        zcx_abapgit_exception=>raise( 'NOT_AUTHORIZED: journal housekeeping requires administrator authorization' ).
      ENDIF.
    END-TEST-SEAM.
  ENDMETHOD.

  METHOD zif_abgagt_recovery_service~list.
    TRY.
        IF ( iv_object_type IS INITIAL AND iv_object_name IS INITIAL )
           OR ( iv_object_type IS NOT INITIAL AND NOT matches( val = to_upper( iv_object_type ) pcre = `\A[A-Z0-9]{1,4}\z` ) )
           OR strlen( iv_object_name ) > 120
           OR iv_object_name <> shift_right( val = shift_left( val = iv_object_name ) )
           OR contains( val = iv_object_name pcre = `[\x00-\x1f\x7f]` )
           OR iv_limit < 1 OR iv_limit > 100.
          zcx_abapgit_exception=>raise( 'INVALID_REQUEST: exact object type/name and limit 1..100 required' ).
        ENDIF.
        DATA(lv_type) = CONV trobjtype( to_upper( iv_object_type ) ).
        DATA(lv_name) = CONV zabgagt_op-target_name( to_upper( iv_object_name ) ).
        IF iv_before_id IS NOT INITIAL AND NOT matches( val = iv_before_id
          pcre = `\A[0-9a-fA-F]{8}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{12}\z` ).
          zcx_abapgit_exception=>raise( 'INVALID_REQUEST: invalid history cursor' ).
        ENDIF.
        DATA(lv_before) = uuid_to_raw( iv_before_id ).
        DATA(lv_has_before) = xsdbool( iv_before_id IS NOT INITIAL ).
        DATA lv_before_at TYPE timestampl.
        IF lv_has_before = abap_true.
          SELECT SINGLE created_at FROM zabgagt_op
            WHERE op_id = @lv_before AND requested_by = @sy-uname
              AND ( @lv_type = '' OR target_kind = @lv_type )
              AND ( @lv_name = '' OR target_name = @lv_name )
            INTO @lv_before_at.
          IF sy-subrc <> 0.
            zcx_abapgit_exception=>raise( 'NOT_FOUND: history cursor unavailable for this object and user' ).
          ENDIF.
        ENDIF.
        DATA(lv_count) = iv_limit + 1.
        SELECT op_id, command, operation, target_kind, target_name, description, status, item_count,
               created_at, backup_state, recover_until
          FROM zabgagt_op
          WHERE requested_by = @sy-uname
            AND ( @lv_type = '' OR target_kind = @lv_type )
            AND ( @lv_name = '' OR target_name = @lv_name )
            AND ( @lv_has_before = @abap_false OR created_at < @lv_before_at
                 OR ( created_at = @lv_before_at AND op_id < @lv_before ) )
          ORDER BY created_at DESCENDING, op_id DESCENDING
          INTO TABLE @DATA(lt_rows) UP TO @lv_count ROWS.
        DATA(lv_now) = get_now( ).
        LOOP AT lt_rows INTO DATA(ls_row) TO iv_limit.
          DATA(ls_item) = VALUE zif_abgagt_recovery_service=>ty_history_item(
            operation_id = uuid_to_text( ls_row-op_id ) command = ls_row-command
            operation = CONV string( ls_row-operation )
            object_type = ls_row-target_kind object_name = ls_row-target_name description = ls_row-description status = ls_row-status
            item_count = ls_row-item_count
            created_at = format_time( ls_row-created_at ) backup_state = ls_row-backup_state
            recover_until = format_time( ls_row-recover_until ) ).
          IF ls_row-backup_state = 'AVAILABLE' AND ls_row-recover_until IS NOT INITIAL AND lv_now >= ls_row-recover_until.
            ls_item-backup_state = 'EXPIRED'.
          ENDIF.
          APPEND ls_item TO rs_result-items.
        ENDLOOP.
        IF lines( lt_rows ) > iv_limit.
          rs_result-next_before = rs_result-items[ iv_limit ]-operation_id.
        ENDIF.
        rs_result-object_type = lv_type.
        rs_result-object_name = lv_name.
        rs_result-success = abap_true.
      CATCH cx_root INTO DATA(lx_error).
        DATA ls_error TYPE zif_abgagt_recovery_service=>ty_result.
        set_error( EXPORTING ix_error = lx_error CHANGING cs_result = ls_error ).
        rs_result-code = ls_error-code.
        rs_result-error = ls_error-error.
    ENDTRY.
  ENDMETHOD.

  METHOD zif_abgagt_recovery_service~record.
    DATA(lv_commit_started) = abap_false.
    TRY.
        DATA(ls_annotations) = normalize_annotations( is_annotations ).
        DATA(lo_adapter) = get_adapter( iv_command ).
        DATA(ls_policy) = lo_adapter->get_operation_policy(
          iv_operation = iv_operation iv_request_json = iv_request_json ).
        check_policy( ls_policy ).
        DATA(ls_proposal) = lo_adapter->prepare( iv_operation = iv_operation iv_request_json = iv_request_json ).
        DATA(ls_envelope) = VALUE ty_envelope( command = to_lower( iv_command ) operation = iv_operation
          adapter_version = ls_policy-adapter_version client = sy-mandt requested_by = sy-uname
          created_at = get_now( ) policy = ls_policy proposal = ls_proposal annotations = ls_annotations ).
        DATA(ls_row) = store_record( ls_envelope ).
        rs_result-operation_id = uuid_to_text( ls_row-op_id ).
        rs_result-conflicts = lo_adapter->validate_execution( iv_operation = iv_operation is_proposal = ls_proposal ).
        IF rs_result-conflicts IS NOT INITIAL.
          zcx_abapgit_exception=>raise( 'STALE: selected data changed; nothing was applied' ).
        ENDIF.
        DATA(ls_effects) = lo_adapter->apply( iv_operation = iv_operation is_proposal = ls_proposal ).
        IF ls_effects-affected_items <> ls_row-item_count.
          zcx_abapgit_exception=>raise( 'EXECUTION_ERROR: affected-item count differs; rolling back the whole batch' ).
        ENDIF.
        ls_row-applied_at = get_now( ).
        IF ls_policy-retention_mode = 'days'.
          ls_row-recover_until = cl_abap_tstmp=>add( tstmp = ls_row-applied_at
            secs = CONV int8( ls_policy-retention_days ) * 86400 ).
        ENDIF.
        DATA(ls_outcome) = VALUE ty_outcome( item_ids = ls_proposal-item_ids ).
        finish_change( EXPORTING is_effects = ls_effects CHANGING cs_row = ls_row cs_outcome = ls_outcome ).
        lv_commit_started = abap_true.
        TEST-SEAM target_commit.
          COMMIT WORK AND WAIT.
        END-TEST-SEAM.
        IF sy-subrc <> 0.
          zcx_abapgit_exception=>raise( 'EXECUTION_ERROR: commit outcome is uncertain; inspect the returned operation ID before retrying' ).
        ENDIF.
        rs_result = make_result( ls_row ).
      CATCH cx_root INTO DATA(lx_error).
        IF lv_commit_started = abap_false.
          ROLLBACK WORK.
        ELSE.
          rs_result-status = 'UNCERTAIN'.
        ENDIF.
        set_error( EXPORTING ix_error = lx_error CHANGING cs_result = rs_result ).
    ENDTRY.
    IF lo_adapter IS BOUND.
      TRY.
          lo_adapter->release_locks( ).
        CATCH cx_root.
          rs_result-message = 'Domain lock cleanup failed; verify remaining native protection.' .
      ENDTRY.
    ENDIF.
  ENDMETHOD.

  METHOD zif_abgagt_recovery_service~get_status.
    TRY.
        DATA(ls_row) = load_operation( iv_operation_id ).
        rs_result = make_result( ls_row ).
        IF iv_with_preview = abap_true AND rs_result-success = abap_true.
          check_source( ls_row ).
          DATA(ls_envelope) = read_envelope( ls_row ).
          DATA(lo_adapter) = get_adapter( ls_envelope-command ).
          rs_result-preview = lo_adapter->describe(
            iv_operation = ls_envelope-operation is_proposal = ls_envelope-proposal ).
          rs_result-notes = ls_envelope-annotations-notes.
        ENDIF.
      CATCH cx_root INTO DATA(lx_error).
        set_error( EXPORTING ix_error = lx_error CHANGING cs_result = rs_result ).
    ENDTRY.
  ENDMETHOD.

  METHOD zif_abgagt_recovery_service~recover.
    DATA(lv_locked) = abap_false.
    DATA(lv_commit_started) = abap_false.
    DATA lo_adapter TYPE REF TO zif_abgagt_recoverable.
    rs_result-operation_id = iv_operation_id.
    TRY.
        DATA(ls_row) = load_operation( iv_operation_id ).
        lock_operation( iv_operation_id ).
        lv_locked = abap_true.
        ls_row = load_operation( iv_operation_id ).
        DATA(ls_outcome) = read_outcome( ls_row ).
        DATA(lt_ids) = remaining_items( is_outcome = ls_outcome it_requested = it_item_ids ).
        IF lt_ids IS NOT INITIAL.
          check_source( ls_row ).
          DATA(ls_original) = read_envelope( ls_row ).
          lo_adapter = get_adapter( ls_original-command ).
          DATA(ls_proposal) = lo_adapter->prepare_recovery( iv_operation = ls_original-operation
            is_source = ls_original-proposal it_item_ids = lt_ids iv_request_json = iv_request_json ).
          DATA(ls_policy) = lo_adapter->get_operation_policy(
            iv_operation = ls_original-operation iv_request_json = ls_proposal-payload_json ).
          check_policy( ls_policy ).
          IF ls_policy-adapter_version <> ls_original-adapter_version
             OR ls_proposal-item_count <> lines( lt_ids ) OR ls_proposal-item_ids <> lt_ids.
            zcx_abapgit_exception=>raise( 'INTEGRITY_ERROR: recovery selection or adapter version differs' ).
          ENDIF.
          rs_result-conflicts = lo_adapter->validate_recovery(
            iv_operation = ls_original-operation is_proposal = ls_proposal ).
          IF rs_result-conflicts IS NOT INITIAL.
            zcx_abapgit_exception=>raise( 'RECOVERY_CONFLICT: current data differs from the recorded result; nothing was restored' ).
          ENDIF.
          DATA(ls_effects) = lo_adapter->apply_recovery( iv_operation = ls_original-operation is_proposal = ls_proposal ).
          IF ls_effects-affected_items <> lines( lt_ids ).
            zcx_abapgit_exception=>raise( 'EXECUTION_ERROR: recovered-item count differs; rolling back the whole batch' ).
          ENDIF.
          APPEND LINES OF lt_ids TO ls_outcome-recovered_ids.
          ls_row-status = COND #( WHEN lines( ls_outcome-recovered_ids ) = ls_row-item_count
            THEN 'RECOVERED' ELSE 'APPLIED' ).
          finish_change( EXPORTING is_effects = ls_effects CHANGING cs_row = ls_row cs_outcome = ls_outcome ).
          lv_commit_started = abap_true.
          TEST-SEAM recovery_commit.
            COMMIT WORK AND WAIT.
          END-TEST-SEAM.
          IF sy-subrc <> 0.
            zcx_abapgit_exception=>raise( 'EXECUTION_ERROR: recovery outcome is uncertain; inspect the returned operation ID before retrying' ).
          ENDIF.
        ENDIF.
        rs_result = make_result( ls_row ).
      CATCH cx_root INTO DATA(lx_error).
        IF lv_commit_started = abap_false.
          ROLLBACK WORK.
        ELSE.
          rs_result-status = 'UNCERTAIN'.
        ENDIF.
        set_error( EXPORTING ix_error = lx_error CHANGING cs_result = rs_result ).
    ENDTRY.
    IF lo_adapter IS BOUND.
      TRY.
          lo_adapter->release_locks( ).
        CATCH cx_root.
          rs_result-message = 'Domain lock cleanup failed; verify remaining native protection.'.
      ENDTRY.
    ENDIF.
    IF lv_locked = abap_true.
      unlock_operation( iv_operation_id ).
    ENDIF.
  ENDMETHOD.

  METHOD zif_abgagt_recovery_service~housekeeping.
    rs_result-dry_run = iv_dry_run.
    DATA lt_ids TYPE ty_operation_ids.
    TRY.
        check_admin( ).
        DATA(lv_now) = get_now( ).
        SELECT op_id FROM zabgagt_op
          WHERE purged_at = 0 AND backup_state <> 'PURGED'
            AND recover_until > 0 AND recover_until <= @lv_now
          ORDER BY op_id INTO TABLE @DATA(lt_candidates) UP TO 1000 ROWS.
        LOOP AT lt_candidates INTO DATA(ls_candidate).
          collect_purge_candidate( EXPORTING iv_operation_id = uuid_to_text( ls_candidate-op_id )
            iv_dry_run = iv_dry_run CHANGING cs_result = rs_result ct_ids = lt_ids ).
        ENDLOOP.
        IF lt_ids IS NOT INITIAL.
          DATA lr_ids TYPE RANGE OF zabgagt_op-op_id.
          lr_ids = VALUE #( FOR id IN lt_ids ( sign = 'I' option = 'EQ' low = id-id ) ).
          DATA(lv_empty) = VALUE string( ).
          UPDATE zabgagt_op SET payload = @lv_empty, backup_state = 'PURGED',
            purged_at = @lv_now, purged_by = @sy-uname
            WHERE op_id IN @lr_ids AND recover_until > 0 AND recover_until <= @lv_now.
          IF sy-subrc <> 0 OR sy-dbcnt <> lines( lt_ids ).
            zcx_abapgit_exception=>raise( 'EXECUTION_ERROR: protected payload batch could not be purged' ).
          ENDIF.
          COMMIT WORK AND WAIT.
          IF sy-subrc <> 0.
            zcx_abapgit_exception=>raise( 'EXECUTION_ERROR: purge commit could not be confirmed' ).
          ENDIF.
          rs_result-purged = lines( lt_ids ).
        ENDIF.
        rs_result-success = xsdbool( rs_result-failed = 0 ).
        IF rs_result-failed > 0.
          rs_result-code = 'EXECUTION_ERROR'.
          rs_result-error = 'One or more recovery payloads could not be purged safely; inspect the journal and retry housekeeping'.
        ENDIF.
      CATCH cx_root INTO DATA(lx_error).
        ROLLBACK WORK.
        rs_result-failed += lines( lt_ids ).
        DATA ls_error TYPE zif_abgagt_recovery_service=>ty_result.
        set_error( EXPORTING ix_error = lx_error CHANGING cs_result = ls_error ).
        rs_result-code = ls_error-code.
        rs_result-error = ls_error-error.
    ENDTRY.
    LOOP AT lt_ids INTO DATA(lv_id).
      unlock_operation( lv_id-text ).
    ENDLOOP.
  ENDMETHOD.

  METHOD collect_purge_candidate.
    " Hold each eligible operation lock until the single bounded bulk update commits.
    DATA(lv_locked) = abap_false.
    TRY.
        lock_operation( iv_operation_id ).
        lv_locked = abap_true.
        DATA(ls_row) = load_operation( iv_operation_id ).
        DATA(lv_now) = get_now( ).
        IF ls_row-payload IS INITIAL OR ls_row-recover_until IS INITIAL OR ls_row-recover_until > lv_now.
          cs_result-skipped += 1.
        ELSE.
          cs_result-eligible += 1.
          IF iv_dry_run = abap_false.
            APPEND VALUE #( id = ls_row-op_id text = iv_operation_id ) TO ct_ids.
            lv_locked = abap_false.
          ENDIF.
        ENDIF.
      CATCH cx_root INTO DATA(lx_candidate).
        IF lx_candidate->get_text( ) CP 'STALE:*'.
          cs_result-skipped += 1.
        ELSE.
          cs_result-failed += 1.
        ENDIF.
    ENDTRY.
    IF lv_locked = abap_true.
      unlock_operation( iv_operation_id ).
    ENDIF.
  ENDMETHOD.

  METHOD set_error.
    cs_result-success = abap_false.
    cs_result-error = ix_error->get_text( ).
    cs_result-code = substring_before( val = cs_result-error sub = ':' ).
    CASE cs_result-code.
      WHEN 'INVALID_REQUEST' OR 'INVALID_CONFIGURATION' OR 'NOT_FOUND' OR 'UNSUPPORTED_OPERATION'
        OR 'BATCH_LIMIT_EXCEEDED' OR 'NOT_AUTHORIZED'
        OR 'STALE' OR 'RECOVERY_CONFLICT' OR 'SCHEMA_CHANGED'
        OR 'RECOVERY_EXPIRED' OR 'RECOVERY_PURGED' OR 'INTEGRITY_ERROR'
        OR 'TRANSPORT_ERROR' OR 'EXECUTION_ERROR'.
        RETURN.
      WHEN OTHERS.
        cs_result-code = 'EXECUTION_ERROR'.
    ENDCASE.
  ENDMETHOD.
ENDCLASS.
