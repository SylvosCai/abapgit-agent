CLASS zcl_abgagt_command_customize DEFINITION PUBLIC FINAL CREATE PUBLIC.
  PUBLIC SECTION.
    INTERFACES zif_abgagt_command.
    INTERFACES zif_abgagt_recoverable.
    TYPES: BEGIN OF ty_field_value,
             field TYPE string,
             value TYPE string,
           END OF ty_field_value.
    TYPES ty_field_values TYPE STANDARD TABLE OF ty_field_value WITH EMPTY KEY.
    TYPES ty_keys TYPE STANDARD TABLE OF ty_field_values WITH EMPTY KEY.
    TYPES: BEGIN OF ty_customize_params,
             action TYPE string,
             table_name TYPE string,
             field_values TYPE ty_field_values,
             keys TYPE ty_keys,
             transport TYPE string,
             no_transport TYPE abap_bool,
             description TYPE string,
             notes TYPE string,
           END OF ty_customize_params.
    METHODS constructor IMPORTING io_service TYPE REF TO zif_abgagt_recovery_service OPTIONAL.
    CLASS-METHODS parse_params
      IMPORTING iv_json TYPE string
      RETURNING VALUE(rs_params) TYPE ty_customize_params
      RAISING zcx_abapgit_exception.
  PRIVATE SECTION.
    TYPES: BEGIN OF ty_field,
             fieldname TYPE fieldname,
             keyflag TYPE abap_bool,
             datatype TYPE dd03l-datatype,
             inttype TYPE dd03l-inttype,
             intlen TYPE dd03l-intlen,
             leng TYPE dd03l-leng,
             decimals TYPE dd03l-decimals,
             rollname TYPE rollname,
           END OF ty_field.
    TYPES ty_fields TYPE STANDARD TABLE OF ty_field WITH EMPTY KEY.
    TYPES: BEGIN OF ty_metadata,
             table_name TYPE string,
             fields TYPE ty_fields,
             projection TYPE string,
             client_field TYPE string,
             schema_digest TYPE string,
             policy_digest TYPE string,
             client_edit TYPE t000-cccoractiv,
             transport_required TYPE abap_bool,
             package TYPE devclass,
             policy TYPE zif_abgagt_recoverable=>ty_policy,
           END OF ty_metadata.
    TYPES: BEGIN OF ty_item,
             item_id TYPE string,
             keys TYPE ty_field_values,
             before_exists TYPE abap_bool,
             before TYPE ty_field_values,
             after_exists TYPE abap_bool,
             after TYPE ty_field_values,
           END OF ty_item.
    TYPES ty_items TYPE STANDARD TABLE OF ty_item WITH EMPTY KEY.
    TYPES: BEGIN OF ty_snapshot,
             table_name TYPE string,
             schema_digest TYPE string,
             policy_digest TYPE string,
             transport TYPE string,
             transport_request TYPE string,
             no_transport TYPE abap_bool,
             recovery TYPE abap_bool,
             items TYPE ty_items,
           END OF ty_snapshot.
    DATA mo_service TYPE REF TO zif_abgagt_recovery_service.
    DATA mv_locked_table TYPE tabname.
    CLASS-METHODS validate_params CHANGING cs_params TYPE ty_customize_params RAISING zcx_abapgit_exception.
    CLASS-METHODS fingerprint IMPORTING iv_json TYPE string RETURNING VALUE(rv_hash) TYPE string RAISING zcx_abapgit_exception.
    CLASS-METHODS check_name IMPORTING iv_name TYPE string RAISING zcx_abapgit_exception.
    CLASS-METHODS check_pairs IMPORTING it_values TYPE ty_field_values RAISING zcx_abapgit_exception.
    CLASS-METHODS metadata IMPORTING iv_table TYPE string RETURNING VALUE(rs_meta) TYPE ty_metadata RAISING zcx_abapgit_exception.
    CLASS-METHODS check_authority IMPORTING is_meta TYPE ty_metadata RAISING zcx_abapgit_exception.
    CLASS-METHODS check_client CHANGING cs_meta TYPE ty_metadata RAISING zcx_abapgit_exception.
    CLASS-METHODS shared_policy RETURNING VALUE(rs_policy) TYPE zif_abgagt_recoverable=>ty_policy
      RAISING zcx_abapgit_exception.
    CLASS-METHODS field_value IMPORTING iv_value TYPE any is_field TYPE ty_field RETURNING VALUE(rv_value) TYPE string RAISING zcx_abapgit_exception.
    CLASS-METHODS encode_row IMPORTING is_meta TYPE ty_metadata is_row TYPE any iv_keys_only TYPE abap_bool DEFAULT abap_false RETURNING VALUE(rt_values) TYPE ty_field_values RAISING zcx_abapgit_exception.
    CLASS-METHODS assign_values IMPORTING is_meta TYPE ty_metadata it_values TYPE ty_field_values iv_snapshot TYPE abap_bool DEFAULT abap_false CHANGING cs_row TYPE any RAISING zcx_abapgit_exception.
    CLASS-METHODS key_row IMPORTING is_meta TYPE ty_metadata it_values TYPE ty_field_values iv_keys_only TYPE abap_bool RETURNING VALUE(rr_row) TYPE REF TO data RAISING zcx_abapgit_exception.
    CLASS-METHODS read_row IMPORTING is_meta TYPE ty_metadata it_keys TYPE ty_field_values iv_lock TYPE abap_bool DEFAULT abap_false EXPORTING ev_found TYPE abap_bool RETURNING VALUE(rr_row) TYPE REF TO data RAISING zcx_abapgit_exception.
    CLASS-METHODS check_nulls IMPORTING is_meta TYPE ty_metadata iv_where TYPE string RAISING zcx_abapgit_exception.
    CLASS-METHODS check_numeric IMPORTING is_field TYPE ty_field iv_value TYPE string RAISING zcx_abapgit_exception.
    CLASS-METHODS read_snapshot IMPORTING is_proposal TYPE zif_abgagt_recoverable=>ty_proposal RETURNING VALUE(rs_snapshot) TYPE ty_snapshot RAISING zcx_abapgit_exception.
    CLASS-METHODS transport_keys IMPORTING is_snapshot TYPE ty_snapshot RETURNING VALUE(rt_keys) TYPE string_table RAISING zcx_abapgit_exception.
    CLASS-METHODS proposal IMPORTING is_snapshot TYPE ty_snapshot is_meta TYPE ty_metadata RETURNING VALUE(rs_proposal) TYPE zif_abgagt_recoverable=>ty_proposal RAISING zcx_abapgit_exception.
    METHODS validate IMPORTING is_proposal TYPE zif_abgagt_recoverable=>ty_proposal RETURNING VALUE(rt_conflicts) TYPE zif_abgagt_recoverable=>ty_conflicts RAISING zcx_abapgit_exception.
    METHODS apply_items IMPORTING is_proposal TYPE zif_abgagt_recoverable=>ty_proposal RETURNING VALUE(rs_effects) TYPE zif_abgagt_recoverable=>ty_effects RAISING zcx_abapgit_exception.
    CLASS-METHODS apply_item IMPORTING is_meta TYPE ty_metadata is_item TYPE ty_item RAISING zcx_abapgit_exception.
ENDCLASS.

CLASS zcl_abgagt_command_customize IMPLEMENTATION.
  METHOD constructor.
    mo_service = COND #( WHEN io_service IS BOUND THEN io_service ELSE NEW zcl_abgagt_recovery_service( ) ).
  ENDMETHOD.
  METHOD zif_abgagt_command~get_name.
    rv_name = zif_abgagt_command=>gc_customize.
  ENDMETHOD.
  METHOD zif_abgagt_command~execute.
    DATA(lv_dispatched) = abap_false.
    TRY.
        DATA ls_params TYPE ty_customize_params.
        IF is_param IS SUPPLIED.
          ls_params = CORRESPONDING #( is_param ).
        ENDIF.
        ls_params = parse_params( /ui2/cl_json=>serialize( data = ls_params pretty_name = /ui2/cl_json=>pretty_mode-low_case compress = abap_true ) ).
        DATA(lv_operation) = COND string( WHEN ls_params-action = 'record_set' THEN 'set' ELSE 'delete' ).
        lv_dispatched = abap_true.
        DATA(ls_result) = mo_service->record( iv_command = 'customize' iv_operation = lv_operation
          iv_request_json = /ui2/cl_json=>serialize( data = ls_params pretty_name = /ui2/cl_json=>pretty_mode-low_case )
          is_annotations = VALUE #( description = ls_params-description notes = ls_params-notes ) ).
        rv_result = zcl_abgagt_command_operation=>serialize_result( is_result = ls_result iv_with_preview = abap_false ).
      CATCH zcx_abapgit_exception INTO DATA(lx_request).
        DATA ls_error TYPE zif_abgagt_recovery_service=>ty_result.
        ls_error-code = COND #( WHEN lv_dispatched = abap_true THEN 'EXECUTION_ERROR' ELSE 'INVALID_REQUEST' ).
        ls_error-error = lx_request->get_text( ).
        IF lv_dispatched = abap_true.
          ls_error-operation_id = ls_result-operation_id.
          ls_error-status = 'UNCERTAIN'.
        ENDIF.
        rv_result = /ui2/cl_json=>serialize( data = ls_error pretty_name = /ui2/cl_json=>pretty_mode-low_case ).
    ENDTRY.
  ENDMETHOD.
  METHOD check_name.
    IF strlen( iv_name ) > 30 OR NOT matches( val = iv_name regex = '[A-Z_/][A-Z0-9_/]{0,29}' ).
      zcx_abapgit_exception=>raise( 'INVALID_REQUEST: invalid DDIC name' ).
    ENDIF.
  ENDMETHOD.
  METHOD check_pairs.
    DATA lt_names TYPE HASHED TABLE OF string WITH UNIQUE KEY table_line.
    LOOP AT it_values INTO DATA(ls_value).
      check_name( to_upper( ls_value-field ) ).
      INSERT to_upper( ls_value-field ) INTO TABLE lt_names.
      IF sy-subrc <> 0.
        zcx_abapgit_exception=>raise( 'INVALID_REQUEST: duplicate field' ).
      ENDIF.
    ENDLOOP.
  ENDMETHOD.
  METHOD parse_params.
    IF strlen( iv_json ) > 1048576.
      zcx_abapgit_exception=>raise( 'BATCH_LIMIT_EXCEEDED: request exceeds parser capacity' ).
    ENDIF.
    DATA lt_root TYPE HASHED TABLE OF string WITH UNIQUE KEY table_line.
    DATA lt_pair TYPE HASHED TABLE OF string WITH UNIQUE KEY table_line.
    DATA lv_depth TYPE i.
    DATA lv_member TYPE string.
    DATA lv_seen TYPE abap_bool.
    TRY.
        DATA(lo_reader) = cl_sxml_string_reader=>create( cl_abap_codepage=>convert_to( source = iv_json ) ).
        DO.
          DATA(lo_node) = lo_reader->read_next_node( ).
          IF lo_node IS NOT BOUND.
            EXIT.
          ENDIF.
          IF lo_reader->xml_type <> if_sxml=>co_xt_json.
            zcx_abapgit_exception=>raise( 'INVALID_REQUEST: JSON object required' ).
          ENDIF.
          CASE lo_node->type.
            WHEN if_sxml_node=>co_nt_element_open.
              DATA(lo_open) = CAST if_sxml_open_element( lo_node ).
              DATA(lt_attrs) = lo_open->get_attributes( ).
              lv_depth += 1.
              IF lv_depth = 1.
                IF lv_seen = abap_true OR lo_open->qname-name <> 'object' OR lt_attrs IS NOT INITIAL.
                  zcx_abapgit_exception=>raise( 'INVALID_REQUEST: one object required' ).
                ENDIF.
                lv_seen = abap_true.
              ELSEIF lv_depth = 2.
                IF lines( lt_attrs ) <> 1 OR lt_attrs[ 1 ]->qname-name <> 'name'.
                  zcx_abapgit_exception=>raise( 'INVALID_REQUEST: named member required' ).
                ENDIF.
                lv_member = lt_attrs[ 1 ]->get_value( ).
                INSERT lv_member INTO TABLE lt_root.
                IF sy-subrc <> 0.
                  zcx_abapgit_exception=>raise( 'INVALID_REQUEST: duplicate member' ).
                ENDIF.
                DATA(lv_type) = SWITCH string( lv_member
                  WHEN 'action' OR 'table_name' OR 'transport' OR 'description' OR 'notes' THEN 'str'
                  WHEN 'no_transport' THEN 'bool'
                  WHEN 'field_values' OR 'keys' THEN 'array' ELSE '' ).
                IF lv_type IS INITIAL OR lo_open->qname-name <> lv_type.
                  zcx_abapgit_exception=>raise( 'INVALID_REQUEST: unknown member or incorrect type' ).
                ENDIF.
              ELSEIF lv_member = 'keys' AND lv_depth = 3.
                IF lo_open->qname-name <> 'array' OR lt_attrs IS NOT INITIAL.
                  zcx_abapgit_exception=>raise( 'INVALID_REQUEST: keys must contain field/value arrays' ).
                ENDIF.
              ELSE.
                DATA(lv_pair_depth) = COND i( WHEN lv_member = 'keys' THEN 4 ELSE 3 ).
                IF ( lv_member <> 'keys' AND lv_member <> 'field_values' ) OR lv_depth > lv_pair_depth + 1.
                  zcx_abapgit_exception=>raise( 'INVALID_REQUEST: unsupported nesting' ).
                ENDIF.
                IF lv_depth = lv_pair_depth.
                  IF lo_open->qname-name <> 'object' OR lt_attrs IS NOT INITIAL.
                    zcx_abapgit_exception=>raise( 'INVALID_REQUEST: field/value object required' ).
                  ENDIF.
                  CLEAR lt_pair.
                ELSE.
                  IF lo_open->qname-name <> 'str' OR lines( lt_attrs ) <> 1.
                    zcx_abapgit_exception=>raise( 'INVALID_REQUEST: field/value strings required' ).
                  ENDIF.
                  DATA(lv_name) = lt_attrs[ 1 ]->get_value( ).
                  IF lv_name <> 'field' AND lv_name <> 'value'.
                    zcx_abapgit_exception=>raise( 'INVALID_REQUEST: unknown field/value member' ).
                  ENDIF.
                  INSERT lv_name INTO TABLE lt_pair.
                  IF sy-subrc <> 0.
                    zcx_abapgit_exception=>raise( 'INVALID_REQUEST: duplicate field/value member' ).
                  ENDIF.
                ENDIF.
              ENDIF.
            WHEN if_sxml_node=>co_nt_element_close.
              IF ( lv_member = 'field_values' AND lv_depth = 3 ) OR ( lv_member = 'keys' AND lv_depth = 4 ).
                IF lines( lt_pair ) <> 2.
                  zcx_abapgit_exception=>raise( 'INVALID_REQUEST: field and value required' ).
                ENDIF.
              ENDIF.
              lv_depth -= 1.
          ENDCASE.
        ENDDO.
        IF lv_seen = abap_false OR lv_depth <> 0.
          zcx_abapgit_exception=>raise( 'INVALID_REQUEST: complete JSON object required' ).
        ENDIF.
        /ui2/cl_json=>deserialize( EXPORTING json = iv_json CHANGING data = rs_params ).
      CATCH zcx_abapgit_exception INTO DATA(lx_request).
        RAISE EXCEPTION lx_request.
      CATCH cx_root.
        zcx_abapgit_exception=>raise( 'INVALID_REQUEST: malformed JSON' ).
    ENDTRY.
    validate_params( CHANGING cs_params = rs_params ).
  ENDMETHOD.
  METHOD validate_params.
    cs_params-table_name = to_upper( cs_params-table_name ).
    cs_params-field_values = VALUE #( LET values = cs_params-field_values IN
      FOR fv IN values ( field = to_upper( fv-field ) value = fv-value ) ).
    cs_params-keys = VALUE #( LET keys = cs_params-keys IN
      FOR key IN keys ( VALUE ty_field_values( FOR fv IN key ( field = to_upper( fv-field ) value = fv-value ) ) ) ).
    check_name( cs_params-table_name ).
    CASE cs_params-action.
      WHEN 'record_set'.
        IF cs_params-field_values IS INITIAL OR cs_params-keys IS NOT INITIAL.
          zcx_abapgit_exception=>raise( 'INVALID_REQUEST: set requires field_values only' ).
        ENDIF.
        check_pairs( cs_params-field_values ).
      WHEN 'record_delete'.
        IF cs_params-keys IS INITIAL OR cs_params-field_values IS NOT INITIAL.
          zcx_abapgit_exception=>raise( 'INVALID_REQUEST: delete requires keys only' ).
        ENDIF.
        LOOP AT cs_params-keys INTO DATA(lt_key).
          IF lt_key IS INITIAL.
            zcx_abapgit_exception=>raise( 'INVALID_REQUEST: empty key' ).
          ENDIF.
          check_pairs( lt_key ).
        ENDLOOP.
      WHEN OTHERS.
        zcx_abapgit_exception=>raise( 'INVALID_REQUEST: record_set or record_delete required' ).
    ENDCASE.
    IF cs_params-transport IS NOT INITIAL AND ( cs_params-no_transport = abap_true OR NOT matches( val = cs_params-transport regex = '[A-Z0-9]{3}K[0-9]{6}' ) ).
      zcx_abapgit_exception=>raise( 'INVALID_REQUEST: invalid or conflicting transport options' ).
    ENDIF.
  ENDMETHOD.
  METHOD fingerprint.
    TRY.
        DATA(lv_bytes) = cl_abap_message_digest=>string_to_xstring( iv_json ).
        cl_abap_message_digest=>calculate_hash_for_raw( EXPORTING if_algorithm = 'SHA256' if_data = lv_bytes IMPORTING ef_hashstring = rv_hash ).
      CATCH cx_root.
        zcx_abapgit_exception=>raise( 'INTEGRITY_ERROR: SHA-256 unavailable' ).
    ENDTRY.
    rv_hash = to_lower( rv_hash ).
    IF strlen( rv_hash ) <> 64 OR rv_hash CN '0123456789abcdef'.
      zcx_abapgit_exception=>raise( 'INTEGRITY_ERROR: invalid SHA-256; no fallback' ).
    ENDIF.
  ENDMETHOD.
  METHOD shared_policy.
    rs_policy = VALUE #( recovery_relevant = abap_true atomic_supported = abap_true
      adapter_version = 1 retention_mode = 'days' retention_days = 90 max_items = 100 max_payload_bytes = 1048576 ).
    SELECT type, numb, low, high FROM tvarvc WHERE name = 'ZABGAGT_RECOVERY_DAYS' INTO TABLE @DATA(lt_settings).
    IF lt_settings IS INITIAL.
      RETURN.
    ENDIF.
    IF lines( lt_settings ) <> 1 OR lt_settings[ 1 ]-type <> 'P' OR lt_settings[ 1 ]-numb <> '0000'
       OR lt_settings[ 1 ]-high IS NOT INITIAL.
      zcx_abapgit_exception=>raise( 'INVALID_CONFIGURATION: one recovery retention parameter is required' ).
    ENDIF.
    IF lt_settings[ 1 ]-low = 'UNTIL_ADMIN_PURGE'.
      rs_policy-retention_mode = 'until_admin_purge'.
      rs_policy-retention_days = 0.
    ELSE.
      DATA(lv_days) = CONV string( lt_settings[ 1 ]-low ).
      IF NOT matches( val = lv_days regex = '[0-9]+' ).
        zcx_abapgit_exception=>raise( 'INVALID_CONFIGURATION: recovery retention must be days or UNTIL_ADMIN_PURGE' ).
      ENDIF.
      TRY.
          rs_policy-retention_days = CONV i( lv_days ).
        CATCH cx_sy_conversion_error.
          zcx_abapgit_exception=>raise( 'INVALID_CONFIGURATION: invalid recovery retention days' ).
      ENDTRY.
      IF rs_policy-retention_days < 1 OR rs_policy-retention_days > 36500.
        zcx_abapgit_exception=>raise( 'INVALID_CONFIGURATION: recovery retention days outside 1..36500' ).
      ENDIF.
    ENDIF.
  ENDMETHOD.
  METHOD metadata.
    rs_meta-table_name = to_upper( iv_table ).
    check_name( rs_meta-table_name ).
    IF rs_meta-table_name = 'ZABGAGT_OP' OR rs_meta-table_name = 'TVARVC' OR rs_meta-table_name = 'T000'.
      zcx_abapgit_exception=>raise( 'NOT_AUTHORIZED: protected recovery/client configuration table' ).
    ENDIF.
    rs_meta-policy = shared_policy( ).
    SELECT SINGLE tabclass, contflag, clidep FROM dd02l WHERE tabname = @rs_meta-table_name AND as4local = 'A' AND as4vers = '0000' INTO @DATA(ls_header).
    IF sy-subrc <> 0 OR ls_header-tabclass <> 'TRANSP' OR ( ls_header-contflag <> 'C' AND ls_header-contflag <> 'E' ).
      zcx_abapgit_exception=>raise( 'UNSUPPORTED_OPERATION: active transparent delivery-class C/E table required' ).
    ENDIF.
    SELECT fieldname, keyflag, datatype, inttype, intlen, leng, decimals, rollname FROM dd03l
      WHERE tabname = @rs_meta-table_name AND as4local = 'A' AND as4vers = '0000' AND fieldname NOT LIKE '.%'
      ORDER BY position INTO CORRESPONDING FIELDS OF TABLE @rs_meta-fields.
    IF rs_meta-fields IS INITIAL.
      zcx_abapgit_exception=>raise( 'UNSUPPORTED_OPERATION: no supported DDIC fields' ).
    ENDIF.
    LOOP AT rs_meta-fields INTO DATA(ls_field).
      check_name( CONV #( ls_field-fieldname ) ).
      IF ls_field-inttype NA 'CNDTXIbs8P' OR ls_field-inttype = space.
        zcx_abapgit_exception=>raise( 'UNSUPPORTED_OPERATION: floating, deep or unknown fields require a lossless adapter' ).
      ENDIF.
      IF ls_field-keyflag = abap_true AND ls_field-inttype NA 'CNDT'.
        zcx_abapgit_exception=>raise( 'UNSUPPORTED_OPERATION: only character/numeric-text/date/time keys are supported' ).
      ENDIF.
      rs_meta-projection = COND #( WHEN rs_meta-projection IS INITIAL THEN CONV string( ls_field-fieldname )
        ELSE |{ rs_meta-projection }, { ls_field-fieldname }| ).
    ENDLOOP.
    IF ls_header-clidep = abap_true.
      IF rs_meta-fields[ 1 ]-datatype <> 'CLNT' OR rs_meta-fields[ 1 ]-keyflag <> abap_true.
        zcx_abapgit_exception=>raise( 'UNSUPPORTED_OPERATION: unexpected managed-client schema' ).
      ENDIF.
      rs_meta-client_field = rs_meta-fields[ 1 ]-fieldname.
    ENDIF.
    rs_meta-schema_digest = fingerprint( /ui2/cl_json=>serialize( data = rs_meta-fields ) ).
    SELECT SINGLE devclass FROM tadir WHERE pgmid = 'R3TR' AND object = 'TABL' AND obj_name = @rs_meta-table_name INTO @DATA(lv_package).
    IF sy-subrc <> 0 OR lv_package IS INITIAL.
      zcx_abapgit_exception=>raise( 'UNSUPPORTED_OPERATION: table package cannot be resolved' ).
    ENDIF.
    IF lv_package(1) <> '$'.
      rs_meta-package = lv_package.
    SELECT SINGLE korrflag FROM tdevc WHERE devclass = @lv_package INTO @DATA(lv_korrflag).
      IF sy-subrc <> 0.
        zcx_abapgit_exception=>raise( 'UNSUPPORTED_OPERATION: package change policy cannot be resolved' ).
      ENDIF.
      rs_meta-transport_required = lv_korrflag.
    ENDIF.
    check_authority( rs_meta ).
    check_client( CHANGING cs_meta = rs_meta ).
    rs_meta-policy_digest = fingerprint( /ui2/cl_json=>serialize( data = rs_meta ) ).
  ENDMETHOD.
  METHOD check_authority.
    DATA(lv_table) = CONV tabname( is_meta-table_name ).
    TEST-SEAM customize_authority.
      AUTHORITY-CHECK OBJECT 'S_TABU_NAM' ID 'TABLE' FIELD lv_table ID 'ACTVT' FIELD '03'.
      IF sy-subrc <> 0.
        zcx_abapgit_exception=>raise( 'NOT_AUTHORIZED: table read permission required' ).
      ENDIF.
      AUTHORITY-CHECK OBJECT 'S_TABU_NAM' ID 'TABLE' FIELD lv_table ID 'ACTVT' FIELD '02'.
      IF sy-subrc <> 0.
        zcx_abapgit_exception=>raise( 'NOT_AUTHORIZED: table change permission required' ).
      ENDIF.
      IF is_meta-client_field IS INITIAL.
        AUTHORITY-CHECK OBJECT 'S_TABU_CLI' ID 'CLIIDMAINT' FIELD 'X'.
        IF sy-subrc <> 0.
          zcx_abapgit_exception=>raise( 'NOT_AUTHORIZED: cross-client maintenance permission required' ).
        ENDIF.
      ENDIF.
    END-TEST-SEAM.
  ENDMETHOD.
  METHOD check_client.
    DATA lv_system_edit TYPE tadir-edtflag.
    DATA lv_cross_edit TYPE t000-ccnocliind.
    TEST-SEAM customize_client_parameters.
      CALL FUNCTION 'TR_SYS_PARAMS'
        IMPORTING systemedit = lv_system_edit system_client_edit = cs_meta-client_edit sys_cliinddep_edit = lv_cross_edit
        EXCEPTIONS no_systemname = 1 no_systemtype = 2 OTHERS = 3.
    END-TEST-SEAM.
    IF sy-subrc <> 0 OR lv_system_edit = 'N'.
      zcx_abapgit_exception=>raise( 'NOT_AUTHORIZED: system change policy cannot permit this operation' ).
    ENDIF.
    IF cs_meta-client_field IS INITIAL.
      IF lv_cross_edit <> space AND lv_cross_edit <> '2'.
        zcx_abapgit_exception=>raise( 'NOT_AUTHORIZED: cross-client customizing is closed' ).
      ENDIF.
    ELSEIF cs_meta-client_edit <> space AND cs_meta-client_edit <> '1' AND cs_meta-client_edit <> '3'.
      zcx_abapgit_exception=>raise( 'NOT_AUTHORIZED: client-specific customizing is closed or unknown' ).
    ENDIF.
  ENDMETHOD.
  METHOD field_value.
    CASE is_field-inttype.
      WHEN 'C' OR 'N'.
        rv_value = |{ iv_value WIDTH = is_field-leng ALIGN = LEFT }|.
      WHEN 'D'.
        rv_value = |{ CONV d( iv_value ) DATE = RAW }|.
      WHEN 'T'.
        rv_value = |{ CONV t( iv_value ) TIME = RAW }|.
      WHEN 'X'.
        rv_value = |{ iv_value }|.
      WHEN OTHERS.
        FIELD-SYMBOLS <lv_number> TYPE numeric.
        ASSIGN iv_value TO <lv_number>.
        IF sy-subrc <> 0.
          zcx_abapgit_exception=>raise( 'INTEGRITY_ERROR: numeric DDIC value expected' ).
        ENDIF.
        rv_value = |{ <lv_number> NUMBER = RAW SIGN = LEFT }|.
    ENDCASE.
  ENDMETHOD.
  METHOD encode_row.
    LOOP AT is_meta-fields INTO DATA(ls_field).
      IF iv_keys_only = abap_true AND ls_field-keyflag = abap_false.
        CONTINUE.
      ENDIF.
      ASSIGN COMPONENT ls_field-fieldname OF STRUCTURE is_row TO FIELD-SYMBOL(<lv_value>).
      IF sy-subrc <> 0.
        zcx_abapgit_exception=>raise( 'SCHEMA_CHANGED: DDIC component disappeared' ).
      ENDIF.
      APPEND VALUE #( field = ls_field-fieldname value = field_value( iv_value = <lv_value> is_field = ls_field ) ) TO rt_values.
    ENDLOOP.
  ENDMETHOD.
  METHOD assign_values.
    check_pairs( it_values ).
    IF iv_snapshot = abap_true AND lines( it_values ) <> lines( is_meta-fields ).
      zcx_abapgit_exception=>raise( 'INTEGRITY_ERROR: full row snapshot required' ).
    ENDIF.
    LOOP AT it_values INTO DATA(ls_value).
      DATA(lv_name) = to_upper( ls_value-field ).
      IF NOT line_exists( is_meta-fields[ fieldname = lv_name ] ).
        zcx_abapgit_exception=>raise( 'INVALID_REQUEST: unknown DDIC field' ).
      ENDIF.
      DATA(ls_field) = is_meta-fields[ fieldname = lv_name ].
      IF lv_name = is_meta-client_field AND iv_snapshot = abap_false.
        zcx_abapgit_exception=>raise( 'INVALID_REQUEST: SAP supplies the managed client' ).
      ENDIF.
      IF iv_snapshot = abap_false.
        check_numeric( is_field = ls_field iv_value = ls_value-value ).
      ENDIF.
      CASE ls_field-inttype.
        WHEN 'C' OR 'N'.
          IF strlen( ls_value-value ) > ls_field-leng OR ( ls_field-inttype = 'N' AND ls_value-value CN '0123456789' ).
            zcx_abapgit_exception=>raise( 'INVALID_REQUEST: character/numeric-text value exceeds DDIC format' ).
          ENDIF.
        WHEN 'D' OR 'T'.
          DATA(lv_length) = COND i( WHEN ls_field-inttype = 'D' THEN 8 ELSE 6 ).
          IF strlen( ls_value-value ) <> lv_length OR ls_value-value CN '0123456789'.
            zcx_abapgit_exception=>raise( 'INVALID_REQUEST: internal date/time format required' ).
          ENDIF.
        WHEN 'X'.
          IF strlen( ls_value-value ) <> ls_field-intlen * 2 AND iv_snapshot = abap_true.
            zcx_abapgit_exception=>raise( 'INTEGRITY_ERROR: incomplete raw field' ).
          ENDIF.
          IF strlen( ls_value-value ) > ls_field-intlen * 2 OR strlen( ls_value-value ) MOD 2 <> 0 OR ls_value-value CN '0123456789abcdefABCDEF'.
            zcx_abapgit_exception=>raise( 'INVALID_REQUEST: bounded hexadecimal value required' ).
          ENDIF.
      ENDCASE.
      ASSIGN COMPONENT lv_name OF STRUCTURE cs_row TO FIELD-SYMBOL(<lv_value>).
      IF sy-subrc <> 0.
        zcx_abapgit_exception=>raise( 'SCHEMA_CHANGED: DDIC component disappeared' ).
      ENDIF.
      TRY.
          <lv_value> = ls_value-value.
        CATCH cx_root.
          zcx_abapgit_exception=>raise( 'INVALID_REQUEST: value cannot be represented in DDIC type' ).
      ENDTRY.
      IF iv_snapshot = abap_true AND field_value( iv_value = <lv_value> is_field = ls_field ) <> ls_value-value.
        zcx_abapgit_exception=>raise( 'INTEGRITY_ERROR: row snapshot cannot round-trip losslessly' ).
      ENDIF.
    ENDLOOP.
    IF is_meta-client_field IS NOT INITIAL.
      ASSIGN COMPONENT is_meta-client_field OF STRUCTURE cs_row TO <lv_value>.
      IF iv_snapshot = abap_true AND <lv_value> <> sy-mandt.
        zcx_abapgit_exception=>raise( 'INTEGRITY_ERROR: snapshot client mismatch' ).
      ENDIF.
      <lv_value> = sy-mandt.
    ENDIF.
  ENDMETHOD.
  METHOD key_row.
    CREATE DATA rr_row TYPE (is_meta-table_name).
    ASSIGN rr_row->* TO FIELD-SYMBOL(<ls_row>).
    assign_values( EXPORTING is_meta = is_meta it_values = it_values CHANGING cs_row = <ls_row> ).
    LOOP AT is_meta-fields INTO DATA(ls_field).
      IF ls_field-keyflag = abap_true AND ls_field-fieldname <> is_meta-client_field.
        IF NOT line_exists( it_values[ field = ls_field-fieldname ] ).
          zcx_abapgit_exception=>raise( 'INVALID_REQUEST: every unmanaged primary-key field is required' ).
        ENDIF.
      ENDIF.
    ENDLOOP.
    IF iv_keys_only = abap_true.
      LOOP AT it_values INTO DATA(ls_value).
        IF is_meta-fields[ fieldname = to_upper( ls_value-field ) ]-keyflag <> abap_true.
          zcx_abapgit_exception=>raise( 'INVALID_REQUEST: deletion accepts primary-key fields only' ).
        ENDIF.
      ENDLOOP.
    ENDIF.
  ENDMETHOD.
  METHOD read_row.
    CREATE DATA rr_row TYPE (is_meta-table_name).
    ASSIGN rr_row->* TO FIELD-SYMBOL(<ls_row>).
    DATA lv_where TYPE string.
    LOOP AT is_meta-fields INTO DATA(ls_field) WHERE keyflag = abap_true.
      IF NOT line_exists( it_keys[ field = ls_field-fieldname ] ).
        zcx_abapgit_exception=>raise( 'INTEGRITY_ERROR: incomplete canonical key' ).
      ENDIF.
      IF ls_field-fieldname = is_meta-client_field.
        IF it_keys[ field = ls_field-fieldname ]-value <> sy-mandt.
          zcx_abapgit_exception=>raise( 'INTEGRITY_ERROR: snapshot client mismatch' ).
        ENDIF.
        CONTINUE. " Open SQL supplies the client predicate.
      ENDIF.
      DATA(lv_term) = |{ ls_field-fieldname } = { cl_abap_dyn_prg=>quote( it_keys[ field = ls_field-fieldname ]-value ) }|.
      lv_where = COND #( WHEN lv_where IS INITIAL THEN lv_term ELSE |{ lv_where } AND { lv_term }| ).
    ENDLOOP.
    IF lv_where IS INITIAL.
      zcx_abapgit_exception=>raise( 'UNSUPPORTED_OPERATION: primary key required' ).
    ENDIF.
    IF iv_lock = abap_true.
      SELECT SINGLE FOR UPDATE (is_meta-projection) FROM (is_meta-table_name) WHERE (lv_where) INTO CORRESPONDING FIELDS OF @<ls_row>.
    ELSE.
      SELECT SINGLE (is_meta-projection) FROM (is_meta-table_name) WHERE (lv_where) INTO CORRESPONDING FIELDS OF @<ls_row>.
    ENDIF.
    ev_found = xsdbool( sy-subrc = 0 ).
    IF ev_found = abap_true.
      check_nulls( is_meta = is_meta iv_where = lv_where ).
    ENDIF.
  ENDMETHOD.
  METHOD check_nulls.
    " ABAP coalesces SQL NULL into initial values: reject rather than lose that distinction.
    DATA(lt_terms) = VALUE string_table( FOR f IN is_meta-fields WHERE ( fieldname <> is_meta-client_field ) ( |{ f-fieldname } IS NULL| ) ).
    DATA(lv_nulls) = concat_lines_of( table = lt_terms sep = ` OR ` ).
    DATA(lv_where) = |( { iv_where } ) AND ( { lv_nulls } )|.
    SELECT SINGLE @abap_true FROM (is_meta-table_name) WHERE (lv_where) INTO @DATA(lv_null).
    IF lv_null = abap_true.
      zcx_abapgit_exception=>raise( 'UNSUPPORTED_OPERATION: SQL NULL requires a null-preserving table adapter' ).
    ENDIF.
  ENDMETHOD.
  METHOD check_numeric.
    CASE is_field-inttype.
      WHEN 'I' OR 'b' OR 's' OR '8'.
        IF NOT matches( val = iv_value pcre = `[+-]?[0-9]+` ).
          zcx_abapgit_exception=>raise( 'INVALID_REQUEST: integer field requires a whole number' ).
        ENDIF.
      WHEN 'P'.
        IF NOT matches( val = iv_value pcre = `[+-]?[0-9]+(\.[0-9]+)?` ).
          zcx_abapgit_exception=>raise( 'INVALID_REQUEST: packed field requires an internal decimal string' ).
        ENDIF.
        SPLIT iv_value AT '.' INTO DATA(lv_integer) DATA(lv_fraction).
        IF lv_integer IS INITIAL.
          zcx_abapgit_exception=>raise( 'INVALID_REQUEST: integer part required' ).
        ENDIF.
        IF strlen( lv_fraction ) > is_field-decimals.
          DATA(lv_extra) = substring( val = lv_fraction off = is_field-decimals ).
          IF lv_extra CN '0'.
            zcx_abapgit_exception=>raise( 'INVALID_REQUEST: packed value would lose fractional precision' ).
          ENDIF.
        ENDIF.
    ENDCASE.
  ENDMETHOD.
  METHOD zif_abgagt_recoverable~get_operation_policy.
    IF iv_operation <> 'set' AND iv_operation <> 'delete'.
      zcx_abapgit_exception=>raise( 'UNSUPPORTED_OPERATION: unsupported customizing operation' ).
    ENDIF.
    DATA ls_params TYPE ty_customize_params.
    /ui2/cl_json=>deserialize( EXPORTING json = iv_request_json CHANGING data = ls_params ).
    DATA(ls_meta) = metadata( ls_params-table_name ).
    IF ls_params-transport IS INITIAL.
      IF ls_meta-client_field IS NOT INITIAL AND ls_meta-client_edit = '1' AND ls_meta-transport_required = abap_true.
        zcx_abapgit_exception=>raise( 'TRANSPORT_ERROR: automatic recording requires a customizing task; no local bypass' ).
      ENDIF.
      IF ls_meta-transport_required = abap_true AND ls_params-no_transport <> abap_true.
        zcx_abapgit_exception=>raise( 'TRANSPORT_ERROR: transportable table requires an explicit recording or permitted local option' ).
      ENDIF.
    ELSE.
      IF ls_params-no_transport = abap_true OR ls_meta-client_edit = '3'.
        zcx_abapgit_exception=>raise( 'TRANSPORT_ERROR: transport recording conflicts with selected or client-local mode' ).
      ENDIF.
      NEW zcl_abgagt_cts_api( )->resolve_customizing( ls_params-transport ).
    ENDIF.
    rs_policy = ls_meta-policy.
  ENDMETHOD.
  METHOD proposal.
    rs_proposal-target_kind = 'TABU'.
    rs_proposal-target_name = is_snapshot-table_name.
    rs_proposal-target_summary = |{ is_snapshot-table_name }: { lines( is_snapshot-items ) } exact rows|.
    rs_proposal-item_count = lines( is_snapshot-items ).
    rs_proposal-item_ids = VALUE #( FOR item IN is_snapshot-items ( item-item_id ) ).
    rs_proposal-recovery_options = VALUE #( subset_supported = abap_true transport_kind = 'customizing'
      transport_required = is_meta-transport_required local_change_allowed = abap_true ).
    rs_proposal-payload_json = /ui2/cl_json=>serialize( data = is_snapshot pretty_name = /ui2/cl_json=>pretty_mode-low_case ).
  ENDMETHOD.
  METHOD zif_abgagt_recoverable~prepare.
    DATA(ls_params) = parse_params( iv_request_json ).
    IF ( iv_operation = 'set' AND ls_params-action <> 'record_set' ) OR ( iv_operation = 'delete' AND ls_params-action <> 'record_delete' ).
      zcx_abapgit_exception=>raise( 'INVALID_REQUEST: operation/action mismatch' ).
    ENDIF.
    DATA(ls_policy) = zif_abgagt_recoverable~get_operation_policy( iv_operation = iv_operation iv_request_json = iv_request_json ).
    DATA(ls_meta) = metadata( ls_params-table_name ).
    DATA(lt_inputs) = COND ty_keys( WHEN iv_operation = 'set' THEN VALUE #( ( ls_params-field_values ) ) ELSE ls_params-keys ).
    IF lines( lt_inputs ) > ls_policy-max_items.
      zcx_abapgit_exception=>raise( 'BATCH_LIMIT_EXCEEDED: batch exceeds administrator limit' ).
    ENDIF.
    DATA(lv_row_bound) = REDUCE i( INIT n = 0 FOR f IN ls_meta-fields NEXT n = n + f-leng * 6 + 128 ).
    IF lv_row_bound * lines( lt_inputs ) * 3 > ls_policy-max_payload_bytes.
      zcx_abapgit_exception=>raise( 'BATCH_LIMIT_EXCEEDED: full-row batch exceeds safe capture budget' ).
    ENDIF.
    DATA(ls_snapshot) = VALUE ty_snapshot( table_name = ls_meta-table_name schema_digest = ls_meta-schema_digest
      policy_digest = ls_meta-policy_digest no_transport = xsdbool( ls_params-transport IS INITIAL ) ).
    IF ls_params-transport IS NOT INITIAL.
      DATA(ls_transport) = NEW zcl_abgagt_cts_api( )->resolve_customizing( ls_params-transport ).
      ls_snapshot-transport = ls_transport-task.
      ls_snapshot-transport_request = ls_transport-request.
    ENDIF.
    DATA lt_seen TYPE HASHED TABLE OF string WITH UNIQUE KEY table_line.
    LOOP AT lt_inputs INTO DATA(lt_values).
      DATA(lv_item_index) = sy-tabix.
      DATA(lr_after) = key_row( is_meta = ls_meta it_values = lt_values iv_keys_only = xsdbool( iv_operation = 'delete' ) ).
      ASSIGN lr_after->* TO FIELD-SYMBOL(<ls_after>).
      DATA(ls_item) = VALUE ty_item( item_id = |{ lv_item_index }| keys = encode_row( is_meta = ls_meta is_row = <ls_after> iv_keys_only = abap_true ) ).
      DATA(lv_key) = /ui2/cl_json=>serialize( data = ls_item-keys ).
      INSERT lv_key INTO TABLE lt_seen.
      IF sy-subrc <> 0.
        zcx_abapgit_exception=>raise( 'INVALID_REQUEST: duplicate normalized primary key' ).
      ENDIF.
      DATA(lr_before) = read_row( EXPORTING is_meta = ls_meta it_keys = ls_item-keys IMPORTING ev_found = ls_item-before_exists ).
      IF ls_item-before_exists = abap_true.
        ASSIGN lr_before->* TO FIELD-SYMBOL(<ls_before>).
        ls_item-before = encode_row( is_meta = ls_meta is_row = <ls_before> ).
      ELSEIF iv_operation = 'delete'.
        zcx_abapgit_exception=>raise( 'NOT_FOUND: a requested deletion key is absent; nothing prepared' ).
      ENDIF.
      IF iv_operation = 'set'.
        ls_item-after_exists = abap_true.
        ls_item-after = encode_row( is_meta = ls_meta is_row = <ls_after> ).
      ENDIF.
      APPEND ls_item TO ls_snapshot-items.
    ENDLOOP.
    IF ls_snapshot-transport IS NOT INITIAL.
      transport_keys( ls_snapshot ).
    ENDIF.
    rs_proposal = proposal( is_snapshot = ls_snapshot is_meta = ls_meta ).
  ENDMETHOD.
  METHOD transport_keys.
    DATA(ls_meta) = metadata( is_snapshot-table_name ).
    DATA(lv_length) = REDUCE i( INIT n = 0 FOR field IN ls_meta-fields WHERE ( keyflag = abap_true ) NEXT n = n + field-leng ).
    LOOP AT is_snapshot-items INTO DATA(ls_item).
      DATA(lv_key) = concat_lines_of( table = VALUE string_table( FOR key IN ls_item-keys ( key-value ) ) ).
      IF strlen( lv_key ) <> lv_length.
        zcx_abapgit_exception=>raise( 'INTEGRITY_ERROR: exact transport key does not match DDIC key widths' ).
      ENDIF.
      APPEND lv_key TO rt_keys.
    ENDLOOP.
    zcl_abgagt_cts_api=>exact_table_keys( iv_table = CONV #( is_snapshot-table_name ) it_keys = rt_keys ).
  ENDMETHOD.
  METHOD read_snapshot.
    /ui2/cl_json=>deserialize( EXPORTING json = is_proposal-payload_json CHANGING data = rs_snapshot ).
    IF rs_snapshot-items IS INITIAL OR lines( rs_snapshot-items ) <> is_proposal-item_count.
      zcx_abapgit_exception=>raise( 'INTEGRITY_ERROR: incomplete operation snapshot' ).
    ENDIF.
    DATA(ls_meta) = metadata( rs_snapshot-table_name ).
    IF rs_snapshot-schema_digest <> ls_meta-schema_digest.
      zcx_abapgit_exception=>raise( 'SCHEMA_CHANGED: table definition changed since preparation' ).
    ENDIF.
  ENDMETHOD.
  METHOD zif_abgagt_recoverable~describe.
    DATA(ls_snapshot) = read_snapshot( is_proposal ).
    rs_preview = VALUE #( view_type = 'table_rows' view_version = 1
      data_json = /ui2/cl_json=>serialize( data = ls_snapshot pretty_name = /ui2/cl_json=>pretty_mode-low_case ) ).
  ENDMETHOD.
  METHOD validate.
    DATA(ls_snapshot) = read_snapshot( is_proposal ).
    DATA(ls_meta) = metadata( ls_snapshot-table_name ).
    IF ls_snapshot-policy_digest <> ls_meta-policy_digest.
      zcx_abapgit_exception=>raise( 'STALE: table or administrator policy changed since preparation' ).
    ENDIF.
    IF mv_locked_table IS INITIAL.
      TEST-SEAM customize_enqueue.
        CALL FUNCTION 'ENQUEUE_E_TABLE' EXPORTING tabname = CONV tabname( ls_meta-table_name ) varkey = space _scope = '1' _wait = abap_false
          EXCEPTIONS foreign_lock = 1 system_failure = 2 OTHERS = 3.
      END-TEST-SEAM.
      IF sy-subrc <> 0.
        zcx_abapgit_exception=>raise( 'STALE: customizing table is busy; retry same operation' ).
      ENDIF.
      mv_locked_table = ls_meta-table_name.
    ENDIF.
    IF ls_snapshot-transport IS NOT INITIAL.
      DATA(ls_transport) = NEW zcl_abgagt_cts_api( )->resolve_customizing( iv_request = ls_snapshot-transport iv_lock = abap_true ).
      IF ls_transport-request <> ls_snapshot-transport_request.
        zcx_abapgit_exception=>raise( 'TRANSPORT_ERROR: prepared request/task binding changed' ).
      ENDIF.
    ENDIF.
    LOOP AT ls_snapshot-items INTO DATA(ls_item).
      DATA lv_found TYPE abap_bool.
      DATA(lr_row) = read_row( EXPORTING is_meta = ls_meta it_keys = ls_item-keys iv_lock = abap_true IMPORTING ev_found = lv_found ).
      ASSIGN lr_row->* TO FIELD-SYMBOL(<ls_row>).
      IF lv_found <> ls_item-before_exists.
        APPEND VALUE #( item_id = ls_item-item_id reason = 'ROW_EXISTENCE_CHANGED' message = 'Expected row presence changed' ) TO rt_conflicts.
      ELSEIF lv_found = abap_true AND encode_row( is_meta = ls_meta is_row = <ls_row> ) <> ls_item-before.
        APPEND VALUE #( item_id = ls_item-item_id reason = 'ROW_CHANGED' message = 'Complete row differs from reviewed state' ) TO rt_conflicts.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.
  METHOD zif_abgagt_recoverable~validate_execution.
    rt_conflicts = validate( is_proposal ).
  ENDMETHOD.
  METHOD zif_abgagt_recoverable~validate_recovery.
    rt_conflicts = validate( is_proposal ).
  ENDMETHOD.
  METHOD apply_items.
    DATA(ls_snapshot) = read_snapshot( is_proposal ).
    DATA(ls_meta) = metadata( ls_snapshot-table_name ).
    IF mv_locked_table <> ls_meta-table_name.
      zcx_abapgit_exception=>raise( 'INTEGRITY_ERROR: validated native protection is required' ).
    ENDIF.
    LOOP AT ls_snapshot-items INTO DATA(ls_item).
      apply_item( is_meta = ls_meta is_item = ls_item ).
      rs_effects-affected_items += 1.
    ENDLOOP.
    IF ls_snapshot-transport IS NOT INITIAL.
      DATA(lt_keys) = transport_keys( ls_snapshot ).
      TEST-SEAM customize_record_keys.
        NEW zcl_abgagt_cts_api( )->record_table_keys( iv_table = CONV #( ls_snapshot-table_name ) it_keys = lt_keys
          is_transport = VALUE #( request = ls_snapshot-transport_request task = ls_snapshot-transport ) ).
      END-TEST-SEAM.
    ENDIF.
    TYPES: BEGIN OF ty_receipt, table_name TYPE string, affected_items TYPE i, no_transport TYPE abap_bool,
             transport TYPE string, transport_request TYPE string, END OF ty_receipt.
    rs_effects-receipt_json = /ui2/cl_json=>serialize( data = VALUE ty_receipt( table_name = ls_meta-table_name affected_items = rs_effects-affected_items
      no_transport = ls_snapshot-no_transport transport = ls_snapshot-transport transport_request = ls_snapshot-transport_request ) pretty_name = /ui2/cl_json=>pretty_mode-low_case ).
  ENDMETHOD.
  METHOD apply_item.
    " One conditional write under existing protection; never a per-item commit.
    TRY.
        DATA(lv_table) = cl_abap_dyn_prg=>check_table_name_str(
          val = is_meta-table_name packages = CONV string( is_meta-package ) ).
      CATCH cx_abap_not_a_table cx_abap_not_in_package.
        zcx_abapgit_exception=>raise( 'UNSUPPORTED_OPERATION: table no longer belongs to its validated package' ).
    ENDTRY.
    DATA lr_row TYPE REF TO data.
    CREATE DATA lr_row TYPE (lv_table).
    ASSIGN lr_row->* TO FIELD-SYMBOL(<ls_row>).
    assign_values( EXPORTING is_meta = is_meta it_values = COND #( WHEN is_item-after_exists = abap_true THEN is_item-after ELSE is_item-before ) iv_snapshot = abap_true CHANGING cs_row = <ls_row> ).
    IF is_item-after_exists = abap_false.
      DELETE (lv_table) FROM <ls_row>.
    ELSEIF is_item-before_exists = abap_false.
      INSERT (lv_table) FROM <ls_row>.
    ELSE.
      UPDATE (lv_table) FROM <ls_row>.
    ENDIF.
    IF sy-subrc <> 0 OR sy-dbcnt <> 1.
      zcx_abapgit_exception=>raise( 'EXECUTION_ERROR: conditional row write failed; roll back entire batch' ).
    ENDIF.
  ENDMETHOD.
  METHOD zif_abgagt_recoverable~apply.
    rs_effects = apply_items( is_proposal ).
  ENDMETHOD.
  METHOD zif_abgagt_recoverable~apply_recovery.
    rs_effects = apply_items( is_proposal ).
  ENDMETHOD.
  METHOD zif_abgagt_recoverable~prepare_recovery.
    DATA(ls_snapshot) = read_snapshot( is_source ).
    IF ls_snapshot-recovery = abap_true.
      zcx_abapgit_exception=>raise( 'UNSUPPORTED_OPERATION: recovery chains are unsupported' ).
    ENDIF.
    DATA ls_options TYPE ty_customize_params.
    /ui2/cl_json=>deserialize( EXPORTING json = iv_request_json CHANGING data = ls_options ).
    IF ls_options-transport IS NOT INITIAL AND ls_options-no_transport = abap_true.
      zcx_abapgit_exception=>raise( 'INVALID_REQUEST: recovery transport and local option conflict' ).
    ENDIF.
    DATA lt_ids TYPE HASHED TABLE OF string WITH UNIQUE KEY table_line.
    LOOP AT it_item_ids INTO DATA(lv_id).
      IF lv_id IS INITIAL OR NOT line_exists( ls_snapshot-items[ item_id = lv_id ] ).
        zcx_abapgit_exception=>raise( 'INVALID_REQUEST: unknown source item ID' ).
      ENDIF.
      INSERT lv_id INTO TABLE lt_ids.
      IF sy-subrc <> 0.
        zcx_abapgit_exception=>raise( 'INVALID_REQUEST: duplicate source item ID' ).
      ENDIF.
    ENDLOOP.
    DATA(lt_original) = ls_snapshot-items.
    CLEAR ls_snapshot-items.
    LOOP AT lt_original INTO DATA(ls_item).
      IF it_item_ids IS NOT INITIAL AND NOT line_exists( lt_ids[ table_line = ls_item-item_id ] ).
        CONTINUE.
      ENDIF.
      APPEND VALUE #( item_id = ls_item-item_id keys = ls_item-keys before_exists = ls_item-after_exists before = ls_item-after
        after_exists = ls_item-before_exists after = ls_item-before ) TO ls_snapshot-items.
    ENDLOOP.
    ls_snapshot-recovery = abap_true.
    ls_snapshot-transport = ls_options-transport.
    CLEAR ls_snapshot-transport_request.
    ls_snapshot-no_transport = ls_options-no_transport.
    IF ls_options-transport IS NOT INITIAL.
      DATA(ls_transport) = NEW zcl_abgagt_cts_api( )->resolve_customizing( ls_options-transport ).
      ls_snapshot-transport = ls_transport-task.
      ls_snapshot-transport_request = ls_transport-request.
      ls_snapshot-no_transport = abap_false.
      transport_keys( ls_snapshot ).
    ENDIF.
    DATA(ls_meta) = metadata( ls_snapshot-table_name ).
    ls_snapshot-policy_digest = ls_meta-policy_digest.
    rs_proposal = proposal( is_snapshot = ls_snapshot is_meta = ls_meta ).
    zif_abgagt_recoverable~get_operation_policy( iv_operation = iv_operation iv_request_json = rs_proposal-payload_json ).
    TRY.
        DATA(lt_conflicts) = validate( rs_proposal ).
      CATCH cx_root INTO DATA(lx_validation).
        zif_abgagt_recoverable~release_locks( ).
        zcx_abapgit_exception=>raise( lx_validation->get_text( ) ).
    ENDTRY.
    zif_abgagt_recoverable~release_locks( ).
    IF lt_conflicts IS NOT INITIAL.
      zcx_abapgit_exception=>raise( 'RECOVERY_CONFLICT: current rows no longer match original after-state' ).
    ENDIF.
  ENDMETHOD.
  METHOD zif_abgagt_recoverable~release_locks.
    IF mv_locked_table IS NOT INITIAL.
      TEST-SEAM customize_dequeue.
        CALL FUNCTION 'DEQUEUE_E_TABLE' EXPORTING tabname = mv_locked_table varkey = space _scope = '1'.
      END-TEST-SEAM.
      CLEAR mv_locked_table.
    ENDIF.
  ENDMETHOD.
ENDCLASS.
