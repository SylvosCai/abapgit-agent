CLASS zcl_abgagt_command_operation DEFINITION PUBLIC FINAL CREATE PUBLIC.
  PUBLIC SECTION.
    INTERFACES zif_abgagt_command.
    TYPES: BEGIN OF ty_params,
             action TYPE string,
             object_type TYPE string,
             object_name TYPE string,
             limit TYPE i,
             before_id TYPE string,
             operation_id TYPE string,
             include_preview TYPE abap_bool,
             item_ids TYPE zif_abgagt_recoverable=>ty_item_ids,
             transport TYPE string,
             no_transport TYPE abap_bool,
             dry_run TYPE abap_bool,
           END OF ty_params.
    METHODS constructor
      IMPORTING io_service TYPE REF TO zif_abgagt_recovery_service OPTIONAL.
    CLASS-METHODS parse_params
      IMPORTING iv_json TYPE string
      RETURNING VALUE(rs_params) TYPE ty_params
      RAISING zcx_abapgit_exception.
    "! Shared operation DTO serialization for recording domain commands.
    CLASS-METHODS serialize_result
      IMPORTING is_result TYPE zif_abgagt_recovery_service=>ty_result
                iv_with_preview TYPE abap_bool
      RETURNING VALUE(rv_json) TYPE string
      RAISING zcx_abapgit_exception.
  PRIVATE SECTION.
    DATA mo_service TYPE REF TO zif_abgagt_recovery_service.
    CLASS-METHODS validate_id
      IMPORTING iv_id TYPE string
      RAISING zcx_abapgit_exception.
    CLASS-METHODS validate_list
      IMPORTING iv_has_limit TYPE abap_bool iv_has_before TYPE abap_bool
                iv_has_type TYPE abap_bool iv_has_name TYPE abap_bool
      CHANGING cs_params TYPE ty_params
      RAISING zcx_abapgit_exception.
    CLASS-METHODS validate_items
      IMPORTING it_item_ids TYPE zif_abgagt_recoverable=>ty_item_ids
      RAISING zcx_abapgit_exception.
ENDCLASS.

CLASS zcl_abgagt_command_operation IMPLEMENTATION.
  METHOD constructor.
    mo_service = COND #( WHEN io_service IS BOUND THEN io_service
                         ELSE NEW zcl_abgagt_recovery_service( ) ).
  ENDMETHOD.

  METHOD validate_id.
    IF strlen( iv_id ) <> 36 OR NOT matches( val = iv_id
      regex = '[0-9a-fA-F]{8}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{12}' ).
      zcx_abapgit_exception=>raise( 'INVALID_REQUEST: canonical operation UUID required' ).
    ENDIF.
  ENDMETHOD.

  METHOD validate_list.
    cs_params-object_type = to_upper( cs_params-object_type ).
    cs_params-object_name = to_upper( cs_params-object_name ).
    IF ( iv_has_type <> abap_true AND iv_has_name <> abap_true )
       OR ( iv_has_type = abap_true AND NOT matches( val = cs_params-object_type pcre = `\A[A-Z0-9]{1,4}\z` ) )
       OR ( iv_has_name = abap_true AND cs_params-object_name IS INITIAL )
       OR strlen( cs_params-object_name ) > 120
       OR cs_params-object_name <> shift_right( val = shift_left( val = cs_params-object_name ) )
       OR contains( val = cs_params-object_name pcre = `[\x00-\x1f\x7f]` ).
      zcx_abapgit_exception=>raise( 'INVALID_REQUEST: exact object type/name required' ).
    ENDIF.
    IF iv_has_limit <> abap_true.
      cs_params-limit = 20.
    ENDIF.
    IF cs_params-limit < 1 OR cs_params-limit > 100.
      zcx_abapgit_exception=>raise( 'INVALID_REQUEST: history limit must be 1..100' ).
    ENDIF.
    IF iv_has_before = abap_true.
      validate_id( cs_params-before_id ).
      cs_params-before_id = to_lower( cs_params-before_id ).
    ENDIF.
  ENDMETHOD.

  METHOD validate_items.
    DATA lt_items TYPE HASHED TABLE OF string WITH UNIQUE KEY table_line.
    LOOP AT it_item_ids INTO DATA(lv_item).
      IF lv_item IS INITIAL OR matches( val = lv_item pcre = `\s*` )
         OR contains( val = lv_item pcre = `[\x00-\x1f\x7f]` ).
        zcx_abapgit_exception=>raise( 'INVALID_REQUEST: invalid item ID' ).
      ENDIF.
      INSERT lv_item INTO TABLE lt_items.
      IF sy-subrc <> 0.
        zcx_abapgit_exception=>raise( 'INVALID_REQUEST: duplicate item ID' ).
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD parse_params.
    DATA lt_fields TYPE HASHED TABLE OF string WITH UNIQUE KEY table_line.
    DATA(lv_depth) = 0.
    DATA lv_field TYPE string.
    DATA lv_root TYPE abap_bool.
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
              DATA(lt_attributes) = lo_open->get_attributes( ).
              lv_depth += 1.
              CASE lv_depth.
                WHEN 1.
                  IF lv_root = abap_true OR lo_open->qname-name <> 'object' OR lt_attributes IS NOT INITIAL.
                    zcx_abapgit_exception=>raise( 'INVALID_REQUEST: one JSON object required' ).
                  ENDIF.
                  lv_root = abap_true.
                WHEN 2.
                  IF lines( lt_attributes ) <> 1 OR lt_attributes[ 1 ]->qname-name <> 'name'.
                    zcx_abapgit_exception=>raise( 'INVALID_REQUEST: named member required' ).
                  ENDIF.
                  lv_field = lt_attributes[ 1 ]->get_value( ).
                  INSERT lv_field INTO TABLE lt_fields.
                  IF sy-subrc <> 0.
                    zcx_abapgit_exception=>raise( 'INVALID_REQUEST: duplicate member' ).
                  ENDIF.
                  DATA(lv_type) = SWITCH string( lv_field
                    WHEN 'action' OR 'object_type' OR 'object_name' OR 'before_id' OR 'operation_id' OR 'transport' THEN 'str'
                    WHEN 'limit' THEN 'num'
                    WHEN 'include_preview' OR 'no_transport' OR 'dry_run' THEN 'bool'
                    WHEN 'item_ids' THEN 'array'
                    ELSE '' ).
                  IF lv_type IS INITIAL OR lo_open->qname-name <> lv_type.
                    zcx_abapgit_exception=>raise( 'INVALID_REQUEST: unknown member or invalid JSON type' ).
                  ENDIF.
                WHEN 3.
                  IF lv_field <> 'item_ids' OR lo_open->qname-name <> 'str' OR lt_attributes IS NOT INITIAL.
                    zcx_abapgit_exception=>raise( 'INVALID_REQUEST: item IDs must be strings' ).
                  ENDIF.
                WHEN OTHERS.
                  zcx_abapgit_exception=>raise( 'INVALID_REQUEST: nested values are unsupported' ).
              ENDCASE.
            WHEN if_sxml_node=>co_nt_value.
              IF lv_field = 'limit'.
                DATA(lv_number) = CAST if_sxml_value_node( lo_node )->get_value( ).
                IF NOT matches( val = lv_number pcre = `\A[1-9][0-9]{0,2}\z` ).
                  zcx_abapgit_exception=>raise( 'INVALID_REQUEST: integer history limit required' ).
                ENDIF.
              ENDIF.
            WHEN if_sxml_node=>co_nt_element_close.
              lv_depth -= 1.
          ENDCASE.
        ENDDO.
        IF lv_root <> abap_true OR lv_depth <> 0.
          zcx_abapgit_exception=>raise( 'INVALID_REQUEST: complete JSON object required' ).
        ENDIF.
        /ui2/cl_json=>deserialize( EXPORTING json = iv_json CHANGING data = rs_params ).
      CATCH zcx_abapgit_exception INTO DATA(lx_request).
        RAISE EXCEPTION lx_request.
      CATCH cx_root.
        zcx_abapgit_exception=>raise( 'INVALID_REQUEST: malformed JSON request' ).
    ENDTRY.

    DATA(lt_allowed) = SWITCH string_table( rs_params-action
      WHEN 'list' THEN VALUE #( ( `action` ) ( `object_type` ) ( `object_name` ) ( `limit` ) ( `before_id` ) )
      WHEN 'show' THEN VALUE #( ( `action` ) ( `operation_id` ) ( `include_preview` ) )
      WHEN 'recover' THEN VALUE #( ( `action` ) ( `operation_id` ) ( `item_ids` ) ( `transport` ) ( `no_transport` ) )
      WHEN 'housekeeping' THEN VALUE #( ( `action` ) ( `dry_run` ) )
      ELSE VALUE #( ) ).
    IF lt_allowed IS INITIAL.
      zcx_abapgit_exception=>raise( 'INVALID_REQUEST: unsupported action' ).
    ENDIF.
    LOOP AT lt_fields INTO DATA(lv_member).
      IF NOT line_exists( lt_allowed[ table_line = lv_member ] ).
        zcx_abapgit_exception=>raise( 'INVALID_REQUEST: member not valid for action' ).
      ENDIF.
    ENDLOOP.
    CASE rs_params-action.
      WHEN 'list'.
        validate_list( EXPORTING iv_has_limit = xsdbool( line_exists( lt_fields[ table_line = 'limit' ] ) )
          iv_has_before = xsdbool( line_exists( lt_fields[ table_line = 'before_id' ] ) )
          iv_has_type = xsdbool( line_exists( lt_fields[ table_line = 'object_type' ] ) )
          iv_has_name = xsdbool( line_exists( lt_fields[ table_line = 'object_name' ] ) )
          CHANGING cs_params = rs_params ).
      WHEN 'show'.
        validate_id( rs_params-operation_id ).
        rs_params-operation_id = to_lower( rs_params-operation_id ).
      WHEN 'recover'.
        validate_id( rs_params-operation_id ).
        rs_params-operation_id = to_lower( rs_params-operation_id ).
        IF line_exists( lt_fields[ table_line = 'item_ids' ] ) AND rs_params-item_ids IS INITIAL.
          zcx_abapgit_exception=>raise( 'INVALID_REQUEST: empty item selection' ).
        ENDIF.
        validate_items( rs_params-item_ids ).
        IF rs_params-transport IS NOT INITIAL AND
           ( strlen( rs_params-transport ) <> 10 OR NOT matches( val = rs_params-transport regex = '[A-Z0-9]{3}K[0-9]{6}' )
             OR rs_params-no_transport = abap_true ).
          zcx_abapgit_exception=>raise( 'INVALID_REQUEST: invalid transport/local options' ).
        ENDIF.
        IF line_exists( lt_fields[ table_line = 'transport' ] ) AND rs_params-transport IS INITIAL.
          zcx_abapgit_exception=>raise( 'INVALID_REQUEST: empty transport' ).
        ENDIF.
      WHEN 'housekeeping'.
        IF NOT line_exists( lt_fields[ table_line = 'dry_run' ] ).
          rs_params-dry_run = abap_true.
        ENDIF.
    ENDCASE.
  ENDMETHOD.

  METHOD zif_abgagt_command~get_name.
    rv_name = zif_abgagt_command=>gc_operation.
  ENDMETHOD.

  METHOD zif_abgagt_command~execute.
    DATA(ls_result) = VALUE zif_abgagt_recovery_service=>ty_result( ).
    DATA(lv_dispatched) = abap_false.
    TRY.
        DATA ls_params TYPE ty_params.
        ls_params = is_param.
        " Revalidate even for native callers; HTTP parsing also rejects unknown JSON members.
        IF ls_params-action = 'housekeeping'.
          DATA: BEGIN OF ls_cleanup_params,
                  action TYPE string,
                  dry_run TYPE abap_bool,
                END OF ls_cleanup_params.
          ls_cleanup_params = CORRESPONDING #( ls_params ).
          ls_params = parse_params( /ui2/cl_json=>serialize( data = ls_cleanup_params
            pretty_name = /ui2/cl_json=>pretty_mode-low_case ) ).
        ELSE.
          ls_params = parse_params( /ui2/cl_json=>serialize( data = ls_params
            pretty_name = /ui2/cl_json=>pretty_mode-low_case compress = abap_true ) ).
        ENDIF.
        lv_dispatched = abap_true.
        CASE ls_params-action.
          WHEN 'list'.
            DATA(ls_history) = mo_service->list( iv_object_type = ls_params-object_type
              iv_object_name = ls_params-object_name iv_limit = ls_params-limit iv_before_id = ls_params-before_id ).
            rv_result = /ui2/cl_json=>serialize( data = ls_history pretty_name = /ui2/cl_json=>pretty_mode-low_case ).
            RETURN.
          WHEN 'show'.
            ls_result = mo_service->get_status( iv_operation_id = ls_params-operation_id
              iv_with_preview = ls_params-include_preview ).
          WHEN 'recover'.
            DATA: BEGIN OF ls_settings,
                    transport TYPE string,
                    no_transport TYPE abap_bool,
                  END OF ls_settings.
            ls_settings = CORRESPONDING #( ls_params ).
            ls_result = mo_service->recover( iv_operation_id = ls_params-operation_id
              it_item_ids = ls_params-item_ids
              iv_request_json = /ui2/cl_json=>serialize(
                data = ls_settings pretty_name = /ui2/cl_json=>pretty_mode-low_case ) ).
          WHEN 'housekeeping'.
            DATA(ls_cleanup) = mo_service->housekeeping( ls_params-dry_run ).
            rv_result = /ui2/cl_json=>serialize( data = ls_cleanup pretty_name = /ui2/cl_json=>pretty_mode-low_case ).
            RETURN.
        ENDCASE.
      CATCH cx_root INTO DATA(lx_error).
        ls_result-success = abap_false.
        ls_result-code = COND #( WHEN lv_dispatched = abap_true THEN 'EXECUTION_ERROR' ELSE 'INVALID_REQUEST' ).
        ls_result-error = lx_error->get_text( ).
        IF lv_dispatched = abap_true AND ls_params-action = 'recover'.
          ls_result-operation_id = ls_params-operation_id.
          ls_result-status = 'UNCERTAIN'.
          ls_result-error = 'Recovery outcome could not be confirmed; inspect the same operation ID before retrying'.
        ENDIF.
    ENDTRY.
    TRY.
        rv_result = serialize_result( is_result = ls_result iv_with_preview = ls_params-include_preview ).
      CATCH zcx_abapgit_exception.
        CLEAR ls_result.
        ls_result-code = 'EXECUTION_ERROR'.
        ls_result-error = 'Operation response could not be serialized safely'.
        IF lv_dispatched = abap_true AND ls_params-action = 'recover'.
          ls_result-operation_id = ls_params-operation_id.
          ls_result-status = 'UNCERTAIN'.
        ENDIF.
        rv_result = /ui2/cl_json=>serialize( data = ls_result pretty_name = /ui2/cl_json=>pretty_mode-low_case ).
    ENDTRY.
  ENDMETHOD.

  METHOD serialize_result.
    DATA lt_members TYPE string_table.
    DATA(lo_type) = CAST cl_abap_structdescr( cl_abap_typedescr=>describe_by_data( is_result ) ).
    LOOP AT lo_type->get_components( ) INTO DATA(ls_component).
      ASSIGN COMPONENT ls_component-name OF STRUCTURE is_result TO FIELD-SYMBOL(<lv_value>).
      DATA(lv_name) = to_lower( ls_component-name ).
      DATA(lv_json) = VALUE string( ).
      CASE ls_component-name.
        WHEN 'RECEIPT_JSON'.
          IF is_result-receipt_json IS INITIAL.
            CONTINUE.
          ENDIF.
          " Validate the fragment independently before embedding a domain receipt.
          TRY.
              DATA(lo_reader) = cl_sxml_string_reader=>create(
                cl_abap_codepage=>convert_to( source = is_result-receipt_json ) ).
              DATA(lo_node) = lo_reader->read_next_node( ).
              IF lo_reader->xml_type <> if_sxml=>co_xt_json OR lo_node IS NOT BOUND
                 OR lo_node->type <> if_sxml_node=>co_nt_element_open.
                zcx_abapgit_exception=>raise( 'Invalid operation receipt JSON' ).
              ENDIF.
              DATA(lo_open) = CAST if_sxml_open_element( lo_node ).
              IF lo_open->qname-name <> 'object'.
                zcx_abapgit_exception=>raise( 'Operation receipt must be an object' ).
              ENDIF.
              WHILE lo_reader->node_type <> if_sxml_node=>co_nt_final.
                lo_reader->next_node( ).
              ENDWHILE.
            CATCH cx_root.
              zcx_abapgit_exception=>raise( 'Invalid operation receipt JSON' ).
          ENDTRY.
          lv_name = 'receipt'.
          lv_json = is_result-receipt_json.
        WHEN 'NOTES'.
          IF iv_with_preview <> abap_true OR is_result-success <> abap_true.
            CONTINUE.
          ENDIF.
          lv_json = /ui2/cl_json=>serialize( data = is_result-notes ).
        WHEN 'PREVIEW'.
          IF iv_with_preview <> abap_true OR is_result-success <> abap_true.
            CONTINUE.
          ENDIF.
          lv_json = /ui2/cl_json=>serialize( data = <lv_value> pretty_name = /ui2/cl_json=>pretty_mode-low_case ).
        WHEN 'ITEM_IDS' OR 'RECOVERY_OPTIONS'.
          IF is_result-item_ids IS INITIAL.
            CONTINUE.
          ENDIF.
          IF ls_component-name = 'ITEM_IDS'.
            lv_json = /ui2/cl_json=>serialize( data = is_result-item_ids ).
          ELSE.
            DATA(lv_kind) = COND string( WHEN is_result-recovery_options-transport_kind IS INITIAL THEN 'null'
              ELSE /ui2/cl_json=>serialize( data = is_result-recovery_options-transport_kind ) ).
            lv_json = |\{"subset_supported":{ /ui2/cl_json=>serialize( data = is_result-recovery_options-subset_supported ) },| &&
              |"transport_kind":{ lv_kind },"transport_required":{ /ui2/cl_json=>serialize( data = is_result-recovery_options-transport_required ) },| &&
              |"local_change_allowed":{ /ui2/cl_json=>serialize( data = is_result-recovery_options-local_change_allowed ) }\}|.
          ENDIF.
        WHEN 'RECOVER_UNTIL' OR 'EXECUTED_AT'.
          lv_json = COND #( WHEN <lv_value> IS INITIAL THEN 'null' ELSE /ui2/cl_json=>serialize( data = <lv_value> ) ).
        WHEN OTHERS.
          lv_json = /ui2/cl_json=>serialize( data = <lv_value> pretty_name = /ui2/cl_json=>pretty_mode-low_case ).
      ENDCASE.
      APPEND /ui2/cl_json=>serialize( data = lv_name ) && ':' && lv_json TO lt_members.
    ENDLOOP.
    rv_json = '{' && concat_lines_of( table = lt_members sep = ',' ) && '}'.
  ENDMETHOD.
ENDCLASS.
