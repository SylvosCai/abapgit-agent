CLASS zcl_abgagt_source_compare DEFINITION PUBLIC FINAL CREATE PUBLIC.
  PUBLIC SECTION.
    INTERFACES zif_abgagt_source_compare.
  PRIVATE SECTION.
    METHODS normalize_dtel
      IMPORTING iv_source TYPE string
      RETURNING VALUE(rv_source) TYPE string.
    METHODS is_supported_dtel
      IMPORTING is_dd04v TYPE dd04v
      RETURNING VALUE(rv_supported) TYPE abap_bool.
ENDCLASS.

CLASS zcl_abgagt_source_compare IMPLEMENTATION.
  METHOD zif_abgagt_source_compare~prepare.
    rs_source-comparable_source = iv_source.
    rs_source-baseline_candidates = VALUE #( ( iv_source ) ).
    IF iv_obj_type = 'DTEL'.
      rs_source-comparable_source = normalize_dtel( iv_source ).
      IF rs_source-comparable_source <> iv_source.
        rs_source-baseline_candidates = VALUE #( ( iv_source ) ( rs_source-comparable_source ) ).
      ENDIF.
      RETURN.
    ENDIF.
    IF iv_obj_type <> 'BDEF'.
      RETURN.
    ENDIF.

    " Native BDEF readback omits one terminal delimiter, not source whitespace.
    rs_source-comparable_source = replace( val = iv_source pcre = `\r?\n\z` with = `` ).
    " Multiple terminal delimiters must not match a one-delimiter historical baseline.
    FIND PCRE `\n\z` IN rs_source-comparable_source.
    IF sy-subrc = 0.
      RETURN.
    ENDIF.
    rs_source-baseline_candidates = VALUE #(
      ( rs_source-comparable_source )
      ( |{ rs_source-comparable_source }{ cl_abap_char_utilities=>newline }| )
      ( |{ rs_source-comparable_source }{ cl_abap_char_utilities=>cr_lf }| ) ).
  ENDMETHOD.

  METHOD normalize_dtel.
    rv_source = iv_source.
    IF iv_source IS INITIAL. RETURN. ENDIF.
    TRY.
        DATA(lo_input) = NEW zcl_abapgit_xml_input( iv_xml = iv_source ).
        DATA(ls_metadata) = lo_input->zif_abapgit_xml_input~get_metadata( ).
        IF ls_metadata-class <> 'LCL_OBJECT_DTEL' OR ls_metadata-version <> 'v1.0.0'. RETURN. ENDIF.
        DATA(lo_document) = lo_input->zif_abapgit_xml_input~get_raw( ).
        DATA(lo_values) = lo_document->find_from_name_ns( name = 'values' uri = 'http://www.sap.com/abapxml' ).
        IF lo_values IS NOT BOUND. RETURN. ENDIF.
        DATA(lo_children) = lo_values->get_children( ).
        " Ignore formatting text only; extra business nodes must remain exact.
        DATA lo_dd04v TYPE REF TO if_ixml_node.
        DO lo_children->get_length( ) TIMES.
          DATA(lo_child) = lo_children->get_item( sy-index - 1 ).
          IF lo_child->get_type( ) = if_ixml_node=>co_node_text AND
             matches( val = lo_child->get_value( ) pcre = `\A[ \t\r\n]*\z` ). CONTINUE. ENDIF.
          IF lo_dd04v IS BOUND OR lo_child->get_name( ) <> 'DD04V'. RETURN. ENDIF.
          lo_dd04v = lo_child.
        ENDDO.
        IF lo_dd04v IS NOT BOUND. RETURN. ENDIF.

        DATA ls_dd04v TYPE dd04v.
        DATA(lo_type) = CAST cl_abap_structdescr( cl_abap_typedescr=>describe_by_data( ls_dd04v ) ).
        DATA(lt_components) = lo_type->get_components( ).
        DATA lt_seen TYPE HASHED TABLE OF string WITH UNIQUE KEY table_line.
        DATA lo_parameter TYPE REF TO if_ixml_node.
        DATA(lo_fields) = lo_dd04v->get_children( ).
        DO lo_fields->get_length( ) TIMES.
          DATA(lo_field) = lo_fields->get_item( sy-index - 1 ).
          DATA(lv_name) = lo_field->get_name( ).
          INSERT lv_name INTO TABLE lt_seen.
          IF sy-subrc <> 0. RETURN. ENDIF.
          " PARAMID is not a DD04V component and abapGit discards it.
          IF lv_name = 'PARAMID'.
            lo_parameter = lo_field.
            CONTINUE.
          ENDIF.
          READ TABLE lt_components INTO DATA(ls_component) WITH KEY name = lv_name.
          IF sy-subrc <> 0. RETURN. ENDIF.
          IF ls_component-type->type_kind = cl_abap_typedescr=>typekind_char OR
             ls_component-type->type_kind = cl_abap_typedescr=>typekind_num.
            IF strlen( lo_field->get_value( ) ) > ls_component-type->length / cl_abap_char_utilities=>charsize.
              RETURN.
            ENDIF.
          ENDIF.
        ENDDO.
        IF lo_parameter IS BOUND.
          lo_dd04v->remove_child( lo_parameter ).
        ENDIF.
        CALL TRANSFORMATION id SOURCE XML lo_document RESULT dd04v = ls_dd04v.
        " shortcut: only verified elementary CHAR defaults; other DTEL forms stay exact.
        IF is_supported_dtel( ls_dd04v ) = abap_false. RETURN. ENDIF.
        IF ls_dd04v-outputlen IS INITIAL.
          ls_dd04v-outputlen = ls_dd04v-leng.
        ENDIF.
        CLEAR: ls_dd04v-as4user, ls_dd04v-as4date, ls_dd04v-as4time.
        CALL TRANSFORMATION id SOURCE dd04v = ls_dd04v RESULT XML rv_source.
      CATCH cx_root.
        rv_source = iv_source.
    ENDTRY.
  ENDMETHOD.

  METHOD is_supported_dtel.
    rv_supported = xsdbool( is_dd04v-datatype = 'CHAR' AND is_dd04v-domname IS INITIAL AND
      is_dd04v-refkind IS INITIAL AND is_dd04v-convexit IS INITIAL AND
      is_dd04v-signflag IS INITIAL AND is_dd04v-routputlen IS INITIAL AND
      is_dd04v-rollname IS NOT INITIAL AND is_dd04v-ddlanguage IS NOT INITIAL AND is_dd04v-leng IS NOT INITIAL ).
  ENDMETHOD.
ENDCLASS.
