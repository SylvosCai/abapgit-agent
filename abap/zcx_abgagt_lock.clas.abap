CLASS zcx_abgagt_lock DEFINITION PUBLIC INHERITING FROM cx_no_check
  FINAL CREATE PUBLIC.
  PUBLIC SECTION.
    DATA code TYPE string READ-ONLY.
    METHODS constructor IMPORTING iv_code TYPE string iv_message TYPE string.
    METHODS get_text REDEFINITION.
  PRIVATE SECTION.
    DATA mv_message TYPE string.
ENDCLASS.

CLASS zcx_abgagt_lock IMPLEMENTATION.
  METHOD constructor.
    super->constructor( ).
    code = iv_code.
    mv_message = iv_message.
  ENDMETHOD.
  METHOD get_text.
    result = mv_message.
  ENDMETHOD.
ENDCLASS.
