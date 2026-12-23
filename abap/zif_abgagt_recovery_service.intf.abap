INTERFACE zif_abgagt_recovery_service PUBLIC.
  TYPES: BEGIN OF ty_annotations,
           description TYPE string,
           notes TYPE string,
         END OF ty_annotations.
  TYPES: BEGIN OF ty_retention,
           mode TYPE string,
           days TYPE i,
         END OF ty_retention.

  TYPES: BEGIN OF ty_result,
           success TYPE abap_bool,
           code TYPE string,
           error TYPE string,
           message TYPE string,
           command TYPE string,
           operation TYPE string,
           operation_id TYPE string,
           status TYPE string,
           target_kind TYPE string,
           target_name TYPE string,
           description TYPE string,
           notes TYPE string,
           target_summary TYPE string,
           item_count TYPE i,
           item_ids TYPE zif_abgagt_recoverable=>ty_item_ids,
           recovery_options TYPE zif_abgagt_recoverable=>ty_recovery_options,
           recovered_item_ids TYPE zif_abgagt_recoverable=>ty_item_ids,
           executed_at TYPE string,
           backup_state TYPE string,
           recover_until TYPE string,
           digest TYPE string,
           recovery_policy TYPE ty_retention,
           preview TYPE zif_abgagt_recoverable=>ty_preview,
           conflicts TYPE zif_abgagt_recoverable=>ty_conflicts,
           receipt_json TYPE string,
         END OF ty_result.

  TYPES: BEGIN OF ty_housekeeping_result,
           success TYPE abap_bool,
           code TYPE string,
           error TYPE string,
           dry_run TYPE abap_bool,
           eligible TYPE i,
           purged TYPE i,
           skipped TYPE i,
           failed TYPE i,
         END OF ty_housekeeping_result.

  TYPES: BEGIN OF ty_history_item,
           operation_id TYPE string,
           command TYPE string,
           operation TYPE string,
           object_type TYPE string,
           object_name TYPE string,
           description TYPE string,
           status TYPE string,
           item_count TYPE i,
           created_at TYPE string,
           backup_state TYPE string,
           recover_until TYPE string,
         END OF ty_history_item.
  TYPES ty_history_items TYPE STANDARD TABLE OF ty_history_item WITH EMPTY KEY.
  TYPES: BEGIN OF ty_history_result,
           success TYPE abap_bool,
           code TYPE string,
           error TYPE string,
           object_type TYPE string,
           object_name TYPE string,
           items TYPE ty_history_items,
           next_before TYPE string,
         END OF ty_history_result.

  METHODS list
    IMPORTING iv_object_type TYPE string OPTIONAL
              iv_object_name TYPE string OPTIONAL
              iv_limit TYPE i DEFAULT 20
              iv_before_id TYPE string OPTIONAL
    RETURNING VALUE(rs_result) TYPE ty_history_result.

  METHODS record
    IMPORTING iv_command TYPE string
              iv_operation TYPE string
              iv_request_json TYPE string
              is_annotations TYPE ty_annotations OPTIONAL
    RETURNING VALUE(rs_result) TYPE ty_result.

  METHODS get_status
    IMPORTING iv_operation_id TYPE string
              iv_with_preview TYPE abap_bool DEFAULT abap_false
    RETURNING VALUE(rs_result) TYPE ty_result.

  METHODS recover
    IMPORTING iv_operation_id TYPE string
              it_item_ids TYPE zif_abgagt_recoverable=>ty_item_ids OPTIONAL
              iv_request_json TYPE string
    RETURNING VALUE(rs_result) TYPE ty_result.

  METHODS housekeeping
    IMPORTING iv_dry_run TYPE abap_bool DEFAULT abap_true
    RETURNING VALUE(rs_result) TYPE ty_housekeeping_result.
ENDINTERFACE.
