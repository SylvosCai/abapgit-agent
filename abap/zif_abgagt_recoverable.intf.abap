INTERFACE zif_abgagt_recoverable PUBLIC.
  TYPES ty_item_ids TYPE STANDARD TABLE OF string WITH EMPTY KEY.

  TYPES: BEGIN OF ty_policy,
           recovery_relevant TYPE abap_bool,
           atomic_supported TYPE abap_bool,
           adapter_version TYPE i,
           retention_mode TYPE string,
           retention_days TYPE i,
           max_items TYPE i,
           max_payload_bytes TYPE i,
         END OF ty_policy.

  TYPES: BEGIN OF ty_recovery_options,
           subset_supported TYPE abap_bool,
           transport_kind TYPE string,
           transport_required TYPE abap_bool,
           local_change_allowed TYPE abap_bool,
         END OF ty_recovery_options.

  TYPES: BEGIN OF ty_proposal,
           target_kind TYPE string,
           target_name TYPE string,
           target_summary TYPE string,
           item_count TYPE i,
           item_ids TYPE ty_item_ids,
           recovery_options TYPE ty_recovery_options,
           payload_json TYPE string,
         END OF ty_proposal.

  TYPES: BEGIN OF ty_preview,
           view_type TYPE string,
           view_version TYPE i,
           data_json TYPE string,
         END OF ty_preview.

  TYPES: BEGIN OF ty_conflict,
           item_id TYPE string,
           reason TYPE string,
           message TYPE string,
         END OF ty_conflict.
  TYPES ty_conflicts TYPE STANDARD TABLE OF ty_conflict WITH EMPTY KEY.

  TYPES: BEGIN OF ty_effects,
           affected_items TYPE i,
           receipt_json TYPE string,
         END OF ty_effects.

  METHODS get_operation_policy
    IMPORTING iv_operation TYPE string
              iv_request_json TYPE string
    RETURNING VALUE(rs_policy) TYPE ty_policy
    RAISING zcx_abapgit_exception.

  METHODS prepare
    IMPORTING iv_operation TYPE string
              iv_request_json TYPE string
    RETURNING VALUE(rs_proposal) TYPE ty_proposal
    RAISING zcx_abapgit_exception.

  METHODS describe
    IMPORTING iv_operation TYPE string
              is_proposal TYPE ty_proposal
    RETURNING VALUE(rs_preview) TYPE ty_preview
    RAISING zcx_abapgit_exception.

  "! Validate under native domain protection held through the service transaction.
  METHODS validate_execution
    IMPORTING iv_operation TYPE string
              is_proposal TYPE ty_proposal
    RETURNING VALUE(rt_conflicts) TYPE ty_conflicts
    RAISING zcx_abapgit_exception.

  "! Apply without COMMIT or ROLLBACK; the shared service owns the transaction.
  METHODS apply
    IMPORTING iv_operation TYPE string
              is_proposal TYPE ty_proposal
    RETURNING VALUE(rs_effects) TYPE ty_effects
    RAISING zcx_abapgit_exception.

  METHODS prepare_recovery
    IMPORTING iv_operation TYPE string
              is_source TYPE ty_proposal
              it_item_ids TYPE ty_item_ids
              iv_request_json TYPE string
    RETURNING VALUE(rs_proposal) TYPE ty_proposal
    RAISING zcx_abapgit_exception.

  METHODS validate_recovery
    IMPORTING iv_operation TYPE string
              is_proposal TYPE ty_proposal
    RETURNING VALUE(rt_conflicts) TYPE ty_conflicts
    RAISING zcx_abapgit_exception.

  "! Compensate without COMMIT or ROLLBACK; no independent lifecycle bypass.
  METHODS apply_recovery
    IMPORTING iv_operation TYPE string
              is_proposal TYPE ty_proposal
    RETURNING VALUE(rs_effects) TYPE ty_effects
    RAISING zcx_abapgit_exception.

  "! Release domain enqueue protection on every successful or failed execution exit.
  METHODS release_locks.
ENDINTERFACE.
