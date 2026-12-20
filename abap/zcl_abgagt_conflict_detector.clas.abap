CLASS zcl_abgagt_conflict_detector DEFINITION PUBLIC FINAL CREATE PUBLIC.
  PUBLIC SECTION.
    INTERFACES zif_abgagt_conflict_detector.

    METHODS constructor
      IMPORTING io_source_compare TYPE REF TO zif_abgagt_source_compare OPTIONAL.

    CLASS-METHODS get_instance
      RETURNING VALUE(ro_instance) TYPE REF TO zif_abgagt_conflict_detector.

  PRIVATE SECTION.
    DATA mo_source_compare TYPE REF TO zif_abgagt_source_compare.
    METHODS matches_baseline
      IMPORTING it_candidates TYPE string_table iv_baseline TYPE zabgagt_obj_meta-last_git_sha
      RETURNING VALUE(rv_matches) TYPE abap_bool
      RAISING zcx_abapgit_exception.
ENDCLASS.

CLASS zcl_abgagt_conflict_detector IMPLEMENTATION.

  METHOD constructor.
    mo_source_compare = io_source_compare.
    IF mo_source_compare IS NOT BOUND.
      mo_source_compare = NEW zcl_abgagt_source_compare( ).
    ENDIF.
  ENDMETHOD.

  METHOD get_instance.
    DATA lo_instance TYPE REF TO zcl_abgagt_conflict_detector.
    lo_instance = NEW #( ).
    ro_instance = lo_instance.
  ENDMETHOD.

  " ---------------------------------------------------------------------------
  " check_conflicts
  " ---------------------------------------------------------------------------
  METHOD zif_abgagt_conflict_detector~check_conflicts.
    LOOP AT it_files INTO DATA(ls_file).
      IF ls_file-obj_type = 'DEVC'. CONTINUE. ENDIF.

      " Load baseline from ZABGAGT_OBJ_META
      SELECT SINGLE last_git_sha, last_branch, last_pulled_at, last_pulled_by,
                    sys_changed_at, sys_changed_by
        FROM zabgagt_obj_meta
        WHERE obj_type = @ls_file-obj_type
          AND obj_name = @ls_file-obj_name
        INTO @DATA(ls_baseline).

      IF sy-subrc <> 0.
        " Preflight the stored fingerprint before a first import can commit.
        IF ls_file-obj_type = 'DTEL'.
          DATA(ls_first_source) = mo_source_compare->prepare(
            iv_obj_type = ls_file-obj_type iv_source = ls_file-content ).
          zif_abgagt_conflict_detector~calculate_sha( ls_first_source-comparable_source ).
        ELSE.
          zif_abgagt_conflict_detector~calculate_sha( ls_file-content ).
        ENDIF.
        CONTINUE.
      ENDIF.

      IF NOT matches( val = ls_baseline-last_git_sha regex = '[0-9a-fA-F]{40}' ).
        DATA(lv_baseline_kind) = COND string(
          WHEN ls_baseline-last_git_sha IS INITIAL THEN 'empty'
          WHEN ls_baseline-last_git_sha CP 'sha_*' THEN 'legacy fallback'
          ELSE 'malformed' ).
        zcx_abapgit_exception=>raise(
          |Untrusted conflict baseline for { ls_file-obj_type } { ls_file-obj_name } ({ lv_baseline_kind }); | &&
          |cannot verify local edits. No import. | &&
          |Review Git/SAP; approve file-scoped --conflict-mode ignore.| ).
      ENDIF.

      DATA(ls_git_source) = mo_source_compare->prepare(
        iv_obj_type = ls_file-obj_type iv_source = ls_file-content ).

      " Calculate current git SHA from remote file content
      DATA(lv_current_sha) = zif_abgagt_conflict_detector~calculate_sha( ls_file-content ).

      " Determine whether the local ABAP system has been modified since last pull.
      " Compare local content SHA against the stored baseline git SHA.
      " If local_content is not provided (old callers), default to unchanged (safe).

      IF ls_file-local_content IS NOT INITIAL.
        DATA(ls_local_source) = mo_source_compare->prepare(
          iv_obj_type = ls_file-obj_type iv_source = ls_file-local_content ).
        DATA(lv_local_sha) = zif_abgagt_conflict_detector~calculate_sha( ls_file-local_content ).
      ELSE.
        lv_local_sha = ls_baseline-last_git_sha.
      ENDIF.

      " If system already has the incoming content, the pull is idempotent — no real conflict.
      " This handles: edit in ADT → export to git → commit → pull the committed version.
      IF lv_local_sha = lv_current_sha.
        CONTINUE.
      ENDIF.

      IF matches_baseline( it_candidates = ls_git_source-baseline_candidates
                           iv_baseline = ls_baseline-last_git_sha ) = abap_true.
        lv_current_sha = ls_baseline-last_git_sha.
      ENDIF.
      IF ls_file-local_content IS NOT INITIAL.
        IF ls_git_source-comparable_source = ls_local_source-comparable_source.
          CONTINUE.
        ENDIF.
        IF matches_baseline( it_candidates = ls_local_source-baseline_candidates
                             iv_baseline = ls_baseline-last_git_sha ) = abap_true.
          lv_local_sha = ls_baseline-last_git_sha.
        ENDIF.
      ENDIF.

      " Determine what changed
      " shortcut: serializer-only differences can conflict; normalize only verified object-specific differences.
      DATA(lv_git_changed)     = xsdbool( lv_current_sha <> ls_baseline-last_git_sha ).
      DATA(lv_sys_changed)     = xsdbool( lv_local_sha <> ls_baseline-last_git_sha ).
      DATA(lv_branch_switched) = xsdbool( iv_branch <> ls_baseline-last_branch ).

      " Type 1: git changed AND system changed → SYSTEM_EDIT
      " Guard: skip when git SHA == local SHA (already in sync, e.g. right after
      " import which pushed the current system state to git — stale pull metadata
      " would otherwise trigger a spurious conflict).
      IF lv_git_changed = abap_true AND lv_sys_changed = abap_true
         AND lv_current_sha <> lv_local_sha.
        DATA ls_conflict TYPE zif_abgagt_conflict_detector=>ty_conflict.
        ls_conflict-obj_type       = ls_file-obj_type.
        ls_conflict-obj_name       = ls_file-obj_name.
        ls_conflict-conflict_type  = 'SYSTEM_EDIT'.
        ls_conflict-git_sha_old    = ls_baseline-last_git_sha.
        ls_conflict-git_sha_new    = lv_current_sha.
        ls_conflict-last_pulled_at = ls_baseline-last_pulled_at.
        ls_conflict-last_pulled_by = ls_baseline-last_pulled_by.
        APPEND ls_conflict TO rt_conflicts.
        CONTINUE.
      ENDIF.

      " Type 2: git changed AND branch switched
      " - Same person switching branches: intentional, safe → skip
      " - Different person last pulled: unexpected branch state → abort (BRANCH_SWITCH)
      IF lv_git_changed = abap_true AND lv_branch_switched = abap_true.
        IF ls_baseline-last_pulled_by = sy-uname.
          CONTINUE.  " Same user switched branches deliberately
        ENDIF.
        " Different user last pulled — abort
        CLEAR ls_conflict.
        ls_conflict-obj_type       = ls_file-obj_type.
        ls_conflict-obj_name       = ls_file-obj_name.
        ls_conflict-conflict_type  = 'BRANCH_SWITCH'.
        ls_conflict-git_sha_old    = ls_baseline-last_git_sha.
        ls_conflict-git_sha_new    = lv_current_sha.
        ls_conflict-branch_old     = ls_baseline-last_branch.
        ls_conflict-branch_new     = iv_branch.
        ls_conflict-last_pulled_at = ls_baseline-last_pulled_at.
        ls_conflict-last_pulled_by = ls_baseline-last_pulled_by.
        APPEND ls_conflict TO rt_conflicts.
        CONTINUE.
      ENDIF.

      " Type 3: system changed, git unchanged → LOCAL_EDIT
      " Pull would silently overwrite local ADT edits — must abort.
      IF lv_git_changed = abap_false AND lv_sys_changed = abap_true.
        CLEAR ls_conflict.
        ls_conflict-obj_type       = ls_file-obj_type.
        ls_conflict-obj_name       = ls_file-obj_name.
        ls_conflict-conflict_type  = 'LOCAL_EDIT'.
        ls_conflict-git_sha_old    = ls_baseline-last_git_sha.
        ls_conflict-last_pulled_at = ls_baseline-last_pulled_at.
        ls_conflict-last_pulled_by = ls_baseline-last_pulled_by.
        APPEND ls_conflict TO rt_conflicts.
        CONTINUE.
      ENDIF.

      " All other combinations are safe (fast-forward, no changes, etc.)
    ENDLOOP.
  ENDMETHOD.

  METHOD matches_baseline.
    LOOP AT it_candidates INTO DATA(lv_candidate).
      IF zif_abgagt_conflict_detector~calculate_sha( lv_candidate ) = iv_baseline.
        rv_matches = abap_true.
        RETURN.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  " ---------------------------------------------------------------------------
  " store_pull_metadata  (writes to ZABGAGT_OBJ_META)
  " ---------------------------------------------------------------------------
  METHOD zif_abgagt_conflict_detector~store_pull_metadata.
    DATA lv_now TYPE timestampl.
    GET TIME STAMP FIELD lv_now.

    " Bulk-fetch DEVCLASS from TADIR for all files in one round-trip.
    " PGMID = 'R3TR' is required: TADIR primary key is PGMID+OBJECT+OBJ_NAME,
    " omitting it causes the DB optimizer to match unexpected rows.
    TYPES: BEGIN OF ty_tadir_entry,
             object   TYPE tadir-object,
             obj_name TYPE tadir-obj_name,
             devclass TYPE tadir-devclass,
           END OF ty_tadir_entry.
    DATA lt_tadir TYPE HASHED TABLE OF ty_tadir_entry
                  WITH UNIQUE KEY object obj_name.
    IF it_files IS NOT INITIAL.
      SELECT object, obj_name, devclass
        FROM tadir
        FOR ALL ENTRIES IN @it_files
        WHERE pgmid    = 'R3TR'
          AND object   = @it_files-obj_type
          AND obj_name = @it_files-obj_name
        INTO CORRESPONDING FIELDS OF TABLE @lt_tadir.
    ENDIF.

    DATA lt_rows TYPE STANDARD TABLE OF zabgagt_obj_meta WITH DEFAULT KEY.
    LOOP AT it_files INTO DATA(ls_file).
      IF ls_file-obj_type = 'DEVC'. CONTINUE. ENDIF.
      DATA(lv_fingerprint_source) = ls_file-content.
      IF ls_file-obj_type = 'DTEL'.
        DATA(ls_source) = mo_source_compare->prepare(
          iv_obj_type = ls_file-obj_type iv_source = ls_file-content ).
        lv_fingerprint_source = ls_source-comparable_source.
      ENDIF.
      DATA(lv_sha) = zif_abgagt_conflict_detector~calculate_sha( lv_fingerprint_source ).

      DATA(ls_tadir) = VALUE ty_tadir_entry(
                         lt_tadir[ object   = ls_file-obj_type
                                   obj_name = ls_file-obj_name ] OPTIONAL ).
      APPEND VALUE zabgagt_obj_meta(
        obj_type       = ls_file-obj_type
        obj_name       = ls_file-obj_name
        last_git_sha   = lv_sha
        last_branch    = iv_branch
        last_pulled_at = lv_now
        last_pulled_by = sy-uname
        sys_changed_at = lv_now
        sys_changed_by = sy-uname
        devclass       = ls_tadir-devclass
      ) TO lt_rows.
    ENDLOOP.

    IF lt_rows IS NOT INITIAL.
      MODIFY zabgagt_obj_meta FROM TABLE @lt_rows. "#EC CI_SUBRC
    ENDIF.
  ENDMETHOD.

  " ---------------------------------------------------------------------------
  " get_conflict_report
  " ---------------------------------------------------------------------------
  METHOD zif_abgagt_conflict_detector~get_conflict_report.
    CHECK it_conflicts IS NOT INITIAL.

    DATA(lv_count) = lines( it_conflicts ).
    rv_report = |Pull aborted — { lv_count } conflict(s) detected\n\n|.

    LOOP AT it_conflicts INTO DATA(ls_conflict).
      rv_report = rv_report &&
        |Object:        { ls_conflict-obj_type } { ls_conflict-obj_name }\n| &&
        |Conflict type: { ls_conflict-conflict_type }\n|.

      CASE ls_conflict-conflict_type.
        WHEN 'SYSTEM_EDIT'.
          rv_report = rv_report &&
            |Git changed:   { ls_conflict-git_sha_old } → { ls_conflict-git_sha_new }\n| &&
            |Local content differs from the baseline; editor unknown| &&
            | (last pull by { ls_conflict-last_pulled_by })\n|.

        WHEN 'BRANCH_SWITCH'.
          rv_report = rv_report &&
            |Branch:        { ls_conflict-branch_old } → { ls_conflict-branch_new }\n| &&
            |Git changed:   { ls_conflict-git_sha_old } → { ls_conflict-git_sha_new }\n| &&
            |Last pull by { ls_conflict-last_pulled_by } (different user) — unexpected branch state\n|.

        WHEN 'LOCAL_EDIT'.
          rv_report = rv_report &&
            |Local content differs from the baseline; editor unknown| &&
            | (last pull by { ls_conflict-last_pulled_by })\n| &&
            |Git content unchanged — pull would overwrite local edits\n|.
      ENDCASE.

      rv_report = rv_report && |\n|.
    ENDLOOP.

    rv_report = rv_report &&
      |To override: abapgit-agent pull --conflict-mode ignore\n|.
  ENDMETHOD.

  " ---------------------------------------------------------------------------
  " calculate_sha  (SHA-1 via cl_abap_hmac)
  " ---------------------------------------------------------------------------
  METHOD zif_abgagt_conflict_detector~calculate_sha.
    DATA lv_hash TYPE string.

    TRY.

        TEST-SEAM fingerprint.
          DATA(lv_key) = cl_abap_codepage=>convert_to( source = 'abapgit-agent' ).
          cl_abap_hmac=>calculate_hmac_for_char(
            EXPORTING
              if_algorithm  = 'SHA1'
              if_key        = lv_key
              if_data       = iv_content
            IMPORTING
              ef_hmacstring = lv_hash ).
        END-TEST-SEAM.
        IF NOT matches( val = lv_hash regex = '[0-9a-fA-F]{40}' ).
          zcx_abapgit_exception=>raise( 'Invalid HMAC-SHA1 fingerprint result' ).
        ENDIF.
        rv_sha = lv_hash.
      CATCH cx_root INTO DATA(lx_hash).
        zcx_abapgit_exception=>raise( |Cannot fingerprint source: { lx_hash->get_text( ) }| ).
    ENDTRY.
  ENDMETHOD.

ENDCLASS.
