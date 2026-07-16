*&---------------------------------------------------------------------*
*& Report  ZSD_140_CREDIT_AUTO_RELEASE
*&---------------------------------------------------------------------*
*& WRICEF        : 140
*& Client        : Astral Limited (Project UDAY)
*& Module        : SD
*& Type          : Enhancement (Batch program)
*& Description    : Custom auto credit-release program.
*&                  Credit-blocked sales orders are released automatically
*&                  based on the customer's credit exposure and the overdue
*&                  tolerance derived from Customer Group 2 (KVGR2):
*&                    - Distributor : 60 overdue days tolerance
*&                    - Dealer      : 55 overdue days tolerance
*&                  Applicable to the Paints division (Sales Org 4000).
*&---------------------------------------------------------------------*
REPORT zsd_140_credit_auto_release.

*&---------------------------------------------------------------------*
*& Global type definitions
*&---------------------------------------------------------------------*
TYPES: BEGIN OF ty_order,
         vbeln       TYPE vbak-vbeln,      " Blocked sales order
         kunnr       TYPE vbak-kunnr,      " Sold-to party
         knkli       TYPE vbak-knkli,      " Credit account (buying group)
         bukrs       TYPE vbak-bukrs_vf,   " Company code
         vkorg       TYPE vbak-vkorg,      " Sales organization
         kvgr2       TYPE vbkd-kvgr2,      " Customer group 2 (Distr./Dealer)
         order_value TYPE vbap-netwr,      " Accumulated NETWR + tax
       END OF ty_order,
       tt_order TYPE STANDARD TABLE OF ty_order WITH EMPTY KEY.

TYPES: BEGIN OF ty_credit,
         knkli        TYPE vbak-knkli,     " Credit account / BP
         credit_limit TYPE ukmbp_cms_sgm-credit_limit,
         exposure     TYPE ukmbp_cms_sgm-credit_limit,
       END OF ty_credit,
       tt_credit TYPE SORTED TABLE OF ty_credit WITH UNIQUE KEY knkli.

TYPES: BEGIN OF ty_member,
         knkli TYPE vbak-knkli,            " Credit account
         kunnr TYPE kunnr,                 " Member customer of buying group
       END OF ty_member,
       tt_member TYPE STANDARD TABLE OF ty_member WITH EMPTY KEY.

TYPES: BEGIN OF ty_overdue,
         knkli        TYPE vbak-knkli,     " Credit account
         overdue_days TYPE i,              " Maximum overdue days of the group
       END OF ty_overdue,
       tt_overdue TYPE SORTED TABLE OF ty_overdue WITH UNIQUE KEY knkli.

TYPES: BEGIN OF ty_log,
         vbeln        TYPE vbak-vbeln,
         kunnr        TYPE vbak-kunnr,
         knkli        TYPE vbak-knkli,
         kvgr2        TYPE vbkd-kvgr2,
         order_value  TYPE vbap-netwr,
         exposure     TYPE ukmbp_cms_sgm-credit_limit,
         credit_limit TYPE ukmbp_cms_sgm-credit_limit,
         overdue_days TYPE i,
         status       TYPE c LENGTH 10,
         message      TYPE c LENGTH 60,
       END OF ty_log,
       tt_log TYPE STANDARD TABLE OF ty_log WITH EMPTY KEY.

*&---------------------------------------------------------------------*
*& Constants
*&---------------------------------------------------------------------*
CONSTANTS:
  gc_stvarv_salesorg TYPE rvari_vnam VALUE 'SALESORGANIZATION',
  gc_cmgst_blocked   TYPE c LENGTH 1 VALUE 'B',   " Credit status = Blocked
  gc_posnr_header    TYPE vbkd-posnr VALUE '000000',
  gc_kkber_default   TYPE kkber      VALUE '2000',
  gc_regul           TYPE c LENGTH 1 VALUE 'X',
  gc_erlta           TYPE c LENGTH 2 VALUE '01',
  gc_erlst           TYPE c LENGTH 2 VALUE '00',
  gc_shkzg_credit    TYPE shkzg      VALUE 'H',    " Credit posting (excluded)
  gc_blart_ab        TYPE blart      VALUE 'AB',   " Document type excluded
  gc_synchron        TYPE c LENGTH 1 VALUE 'X',
  gc_actvt_release   TYPE activ_auth VALUE '43',
  gc_days_distr      TYPE i VALUE 60,              " Distributor tolerance
  gc_days_dealer     TYPE i VALUE 55,              " Dealer tolerance
  " Customer Group 2 codes - to be aligned with SPRO configuration.
  gc_kvgr2_distr     TYPE vbkd-kvgr2 VALUE '01',   " Distributor
  gc_kvgr2_dealer    TYPE vbkd-kvgr2 VALUE '02',   " Dealer
  gc_status_released TYPE c LENGTH 10 VALUE 'RELEASED',
  gc_status_skipped  TYPE c LENGTH 10 VALUE 'SKIPPED',
  gc_status_error    TYPE c LENGTH 10 VALUE 'ERROR'.

*&---------------------------------------------------------------------*
*& Global data
*&---------------------------------------------------------------------*
DATA:
  gt_order   TYPE tt_order,
  gt_credit  TYPE tt_credit,
  gt_member  TYPE tt_member,
  gt_overdue TYPE tt_overdue,
  gt_log     TYPE tt_log,
  gv_vkorg   TYPE vbak-vkorg.

*&---------------------------------------------------------------------*
*& Selection screen
*&---------------------------------------------------------------------*
SELECTION-SCREEN BEGIN OF BLOCK b01 WITH FRAME TITLE TEXT-b01.
SELECT-OPTIONS s_vkorg FOR gv_vkorg.
SELECTION-SCREEN END OF BLOCK b01.

*&---------------------------------------------------------------------*
*& Events
*&---------------------------------------------------------------------*
INITIALIZATION.
  PERFORM set_default_salesorg.

AT SELECTION-SCREEN.
  PERFORM validate_selection.

START-OF-SELECTION.
  PERFORM check_authorization.
  PERFORM get_blocked_orders.        " Step 1 - blocked customers & orders
  IF gt_order IS INITIAL.
    MESSAGE 'No credit-blocked sales orders found for the selection' TYPE 'S'.
    RETURN.
  ENDIF.
  PERFORM get_order_values.          " Step 1 - order value from VBAP
  PERFORM get_customer_group.        " Step 1 - KVGR2 from VBKD
  PERFORM get_credit_data.           " Step 2 - exposure & credit limit
  PERFORM get_buying_group.          " Step 3 - buying group members
  PERFORM get_overdue_days.          " Step 3 - open item check & BSID
  PERFORM process_and_release.       " Step 2 gate + Step 3/4 release

END-OF-SELECTION.
  PERFORM display_log.               " Output

*&---------------------------------------------------------------------*
*& Form set_default_salesorg
*&  Default the sales organization from STVARV parameter
*&  SALESORGANIZATION (TVARVC).
*&---------------------------------------------------------------------*
FORM set_default_salesorg.

  SELECT sign, opti, low, high
    FROM tvarvc
    WHERE name = @gc_stvarv_salesorg
    INTO TABLE @DATA(lt_var).
  IF sy-subrc <> 0.
    RETURN.
  ENDIF.

  LOOP AT lt_var INTO DATA(ls_var).
    APPEND VALUE #( sign   = COND #( WHEN ls_var-sign IS NOT INITIAL
                                     THEN ls_var-sign ELSE 'I' )
                    option = COND #( WHEN ls_var-opti IS NOT INITIAL
                                     THEN ls_var-opti ELSE 'EQ' )
                    low    = ls_var-low
                    high   = ls_var-high ) TO s_vkorg.
  ENDLOOP.

ENDFORM.

*&---------------------------------------------------------------------*
*& Form validate_selection
*&  Validate that at least one valid sales organization is entered.
*&---------------------------------------------------------------------*
FORM validate_selection.

  IF s_vkorg[] IS INITIAL.
    MESSAGE 'Please enter a sales organization' TYPE 'E'.
  ENDIF.

  SELECT SINGLE vkorg
    FROM tvko
    WHERE vkorg IN @s_vkorg
    INTO @DATA(lv_vkorg).
  IF sy-subrc <> 0.
    MESSAGE 'Sales organization does not exist' TYPE 'E'.
  ENDIF.

ENDFORM.

*&---------------------------------------------------------------------*
*& Form check_authorization
*&  Authorization check per sales organization (V_VBAK_VKO).
*&---------------------------------------------------------------------*
FORM check_authorization.

  SELECT DISTINCT vkorg
    FROM tvko
    WHERE vkorg IN @s_vkorg
    INTO TABLE @DATA(lt_vkorg).
  IF sy-subrc <> 0.
    RETURN.
  ENDIF.

  LOOP AT lt_vkorg INTO DATA(ls_vkorg).
    AUTHORITY-CHECK OBJECT 'V_VBAK_VKO'
      ID 'VKORG' FIELD ls_vkorg-vkorg
      ID 'ACTVT' FIELD gc_actvt_release.
    IF sy-subrc <> 0.
      MESSAGE |No authorization to release orders for sales org { ls_vkorg-vkorg }|
              TYPE 'E'.
    ENDIF.
  ENDLOOP.

ENDFORM.

*&---------------------------------------------------------------------*
*& Form get_blocked_orders
*&  Step 1 - Derive credit-blocked customers and sales orders
*&  (equivalent of VKM4 / RVKRED01 for CMGST = 'B').
*&---------------------------------------------------------------------*
FORM get_blocked_orders.

  SELECT vbeln,
         kunnr,
         knkli,
         bukrs_vf AS bukrs,
         vkorg
    FROM vbak
    WHERE vkorg IN @s_vkorg
      AND cmgst =  @gc_cmgst_blocked
    INTO CORRESPONDING FIELDS OF TABLE @gt_order.
  IF sy-subrc <> 0.
    CLEAR gt_order.
  ENDIF.

ENDFORM.

*&---------------------------------------------------------------------*
*& Form get_order_values
*&  Step 1 - Accumulate order value (NETWR + tax) per sales order.
*&---------------------------------------------------------------------*
FORM get_order_values.

  TYPES: BEGIN OF lty_value,
           vbeln       TYPE vbap-vbeln,
           order_value TYPE vbap-netwr,
         END OF lty_value.
  DATA lt_value TYPE SORTED TABLE OF lty_value WITH UNIQUE KEY vbeln.

  DATA(lt_keys) = VALUE tt_order( FOR <ord> IN gt_order ( vbeln = <ord>-vbeln ) ).
  SORT lt_keys BY vbeln.
  DELETE ADJACENT DUPLICATES FROM lt_keys COMPARING vbeln.
  IF lt_keys IS INITIAL.
    RETURN.
  ENDIF.

  SELECT vbeln,
         netwr,
         mwsbp
    FROM vbap
    FOR ALL ENTRIES IN @lt_keys
    WHERE vbeln = @lt_keys-vbeln
    INTO TABLE @DATA(lt_items).
  IF sy-subrc <> 0.
    RETURN.
  ENDIF.

  LOOP AT lt_items INTO DATA(ls_item).
    COLLECT VALUE lty_value( vbeln       = ls_item-vbeln
                             order_value = ls_item-netwr + ls_item-mwsbp )
            INTO lt_value.
  ENDLOOP.

  LOOP AT gt_order ASSIGNING FIELD-SYMBOL(<order>).
    READ TABLE lt_value INTO DATA(ls_value)
         WITH TABLE KEY vbeln = <order>-vbeln.
    IF sy-subrc = 0.
      <order>-order_value = ls_value-order_value.
    ENDIF.
  ENDLOOP.

ENDFORM.

*&---------------------------------------------------------------------*
*& Form get_customer_group
*&  Step 1 - Read Customer Group 2 (KVGR2) per sales order (VBKD header).
*&---------------------------------------------------------------------*
FORM get_customer_group.

  DATA(lt_keys) = VALUE tt_order( FOR <ord> IN gt_order ( vbeln = <ord>-vbeln ) ).
  SORT lt_keys BY vbeln.
  DELETE ADJACENT DUPLICATES FROM lt_keys COMPARING vbeln.
  IF lt_keys IS INITIAL.
    RETURN.
  ENDIF.

  SELECT vbeln,
         kvgr2
    FROM vbkd
    FOR ALL ENTRIES IN @lt_keys
    WHERE vbeln = @lt_keys-vbeln
      AND posnr = @gc_posnr_header
    INTO TABLE @DATA(lt_vbkd).
  IF sy-subrc <> 0.
    RETURN.
  ENDIF.
  SORT lt_vbkd BY vbeln.

  LOOP AT gt_order ASSIGNING FIELD-SYMBOL(<order>).
    READ TABLE lt_vbkd INTO DATA(ls_vbkd)
         WITH KEY vbeln = <order>-vbeln BINARY SEARCH.
    IF sy-subrc = 0.
      <order>-kvgr2 = ls_vbkd-kvgr2.
    ENDIF.
  ENDLOOP.

ENDFORM.

*&---------------------------------------------------------------------*
*& Form get_credit_data
*&  Step 2 - Derive credit exposure and credit limit customer-wise
*&  (SAP Credit Management - UKM_MALUS_DISPLAY data).
*&---------------------------------------------------------------------*
FORM get_credit_data.

  DATA lt_keys TYPE SORTED TABLE OF vbak-knkli WITH UNIQUE KEY table_line.

  LOOP AT gt_order INTO DATA(ls_order).
    IF ls_order-knkli IS NOT INITIAL.
      INSERT ls_order-knkli INTO TABLE lt_keys.
    ENDIF.
  ENDLOOP.
  IF lt_keys IS INITIAL.
    RETURN.
  ENDIF.

  " Credit limit per business partner / credit segment.
  SELECT partner,
         credit_limit
    FROM ukmbp_cms_sgm
    FOR ALL ENTRIES IN @lt_keys
    WHERE partner = @lt_keys-table_line
    INTO TABLE @DATA(lt_limit).
  IF sy-subrc <> 0.
    RETURN.
  ENDIF.

  " Credit exposure (current liability) per business partner. The
  " exact FSCM source shown by UKM_MALUS_DISPLAY must be confirmed
  " against the credit management configuration during unit testing.
  SELECT partner,
         credit_exposure
    FROM ukmbp_cms
    FOR ALL ENTRIES IN @lt_keys
    WHERE partner = @lt_keys-table_line
    INTO TABLE @DATA(lt_expos).
  IF sy-subrc <> 0.
    CLEAR lt_expos.
  ENDIF.
  SORT lt_expos BY partner.

  LOOP AT lt_limit INTO DATA(ls_limit).
    DATA(ls_credit) = VALUE ty_credit( knkli        = ls_limit-partner
                                       credit_limit = ls_limit-credit_limit ).
    READ TABLE lt_expos INTO DATA(ls_expos)
         WITH KEY partner = ls_limit-partner BINARY SEARCH.
    IF sy-subrc = 0.
      ls_credit-exposure = ls_expos-credit_exposure.
    ENDIF.
    INSERT ls_credit INTO TABLE gt_credit.
  ENDLOOP.

ENDFORM.

*&---------------------------------------------------------------------*
*& Form get_buying_group
*&  Step 3 - Derive buying group: all customers sharing the same
*&  credit account (KNKLI) via KNKK.
*&---------------------------------------------------------------------*
FORM get_buying_group.

  DATA lt_keys TYPE SORTED TABLE OF vbak-knkli WITH UNIQUE KEY table_line.

  LOOP AT gt_order INTO DATA(ls_order).
    IF ls_order-knkli IS NOT INITIAL.
      INSERT ls_order-knkli INTO TABLE lt_keys.
    ENDIF.
  ENDLOOP.
  IF lt_keys IS INITIAL.
    RETURN.
  ENDIF.

  SELECT knkli,
         kunnr
    FROM knkk
    FOR ALL ENTRIES IN @lt_keys
    WHERE knkli = @lt_keys-table_line
    INTO TABLE @gt_member.
  IF sy-subrc <> 0.
    CLEAR gt_member.
  ENDIF.

ENDFORM.

*&---------------------------------------------------------------------*
*& Form get_overdue_days
*&  Step 3 - Determine oldest open item per buying group member and,
*&  for members with an open item, derive the overdue days from BSID.
*&---------------------------------------------------------------------*
FORM get_overdue_days.

  DATA lt_qualified TYPE tt_member.
  DATA lv_gjahr     TYPE gjahr.
  DATA lv_wrbtr     TYPE wrbtr.
  DATA lv_faedt     TYPE d.

  IF gt_member IS INITIAL.
    RETURN.
  ENDIF.

  " Company codes in scope (built from the blocked orders).
  DATA lr_bukrs TYPE RANGE OF bukrs.
  lr_bukrs = VALUE #( FOR <ord> IN gt_order
                      WHERE ( bukrs IS NOT INITIAL )
                      ( sign = 'I' option = 'EQ' low = <ord>-bukrs ) ).
  SORT lr_bukrs BY low.
  DELETE ADJACENT DUPLICATES FROM lr_bukrs COMPARING low.

  " Oldest open item check per member (CUSTOMER_OLDEST_OPEN_ITEM).
  LOOP AT gt_member INTO DATA(ls_member).
    CLEAR: lv_wrbtr, lv_faedt.

    CALL FUNCTION 'CUSTOMER_OLDEST_OPEN_ITEM'
      EXPORTING
        i_kunnr = ls_member-kunnr
        i_kkber = gc_kkber_default
        i_regul = gc_regul
        i_erlta = gc_erlta
        i_erlst = gc_erlst
      IMPORTING
        e_faedt = lv_faedt
        e_wrbtr = lv_wrbtr
      EXCEPTIONS
        OTHERS  = 1.
    IF sy-subrc = 0 AND ( lv_wrbtr IS NOT INITIAL OR lv_faedt IS NOT INITIAL ).
      APPEND ls_member TO lt_qualified.
    ENDIF.
  ENDLOOP.

  IF lt_qualified IS INITIAL.
    RETURN.
  ENDIF.
  SORT lt_qualified BY kunnr.
  DELETE ADJACENT DUPLICATES FROM lt_qualified COMPARING kunnr.

  " BSID overdue items for the qualified members only.
  lv_gjahr = sy-datum(4).

  SELECT kunnr,
         bukrs,
         zfbdt,
         zbd1t
    FROM bsid
    FOR ALL ENTRIES IN @lt_qualified
    WHERE kunnr =  @lt_qualified-kunnr
      AND bukrs IN @lr_bukrs
      AND gjahr =  @lv_gjahr
      AND shkzg <> @gc_shkzg_credit
      AND blart <> @gc_blart_ab
    INTO TABLE @DATA(lt_bsid).
  IF sy-subrc <> 0.
    RETURN.
  ENDIF.

  " Map member customer -> credit account for aggregation.
  SORT gt_member BY kunnr.

  LOOP AT lt_bsid INTO DATA(ls_bsid).
    DATA(lv_overdue) = CONV i( sy-datum - ( ls_bsid-zfbdt + ls_bsid-zbd1t ) ).
    " Consider overdue items only (positive value).
    IF lv_overdue <= 0.
      CONTINUE.
    ENDIF.

    READ TABLE gt_member INTO DATA(ls_map)
         WITH KEY kunnr = ls_bsid-kunnr BINARY SEARCH.
    IF sy-subrc <> 0.
      CONTINUE.
    ENDIF.

    READ TABLE gt_overdue ASSIGNING FIELD-SYMBOL(<over>)
         WITH TABLE KEY knkli = ls_map-knkli.
    IF sy-subrc = 0.
      IF lv_overdue > <over>-overdue_days.
        <over>-overdue_days = lv_overdue.
      ENDIF.
    ELSE.
      INSERT VALUE ty_overdue( knkli        = ls_map-knkli
                               overdue_days = lv_overdue )
             INTO TABLE gt_overdue.
    ENDIF.
  ENDLOOP.

ENDFORM.

*&---------------------------------------------------------------------*
*& Form process_and_release
*&  Step 2 gate (exposure vs. limit) + Step 3 tolerance check +
*&  Step 4 release (SD_ORDER_CREDIT_RELEASE).
*&---------------------------------------------------------------------*
FORM process_and_release.

  LOOP AT gt_order INTO DATA(ls_order).

    DATA(ls_log) = VALUE ty_log( vbeln       = ls_order-vbeln
                                 kunnr       = ls_order-kunnr
                                 knkli       = ls_order-knkli
                                 kvgr2       = ls_order-kvgr2
                                 order_value = ls_order-order_value ).

    " Step 2 - credit exposure vs. credit limit.
    READ TABLE gt_credit INTO DATA(ls_credit)
         WITH TABLE KEY knkli = ls_order-knkli.
    IF sy-subrc <> 0.
      ls_log-status  = gc_status_skipped.
      ls_log-message = 'No credit master data found'.
      APPEND ls_log TO gt_log.
      CONTINUE.
    ENDIF.
    ls_log-exposure     = ls_credit-exposure.
    ls_log-credit_limit = ls_credit-credit_limit.

    DATA(lv_total) = ls_credit-exposure + ls_order-order_value.
    IF lv_total > ls_credit-credit_limit.
      ls_log-status  = gc_status_skipped.
      ls_log-message = 'Total exposure exceeds credit limit'.
      APPEND ls_log TO gt_log.
      CONTINUE.
    ENDIF.

    " Step 3 - overdue tolerance based on Customer Group 2.
    DATA lv_tolerance TYPE i.
    CASE ls_order-kvgr2.
      WHEN gc_kvgr2_distr.
        lv_tolerance = gc_days_distr.
      WHEN gc_kvgr2_dealer.
        lv_tolerance = gc_days_dealer.
      WHEN OTHERS.
        ls_log-status  = gc_status_skipped.
        ls_log-message = 'Customer group 2 not Distributor/Dealer'.
        APPEND ls_log TO gt_log.
        CONTINUE.
    ENDCASE.

    READ TABLE gt_overdue INTO DATA(ls_overdue)
         WITH TABLE KEY knkli = ls_order-knkli.
    DATA lv_overdue_days TYPE i.
    lv_overdue_days = COND #( WHEN sy-subrc = 0 THEN ls_overdue-overdue_days
                                                ELSE 0 ).
    ls_log-overdue_days = lv_overdue_days.

    IF lv_overdue_days < lv_tolerance.
      PERFORM release_order USING    ls_order-vbeln
                            CHANGING  ls_log.
    ELSE.
      ls_log-status  = gc_status_skipped.
      ls_log-message = 'Overdue days exceed tolerance'.
    ENDIF.

    APPEND ls_log TO gt_log.
  ENDLOOP.

ENDFORM.

*&---------------------------------------------------------------------*
*& Form release_order
*&  Step 4 - Release the credit-blocked sales order.
*&---------------------------------------------------------------------*
FORM release_order USING    iv_vbeln TYPE vbak-vbeln
                   CHANGING cs_log   TYPE ty_log.

  CALL FUNCTION 'SD_ORDER_CREDIT_RELEASE'
    EXPORTING
      vbeln      = iv_vbeln
      if_synchron = gc_synchron
    EXCEPTIONS
      OTHERS     = 1.
  IF sy-subrc = 0.
    COMMIT WORK AND WAIT.
    cs_log-status  = gc_status_released.
    cs_log-message = 'Sales order released'.
  ELSE.
    ROLLBACK WORK.
    cs_log-status  = gc_status_error.
    cs_log-message = 'Release failed (SD_ORDER_CREDIT_RELEASE)'.
  ENDIF.

ENDFORM.

*&---------------------------------------------------------------------*
*& Form display_log
*&  Output - display the processing result as an ALV list.
*&---------------------------------------------------------------------*
FORM display_log.

  IF gt_log IS INITIAL.
    MESSAGE 'No sales orders processed' TYPE 'S'.
    RETURN.
  ENDIF.

  TRY.
      cl_salv_table=>factory(
        IMPORTING
          r_salv_table = DATA(lo_alv)
        CHANGING
          t_table      = gt_log ).

      lo_alv->get_functions( )->set_all( abap_true ).
      lo_alv->get_columns( )->set_optimize( abap_true ).
      lo_alv->display( ).

    CATCH cx_salv_msg INTO DATA(lx_salv).
      MESSAGE lx_salv->get_text( ) TYPE 'E'.
  ENDTRY.

ENDFORM.
