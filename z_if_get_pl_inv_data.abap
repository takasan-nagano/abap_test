FUNCTION Z_IF_GET_PL_INV_DATA.
*"----------------------------------------------------------------------
*"*"Local Interface:
*"  IMPORTING
*"     VALUE(IV_INV_NUM) TYPE  VBRK-VBELN
*"  EXPORTING
*"     VALUE(ES_HEADER) TYPE  ZIFSXINV_HEADER
*"  TABLES
*"      ET_ITEMS STRUCTURE  ZIFTXINV_ITEM
*"      MSG STRUCTURE  ZLOS_RFCMESSAGE
*"----------------------------------------------------------------------

*&---------------------------------------------------------------------*
*&           Author: Jules (AI Software Engineer)
*&           Generated on: 2025/10/13 (Final Revision)
*&
*&  Description:
*&    This function module retrieves invoice details including header,
*&    items, addresses, and texts for a given invoice number.
*&    It is designed to run on SAP S/4HANA.
*&---------------------------------------------------------------------*

*--------------------------------------------------------------------*
* Local Data Declarations
*--------------------------------------------------------------------*
  DATA: ls_vbrk      TYPE vbrk,
        lt_vbrp      TYPE TABLE OF vbrp,
        ls_msg       TYPE zlos_rfcmessage,
        lv_subrc     TYPE sy-subrc.

*--------------------------------------------------------------------*
* Main Processing Logic
*--------------------------------------------------------------------*

* 1. Clear export parameters
  CLEAR: es_header, ls_msg.
  REFRESH: et_items, msg.

* 2. Validate input invoice number
  IF iv_inv_num IS INITIAL.
    ls_msg-msg_type = 'E'.
    ls_msg-msg_text = 'Invoice number is initial.'.
    APPEND ls_msg TO msg.
    EXIT.
  ENDIF.

* 3. Select billing data
  PERFORM select_billing_data
    USING    iv_inv_num
    CHANGING ls_vbrk
             lt_vbrp
             lv_subrc.

  IF lv_subrc <> 0.
    ls_msg-msg_type = 'E'.
    ls_msg-msg_text = |Invoice '{ iv_inv_num }' not found or has no items.|.
    APPEND ls_msg TO msg.
    EXIT.
  ENDIF.

* 4. Populate header and item data
  PERFORM populate_header
    USING    ls_vbrk
             lt_vbrp
    CHANGING es_header.

  PERFORM populate_items
    USING    ls_vbrk
             lt_vbrp
    CHANGING et_items.

* 5. Set success message if no errors occurred during sub-processes
  IF msg IS INITIAL.
    ls_msg-msg_type = 'S'.
    ls_msg-msg_text = 'Invoice data retrieved successfully.'.
    APPEND ls_msg TO msg.
  ENDIF.

ENDFUNCTION.
*&---------------------------------------------------------------------*
*&      Form  SELECT_BILLING_DATA
*&---------------------------------------------------------------------*
*&      Selects header and item data for the given invoice.
*&---------------------------------------------------------------------*
FORM select_billing_data
  USING    iv_vbeln   TYPE vbrk-vbeln
  CHANGING cs_vbrk    TYPE vbrk
           ct_vbrp    TYPE TABLE OF vbrp
           cv_subrc   TYPE sy-subrc.

  SELECT SINGLE *
    FROM vbrk
    INTO cs_vbrk
    WHERE vbeln = iv_vbeln.

  IF sy-subrc <> 0.
    cv_subrc = 4.
    EXIT.
  ENDIF.

  SELECT *
    FROM vbrp
    INTO TABLE ct_vbrp
    WHERE vbeln = iv_vbeln.

  IF sy-subrc <> 0 OR ct_vbrp IS INITIAL.
    cv_subrc = 4.
    EXIT.
  ENDIF.

  SORT ct_vbrp BY posnr.
  cv_subrc = 0.

ENDFORM.
*&---------------------------------------------------------------------*
*&      Form  POPULATE_HEADER
*&---------------------------------------------------------------------*
*&      Populates the export structure ES_HEADER.
*&---------------------------------------------------------------------*
FORM populate_header
  USING    is_vbrk    TYPE vbrk
           it_vbrp    TYPE TABLE OF vbrp
  CHANGING cs_header  TYPE zifsxinv_header.

  DATA: ls_vbrp_head   TYPE vbrp,
        ls_adrc_sold   TYPE adrc,
        ls_adrc_ship   TYPE adrc,
        lv_addr_sold   TYPE kna1-adrnr,
        lv_addr_ship   TYPE kna1-adrnr,
        lv_zterm_txt   TYPE text40.

* Read first item for ship-to and delivery info as per requirement
  READ TABLE it_vbrp INTO ls_vbrp_head INDEX 1.
  IF sy-subrc <> 0.
    EXIT. " Should not happen based on previous check
  ENDIF.

*--- Map VBRK data
  cs_header-inv_num   = is_vbrk-vbeln.
  cs_header-inv_date  = is_vbrk-fkdat.
  cs_header-custid    = is_vbrk-kunag.
  cs_header-incoterms = is_vbrk-inco1.
  cs_header-inco_loc  = is_vbrk-inco2_l.

*---[FINAL FIX] Get Sold-to address number from KNA1 using KUNAG
*               VBRK does not contain the address number directly.
  IF is_vbrk-kunag IS NOT INITIAL.
    SELECT SINGLE adrnr
      FROM kna1
      INTO lv_addr_sold
      WHERE kunnr = is_vbrk-kunag.
  ENDIF.

  PERFORM get_address
    USING    lv_addr_sold
    CHANGING ls_adrc_sold.

  cs_header-c_name   = ls_adrc_sold-name1.
  cs_header-c_street = ls_adrc_sold-street.
  cs_header-c_city1  = ls_adrc_sold-city1.
  cs_header-c_city2  = ls_adrc_sold-city2.
  cs_header-c_pcode  = ls_adrc_sold-post_code1.

*--- Map Ship-to data from first item
  cs_header-shipid = ls_vbrp_head-kunwe_ana.

*---[FIX] Get Ship-to address number from customer master (KNA1)
*       VBRP does not contain the address number directly.
  IF ls_vbrp_head-kunwe_ana IS NOT INITIAL.
    SELECT SINGLE adrnr
      FROM kna1
      INTO lv_addr_ship
      WHERE kunnr = ls_vbrp_head-kunwe_ana.
  ENDIF.

  PERFORM get_address
    USING    lv_addr_ship
    CHANGING ls_adrc_ship.

  cs_header-s_name   = ls_adrc_ship-name1.
  cs_header-s_street = ls_adrc_ship-street.
  cs_header-s_city1  = ls_adrc_ship-city1.
  cs_header-s_city2  = ls_adrc_ship-city2.
  cs_header-s_pcode  = ls_adrc_ship-post_code1.

*--- Get Delivery Data from first item's delivery
  IF ls_vbrp_head-vgtyp = 'J'. " Only for delivery-related billing
*   --[FIX] Added '@' escape for host variables in INTO clause.
    SELECT SINGLE wadat, lfdat
      FROM likp
      INTO (@cs_header-etd, @cs_header-eta)
      WHERE vbeln = ls_vbrp_head-vgbel.
  ENDIF.

*--- Get Header Texts
  PERFORM get_text
    USING    '0001'
             is_vbrk-vbeln
             'VBBK'
             '' " No item number for header text
    CHANGING cs_header-freight.

  PERFORM get_text
    USING    '0002'
             is_vbrk-vbeln
             'VBBK'
             ''
    CHANGING cs_header-shipping_remark.

*--- Get Payment Term Text
  SELECT SINGLE text1
    FROM t052u
    INTO lv_zterm_txt
    WHERE spras = sy-langu
      AND zterm = is_vbrk-zterm.
  IF sy-subrc = 0.
    cs_header-zterm = lv_zterm_txt.
  ENDIF.

ENDFORM.
*&---------------------------------------------------------------------*
*&      Form  POPULATE_ITEMS
*&---------------------------------------------------------------------*
*&      Populates the export table ET_ITEMS.
*&---------------------------------------------------------------------*
*--[FIX] Changed parameter type from unknown 'ZIFTXINV_ITEM_TTY' to generic 'STANDARD TABLE'.
FORM populate_items
  USING    is_vbrk    TYPE vbrk
           it_vbrp    TYPE TABLE OF vbrp
  CHANGING ct_items   TYPE STANDARD TABLE.

  DATA: ls_item      TYPE ziftxinv_item.

  IF it_vbrp IS INITIAL.
    EXIT.
  ENDIF.

* Get related sales order data for all items at once for better performance
  SELECT vbeln, posnr, kdmat
    FROM vbap
    INTO TABLE @DATA(lt_vbap)
    FOR ALL ENTRIES IN @it_vbrp
    WHERE vbeln = @it_vbrp-aubel
      AND posnr = @it_vbrp-aupos.

  SELECT vbeln, posnr, bstkd
    FROM vbkd
    INTO TABLE @DATA(lt_vbkd)
    FOR ALL ENTRIES IN @it_vbrp
    WHERE vbeln = @it_vbrp-aubel
      AND posnr = @it_vbrp-aupos.

  LOOP AT it_vbrp INTO DATA(ls_vbrp).
    CLEAR ls_item.

*--- Map VBRP data
    ls_item-inv_item   = ls_vbrp-posnr.
    ls_item-so_num     = ls_vbrp-aubel.
    ls_item-so_item    = ls_vbrp-aupos.
    ls_item-do_num     = ls_vbrp-vgbel.
    ls_item-mat_code   = ls_vbrp-matnr.
    ls_item-qty        = ls_vbrp-fkimg.
    ls_item-mat_name   = ls_vbrp-arktx.
    ls_item-um         = ls_vbrp-vrkme.
    ls_item-net_weight = ls_vbrp-ntgew.
    ls_item-gross_wght = ls_vbrp-brgew.
    ls_item-volume     = ls_vbrp-volum.

*--- Get Item Text
    PERFORM get_text
      USING    '0003'
               ls_vbrp-vbeln
               'VBBP'
               ls_vbrp-posnr
      CHANGING ls_item-itm_remark.

*--- Get data from related Sales Order item (VBAP, VBKD)
    READ TABLE lt_vbap INTO DATA(ls_vbap_item) WITH KEY vbeln = ls_vbrp-aubel posnr = ls_vbrp-aupos.
    IF sy-subrc = 0.
      ls_item-custpn = ls_vbap_item-kdmat.
    ENDIF.

    READ TABLE lt_vbkd INTO DATA(ls_vbkd_item) WITH KEY vbeln = ls_vbrp-aubel posnr = ls_vbrp-aupos.
    IF sy-subrc = 0.
      ls_item-ponum = ls_vbkd_item-bstkd.
    ENDIF.

*--- Calculate Unit Price
    PERFORM calculate_unit_price
      USING    ls_vbrp-knumv_ana
               is_vbrk-waerk
               ls_vbrp-fkimg
      CHANGING ls_item-uprice.

    APPEND ls_item TO ct_items.
  ENDLOOP.

ENDFORM.
*&---------------------------------------------------------------------*
*&      Form  GET_ADDRESS
*&---------------------------------------------------------------------*
*&      Selects a single address record.
*&---------------------------------------------------------------------*
FORM get_address
  USING    iv_addrnumber TYPE adrc-addrnumber
  CHANGING cs_adrc       TYPE adrc.

  CLEAR cs_adrc.
  IF iv_addrnumber IS NOT INITIAL.
    SELECT SINGLE *
      FROM adrc
      INTO cs_adrc
      WHERE addrnumber = iv_addrnumber.
  ENDIF.

ENDFORM.
*&---------------------------------------------------------------------*
*&      Form  GET_TEXT
*&---------------------------------------------------------------------*
*&      Reads text using READ_TEXT function module.
*&---------------------------------------------------------------------*
FORM get_text
  USING    iv_id      TYPE thead-tdid
           iv_name    TYPE thead-tdname
           iv_object  TYPE thead-tdobject
           iv_posnr   TYPE vbrp-posnr
  CHANGING cv_text    TYPE string.

  DATA: lt_lines TYPE TABLE OF tline.
  DATA: lv_name  TYPE thead-tdname.

  lv_name = iv_name.
  IF iv_posnr IS NOT INITIAL.
    CONCATENATE iv_name iv_posnr INTO lv_name.
  ENDIF.

  CLEAR cv_text.
  CALL FUNCTION 'READ_TEXT'
    EXPORTING
      id       = iv_id
      language = sy-langu
      name     = lv_name
      object   = iv_object
    TABLES
      lines    = lt_lines
    EXCEPTIONS
      OTHERS   = 5.

  IF sy-subrc = 0.
    cv_text = REDUCE string( INIT txt = ``
                             FOR ls_line IN lt_lines
                             NEXT txt = txt && COND #( WHEN txt = `` THEN `` ELSE ` ` ) && ls_line-tdline ).
  ENDIF.

ENDFORM.
*&---------------------------------------------------------------------*
*&      Form  CALCULATE_UNIT_PRICE
*&---------------------------------------------------------------------*
*&      Calculates and formats the unit price.
*&---------------------------------------------------------------------*
FORM calculate_unit_price
  USING    iv_knumv   TYPE vbrk-knumv_ana
           iv_waerk   TYPE vbrk-waerk
           iv_fkimg   TYPE vbrp-fkimg
  CHANGING cv_uprice  TYPE string.

  DATA: ls_prcd_elements TYPE prcd_elements,
        lv_price         TYPE p DECIMALS 3. " Use packed number for calculation

  CLEAR cv_uprice.
* S4/HANA uses PRCD_ELEMENTS instead of KONV
  SELECT SINGLE kwert, kpein
    FROM prcd_elements
    INTO @DATA(ls_price_cond)
    WHERE knumv = iv_knumv
      AND kschl = 'Z001'. " Condition Type for Unit Price

  IF sy-subrc = 0.
*   Calculate price based on pricing unit (KPEIN)
    IF ls_price_cond-kpein IS NOT INITIAL AND ls_price_cond-kpein <> 0.
      lv_price = ls_price_cond-kwert / ls_price_cond-kpein.
    ELSE.
      lv_price = ls_price_cond-kwert.
    ENDIF.

*   Format with currency settings
    WRITE lv_price TO cv_uprice CURRENCY iv_waerk.
    CONDENSE cv_uprice.
  ENDIF.

ENDFORM.
