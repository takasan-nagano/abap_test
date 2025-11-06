*&---------------------------------------------------------------------*
*& Function Module  Z_UPDATE_DELIVERY_FROM_INVOICE
*&---------------------------------------------------------------------*
*& Author: Jules (AI Software Engineer)
*& Date:   2025-11-06 (Revised)
*&
*& Description:
*& This function module finds all delivery documents related to a given
*& invoice number. For each delivery, it updates the external delivery
*& ID (LIFEX) and a specific item text (ID 0003).
*& Results and errors are returned in the MSG table parameter.
*&---------------------------------------------------------------------*
FUNCTION z_update_delivery_from_invoice.
*"----------------------------------------------------------------------
*"*"Local Interface:
*"  IMPORTING
*"     VALUE(IV_INV_NUM) TYPE  VBRK-VBELN
*"     VALUE(IV_ASN_NUM) TYPE  LIKP-LIFEX
*"     VALUE(IV_EETL_INV_NUM) TYPE  CHAR132
*"  TABLES
*"      MSG STRUCTURE  ZLOS_RFCMESSAGE
*"----------------------------------------------------------------------

*----------------------------------------------------------------------*
* Data Declarations
*----------------------------------------------------------------------*
  TYPES: BEGIN OF ty_delivery,
           vbeln TYPE vbeln_vl,
         END OF ty_delivery.

  DATA: lt_deliveries TYPE TABLE OF ty_delivery,
        lv_error_flag TYPE abap_bool VALUE abap_false,
        lv_inv_num    TYPE vbrk-vbeln.


*----------------------------------------------------------------------*
* Main Processing Logic
*----------------------------------------------------------------------*

* 1. Clear output table
  REFRESH msg.

* 2. Zero-pad the invoice number
  CALL FUNCTION 'CONVERSION_EXIT_ALPHA_INPUT'
    EXPORTING
      input  = iv_inv_num
    IMPORTING
      output = lv_inv_num.

* 3. Get delivery numbers from the invoice
  PERFORM get_deliveries_from_invoice
    USING    lv_inv_num
    CHANGING lt_deliveries
             msg.

  IF lt_deliveries IS INITIAL.
    RETURN. " Message is already set in the subroutine
  ENDIF.

* 4. Process each delivery
  LOOP AT lt_deliveries INTO DATA(ls_delivery).
    PERFORM process_single_delivery
      USING    ls_delivery-vbeln
               iv_asn_num
               iv_eetl_inv_num
      CHANGING lv_error_flag
               msg.

    IF lv_error_flag = abap_true.
      EXIT. " Stop processing further deliveries on first error
    ENDIF.
  ENDLOOP.

* 5. Final transaction control
  PERFORM finalize_transaction
    USING    lv_error_flag
    CHANGING msg.


ENDFUNCTION.
*&---------------------------------------------------------------------*
*& Form  GET_DELIVERIES_FROM_INVOICE
*&---------------------------------------------------------------------*
FORM get_deliveries_from_invoice
  USING    iv_inv_num    TYPE vbrk-vbeln
  CHANGING ct_deliveries TYPE TABLE OF ty_delivery
           ct_msg        TYPE TABLE OF zlos_rfcmessage.

* --- [修正箇所] ---
* CORRESPONDING演算子では項目名が違うため(VGBELとVBELN)値が渡っていませんでした。
* SELECT時にAS句で項目名を合わせ、直接CHANGINGパラメータのテーブルに
* 値を格納するように修正しました。
  SELECT DISTINCT vgbel AS vbeln
    FROM vbrp
    INTO TABLE @ct_deliveries
    WHERE vbeln = @iv_inv_num
      AND vgbel IS NOT NULL AND vgbel <> ''.
* --- [修正ここまで] ---

  IF sy-subrc <> 0 OR ct_deliveries IS INITIAL.
    PERFORM add_message
      USING 'E'
            |請求伝票 '{ iv_inv_num }' に関連する出荷伝票が見つかりません。|
      CHANGING ct_msg.
  ENDIF.

ENDFORM.

*&---------------------------------------------------------------------*
*& Form  PROCESS_SINGLE_DELIVERY
*&---------------------------------------------------------------------*
FORM process_single_delivery
  USING    iv_delivery_num TYPE vbeln_vl
           iv_asn_num      TYPE likp-lifex
           iv_eetl_inv_num TYPE char132
  CHANGING cv_error_flag   TYPE abap_bool
           ct_msg          TYPE TABLE OF zlos_rfcmessage.

  DATA: lt_return TYPE TABLE OF bapiret2.

* 2a. Update delivery header
  PERFORM update_delivery_header
    USING    iv_delivery_num
             iv_asn_num
    CHANGING lt_return.

* Convert BAPI returns to MSG format
  LOOP AT lt_return INTO DATA(ls_return_bapi) WHERE type = 'E' OR type = 'A'.
    cv_error_flag = abap_true.
    PERFORM add_message
      USING ls_return_bapi-type
            ls_return_bapi-message
      CHANGING ct_msg.
  ENDLOOP.

  IF cv_error_flag = abap_true.
    RETURN. " Exit subroutine if header update failed
  ENDIF.

* 2b. Update delivery item texts
  PERFORM update_item_texts
    USING    iv_delivery_num
             iv_eetl_inv_num
    CHANGING cv_error_flag
             ct_msg.

ENDFORM.
*&---------------------------------------------------------------------*
*& Form  UPDATE_DELIVERY_HEADER
*&---------------------------------------------------------------------*
FORM update_delivery_header
  USING    iv_delivery_num TYPE vbeln_vl
           iv_asn_num      TYPE likp-lifex
  CHANGING ct_return       TYPE TABLE OF bapiret2.

  DATA: ls_header_data TYPE bapidlvheadchg,
        ls_header_ctrl TYPE bapidlvheadctrlchg.

  ls_header_data-deliv_numb = iv_delivery_num.
  ls_header_data-dlv_id_sd  = iv_asn_num.

  ls_header_ctrl-deliv_numb = iv_delivery_num.
  ls_header_ctrl-dlv_id_sd  = abap_true.

  CALL FUNCTION 'BAPI_OUTB_DELIVERY_CHANGE'
    EXPORTING
      header_data    = ls_header_data
      header_control = ls_header_ctrl
      delivery       = iv_delivery_num
    TABLES
      return         = ct_return.

ENDFORM.
*&---------------------------------------------------------------------*
*& Form  UPDATE_ITEM_TEXTS
*&---------------------------------------------------------------------*
FORM update_item_texts
  USING    iv_delivery_num TYPE vbeln_vl
           iv_text         TYPE char132
  CHANGING cv_error_flag   TYPE abap_bool
           ct_msg          TYPE TABLE OF zlos_rfcmessage.

  DATA: ls_thead TYPE thead,
        lt_tline TYPE TABLE OF tline,
        lv_name  TYPE thead-tdname.

  SELECT posnr
    FROM lips
    INTO TABLE @DATA(lt_posnr)
    WHERE vbeln = @iv_delivery_num.

  IF sy-subrc <> 0 OR lt_posnr IS INITIAL.
    RETURN. " No items to update, not considered an error
  ENDIF.

  ls_thead-tdobject = 'VBBPL'.
  ls_thead-tdid     = '0003'.
  ls_thead-tdspras  = sy-langu.
  DATA(ls_tline) = VALUE tline( tdline = iv_text ).
  APPEND ls_tline TO lt_tline.

  LOOP AT lt_posnr INTO DATA(ls_posnr).
    lv_name = |{ iv_delivery_num }{ ls_posnr-posnr }|.
    ls_thead-tdname = lv_name.

    CALL FUNCTION 'SAVE_TEXT'
      EXPORTING
        header          = ls_thead
        savemode_direct = 'X'
      TABLES
        lines           = lt_tline
      EXCEPTIONS OTHERS = 5.

    IF sy-subrc <> 0.
      cv_error_flag = abap_true;
      PERFORM add_message
        USING 'E'
              |出荷伝票 '{ iv_delivery_num }', 明細 '{ ls_posnr-posnr }' のテキスト更新エラー。|
        CHANGING ct_msg.
      EXIT.
    ENDIF.
  ENDLOOP.

ENDFORM.
*&---------------------------------------------------------------------*
*& Form  FINALIZE_TRANSACTION
*&---------------------------------------------------------------------*
FORM finalize_transaction
  USING    iv_error_flag TYPE abap_bool
  CHANGING ct_msg        TYPE TABLE OF zlos_rfcmessage.

  IF iv_error_flag = abap_true.
    CALL FUNCTION 'BAPI_TRANSACTION_ROLLBACK'.
    PERFORM add_message
      USING 'E'
            'エラーが発生したため、すべての変更を取り消しました。'
      CHANGING ct_msg.
  ELSE.
    CALL FUNCTION 'BAPI_TRANSACTION_COMMIT'
      EXPORTING
        wait = abap_true.
    PERFORM add_message
      USING 'S'
            '関連するすべての出荷伝票が正常に更新されました。'
      CHANGING ct_msg.
  ENDIF.

ENDFORM.
*&---------------------------------------------------------------------*
*& Form  ADD_MESSAGE
*&---------------------------------------------------------------------*
FORM add_message
  USING    iv_type TYPE zlos_rfcmessage-msg_type
           iv_text TYPE zlos_rfcmessage-msg_text
  CHANGING ct_msg  TYPE TABLE OF zlos_rfcmessage.

  DATA(ls_msg) = VALUE zlos_rfcmessage(
    msg_type = iv_type
    msg_text = iv_text
  ).
  APPEND ls_msg TO ct_msg.

ENDFORM.
