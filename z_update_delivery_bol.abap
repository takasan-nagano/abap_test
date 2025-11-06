*&---------------------------------------------------------------------*
*& Function Module  Z_UPDATE_DELIVERY_BOL
*&---------------------------------------------------------------------*
*& Author: Jules (AI Software Engineer)
*& Date:   2025-11-06
*&
*& Description:
*& This function module serves as a wrapper for the unreleased function
*& module 'WS_DELIVERY_UPDATE' to safely update the Bill of Lading
*& (LIKP-FRABN) for a given outbound delivery.
*&
*& IMPORTANT: This module uses 'WS_DELIVERY_UPDATE', which is not
*& officially released or supported by SAP. Use with caution and
*& after thorough testing in your development environment.
*& The calling program is responsible for the final COMMIT or ROLLBACK.
*&---------------------------------------------------------------------*
FUNCTION z_update_delivery_bol.
*"----------------------------------------------------------------------
*"*"Local Interface:
*"  IMPORTING
*"     VALUE(IV_DELIVERY_NUM) TYPE  LIKP-VBELN
*"     VALUE(IV_BILL_OF_LADING) TYPE  LIKP-FRABN
*"  TABLES
*"      ET_RETURN STRUCTURE  BAPIRET2
*"----------------------------------------------------------------------

*----------------------------------------------------------------------*
* Data Declarations
*----------------------------------------------------------------------*
  DATA: ls_vbkok      TYPE vbkok,
        lt_prot       TYPE TABLE OF prott,
        lv_error_flag TYPE abap_bool VALUE abap_false.

*----------------------------------------------------------------------*
* Main Processing
*----------------------------------------------------------------------*

* 1. Clear return table
  REFRESH et_return.

* 2. Input Validation
  IF iv_delivery_num IS INITIAL.
    PERFORM add_message_to_return
      USING 'E' 'VF' '001' '出荷伝票番号が指定されていません。' '' '' '' ''
      CHANGING et_return.
    RETURN.
  ENDIF.

* 3. Check if delivery exists
  SELECT SINGLE vbeln
    FROM likp
    INTO @DATA(lv_vbeln)
    WHERE vbeln = @iv_delivery_num.
  IF sy-subrc <> 0.
    PERFORM add_message_to_return
      USING 'E' 'VF' '013' |出荷伝票 '{ iv_delivery_num }' が見つかりません。| iv_delivery_num '' '' ''
      CHANGING et_return.
    RETURN.
  ENDIF.


* 4. Prepare parameters for WS_DELIVERY_UPDATE
*  Set the key and the field to be changed.
  ls_vbkok-vbeln_vl = iv_delivery_num.
  ls_vbkok-frabn    = iv_bill_of_lading. " Bill of Lading field

* 5. Call the update function module
  CALL FUNCTION 'WS_DELIVERY_UPDATE'
    EXPORTING
      vbkok_wa           = ls_vbkok
      synchron           = 'X' " Synchronous update processing
      commit             = ' ' " Do NOT commit here, caller is responsible
      delivery           = iv_delivery_num
      if_database_update = '1' " Perform database update
      if_error_messages_send_0 = 'X' " Do not send error messages as popup
    TABLES
      prot               = lt_prot.

* 6. Process the return messages
  PERFORM convert_prot_to_bapiret2
    USING    lt_prot
    CHANGING et_return.

ENDFunción.

*&---------------------------------------------------------------------*
*&      Form  ADD_MESSAGE_TO_RETURN
*&---------------------------------------------------------------------*
*       Helper routine to create a BAPIRET2 message
*----------------------------------------------------------------------*
FORM add_message_to_return
  USING    iv_type     TYPE bapiret2-type
           iv_msgid    TYPE bapiret2-id
           iv_msgno    TYPE bapiret2-number
           iv_msg      TYPE bapiret2-message
           iv_msgv1    TYPE bapiret2-message_v1
           iv_msgv2    TYPE bapiret2-message_v2
           iv_msgv3    TYPE bapiret2-message_v3
           iv_msgv4    TYPE bapiret2-message_v4
  CHANGING ct_return   TYPE TABLE OF bapiret2.

  DATA(ls_return) = VALUE bapiret2(
    type        = iv_type
    id          = iv_msgid
    number      = iv_msgno
    message     = iv_msg
    message_v1  = iv_msgv1
    message_v2  = iv_msgv2
    message_v3  = iv_msgv3
    message_v4  = iv_msgv4
  ).
  APPEND ls_return TO ct_return.

ENDFORM.

*&---------------------------------------------------------------------*
*&      Form  CONVERT_PROT_TO_BAPIRET2
*&---------------------------------------------------------------------*
*       Converts the PROTT message structure to BAPIRET2
*----------------------------------------------------------------------*
FORM convert_prot_to_bapiret2
  USING    it_prot     TYPE TABLE OF prott
  CHANGING ct_return   TYPE TABLE OF bapiret2.

  DATA: ls_return TYPE bapiret2.

  LOOP AT it_prot INTO DATA(ls_prot).
    CLEAR ls_return.
    ls_return-type       = ls_prot-msgty.
    ls_return-id         = ls_prot-msgid.
    ls_return-number     = ls_prot-msgno.
    ls_return-message_v1 = ls_prot-msgv1.
    ls_return-message_v2 = ls_prot-msgv2.
    ls_return-message_v3 = ls_prot-msgv3.
    ls_return-message_v4 = ls_prot-msgv4.

    " Populate the message text
    CALL FUNCTION 'MESSAGE_TEXT_BUILD'
      EXPORTING
        msgid               = ls_return-id
        msgnr               = ls_return-number
        msgv1               = ls_return-message_v1
        msgv2               = ls_return-message_v2
        msgv3               = ls_return-message_v3
        msgv4               = ls_return-message_v4
      IMPORTING
        message_text_output = ls_return-message.

    APPEND ls_return TO ct_return.
  ENDLOOP.

ENDFORM.
