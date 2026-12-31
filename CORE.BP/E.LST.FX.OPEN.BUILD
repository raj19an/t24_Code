*-----------------------------------------------------------------------------
* <Rating>-44</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE E.LST.FX.OPEN.BUILD(ENQUIRY.DATA)

* Build routine attached in enquiry LST.FX.OPEN.
* The routine will do the following:
*   Clear the  contents of file FX.LST.OPEN
*   Select FOREX with PAY.ACC.POSTED EQ '' AND REC.ACC.POSTED EQ ''
*    call DAS.FOREX to achieve the above selection.
*   The contents from FOREX are written to FX.LST.OPEN in the related fields for all
*   selected contracts.

* Modifications:
* -------------
* 07/06/07 - EN_10003396
*            I-Descriptor Cleanup
********************************************************************

    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_ENQUIRY.COMMON
    $INSERT I_F.FOREX
    $INSERT I_DAS.COMMON
    $INSERT I_DAS.FOREX
    $INSERT I_F.ENQUIRY
    $INSERT I_F.FX.LST.OPEN

    GOSUB INITIALISATION
    GOSUB CLEAR.FX.LST.OPEN


MAIN.PROCESS:

*select forex deals with Pay.Acct.posted,Rec.Acct.posted condition
    FX.ID.LIST = dasForexWithPayAccPostedRecAccPostedCondition
    CALL DAS('FOREX',FX.ID.LIST,THE.ARGS,TABLE.SUFFIX)

* Contents are written to FX.SF.SWAP
    ID.FX = ''
    LOOP
        REMOVE ID.FX FROM FX.ID.LIST SETTING FX.POS.NEW
    WHILE ID.FX:FX.POS.NEW
        GOSUB GET.FOREX.DETAILS
        R.FX.LST.OPEN<FX.LST.VALUE.DATE.BUY> = R.FOREX<FX.VALUE.DATE.BUY>
        R.FX.LST.OPEN<FX.LST.VALUE.DATE.SELL> = R.FOREX<FX.VALUE.DATE.SELL>
        IF R.FOREX<FX.VALUE.DATE.SELL> < R.FOREX<FX.VALUE.DATE.BUY> THEN
           EARLY.DATE = R.FOREX<FX.VALUE.DATE.SELL>
        END ELSE
           EARLY.DATE = R.FOREX<FX.VALUE.DATE.BUY>
        END
        R.FX.LST.OPEN<FX.LST.EARLY.DATE> = EARLY.DATE
        R.FX.LST.OPEN<FX.LST.CURRENCY.BOUGHT> = R.FOREX<FX.CURRENCY.BOUGHT>
        R.FX.LST.OPEN<FX.LST.AMOUNT.BOUGHT> = R.FOREX<FX.AMOUNT.BOUGHT>
        R.FX.LST.OPEN<FX.LST.AMOUNT.SOLD> = R.FOREX<FX.AMOUNT.SOLD>
        R.FX.LST.OPEN<FX.LST.CURRENCY.SOLD> = R.FOREX<FX.CURRENCY.SOLD>
        R.FX.LST.OPEN<FX.LST.SPOT.RATE> = R.FOREX<FX.SPOT.RATE>
        R.FX.LST.OPEN<FX.LST.FORWARD.RATE> = R.FOREX<FX.FORWARD.RATE>
        R.FX.LST.OPEN<FX.LST.COUNTERPARTY> = R.FOREX<FX.COUNTERPARTY>

        CALL F.WRITE(FN.FX.LST.OPEN,ID.FX,R.FX.LST.OPEN)
        CALL JOURNAL.UPDATE('FX.LST.OPEN:':ID.FX)
    REPEAT
    RETURN
*-----------------------------------------------------------------------------
GET.FOREX.DETAILS:

    READ R.FOREX FROM F.FOREX,ID.FX ELSE
        R.FOREX = ''
    END
    RETURN
*--------------------------------------------------------------------------------
INITIALISATION:

    FN.FOREX = 'F.FOREX'
    F.FOREX = ""
    CALL OPF(FN.FOREX,F.FOREX)

    FN.FX.LST.OPEN = "F.FX.LST.OPEN"
    F.FX.LST.OPEN = ''
    CALL OPF(FN.FX.LST.OPEN,F.FX.LST.OPEN)

    THE.ARGS = ''
    TABLE.SUFFIX = ''
    ID.FX = ''
    R.FX.LST.OPEN = ''
    R.FOREX = ''

    RETURN
*------------------------------------------------------------------------------
CLEAR.FX.LST.OPEN:

    FX.LST.OPEN.LIST = dasAllIds
    CALL DAS('FX.LST.OPEN',FX.LST.OPEN.LIST,THE.ARGS,TABLE.SUFFIX)

    FX.LST.OPEN.ID = ''
    FX.LST.OPEN.POS = ''
    LOOP
        REMOVE FX.LST.OPEN.ID FROM FX.LST.OPEN.LIST SETTING FX.LST.OPEN.POS
    WHILE FX.LST.OPEN.ID:FX.LST.OPEN.POS
        CALL F.DELETE(FN.FX.LST.OPEN,FX.LST.OPEN.ID)
    REPEAT

    RETURN
*----------------------------------------------------------------------------
END
