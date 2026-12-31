*-----------------------------------------------------------------------------
* <Rating>-25</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE FRA.SOD.CONVERT.SPEC(FRA.CON.ID)
*---------------------
* MODIFICATIONS:
*---------------------
*
* 19/08/10 - Defect 74411 / Task 78485
*            Service to raise RE.CONSOL.SPEC.ENTRY from FRA.CONSOL.ENTRY file
*
* 14/09/10 - DEFECT 74411 / Task 86497
*            AC.STE.SYSTEM.ID should be 'FR' to avoid mismatch in CONSOL KEY.
*
* 11/01/11 - Defect 124086 / Task 128494
*             Mismatch is generated, as EB.CONTRACT.BALANCES is not updated
*             with the OPEN.BALANCE corresponding to the NEW Entry.
* 
*-----------------------------------------------------------------------------
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_FRA.SOD.CONVERT.SPEC.COMMON
    $INSERT I_EOD.CONV.ECB.COMMON
    $INSERT I_F.STMT.ENTRY

* ECB Should be updated with the OPEN balance. Make a call to RE.UPDATE.FR.ECB
* which updates ECB with the amount corresponding to NEW entry.
*
    CONTR.ID = FRA.CON.ID[1,12]
    CALL RE.UPDATE.FR.ECB(CONTR.ID)
    ERR = ''
    CALL F.READ(FN.FRA.CON,FRA.CON.ID,FRA.CON.REC,F.FRA.CON,ERR)
    NO.OF.ENTRIES = DCOUNT(FRA.CON.REC,FM)
    FOR COUNTER.VAR = 1 TO NO.OF.ENTRIES
        ID.NEW = FRA.CON.ID[1,12]
        GOSUB BUILD.BASE.CRF.ENTRY
        GOSUB SETUP.CRF.ENTRY
*
        IF FRA.ENTRY THEN
            CALL EB.ACCOUNTING(SYSTEM.ID,UPD.MODE, FRA.ENTRY, '')
        END
*
    NEXT COUNTER.VAR
*
    CALL F.DELETE(FN.FRA.CON,FRA.CON.ID)          ;* Delete the file after conversion

    RETURN
*
*********************
BUILD.BASE.CRF.ENTRY:
*********************
*
    ENTRY = ''
    FRA.ENTRY = ''
    ENTRY<AC.STE.ACCOUNT.NUMBER> = ""
* Take company id from consol key in case of multi book
    REC.COM.ID = FIELD(FRA.CON.REC<COUNTER.VAR,1>,'.',17)[1,12]
    IF NOT(REC.COM.ID) THEN
        REC.COM.ID = ID.COMPANY         ;* Else store id company
    END
    ENTRY<AC.STE.COMPANY.CODE> = REC.COM.ID
    ENTRY<AC.STE.TRANSACTION.CODE> = ''
    ENTRY<AC.STE.NARRATIVE> = ""
    ENTRY<AC.STE.PL.CATEGORY> = ""
    ENTRY<AC.STE.POSITION.TYPE> = 'TR'
    ENTRY<AC.STE.CURRENCY.MARKET> = '1'
    ENTRY<AC.STE.BOOKING.DATE> = TODAY
*
    RETURN
*
****************
SETUP.CRF.ENTRY:
****************
*
    ENTRY<AC.STE.CONSOL.KEY> = FRA.CON.REC<COUNTER.VAR,1>   ;* Updating CRF with existing consol key
    ENTRY<AC.STE.CRF.CURRENCY> = FRA.CON.REC<COUNTER.VAR,2>
    ENTRY<AC.STE.CURRENCY> = FRA.CON.REC<COUNTER.VAR,2>
    IF ENTRY<AC.STE.CURRENCY> # LCCY THEN
        ENTRY<AC.STE.AMOUNT.LCY> = FRA.CON.REC<COUNTER.VAR,6>
        IF ENTRY<AC.STE.AMOUNT.LCY> = "" THEN
            ENTRY<AC.STE.AMOUNT.LCY> = FRA.CON.REC<COUNTER.VAR,7>
        END
    END
    IF FRA.CON.REC<COUNTER.VAR,4> OR FRA.CON.REC<COUNTER.VAR,6> THEN
        ENTRY<AC.STE.AMOUNT.FCY> = FRA.CON.REC<COUNTER.VAR,4>
        IF ENTRY<AC.STE.CURRENCY> = LCCY THEN
            ENTRY<AC.STE.AMOUNT.LCY> = FRA.CON.REC<COUNTER.VAR,4>
        END
    END ELSE        ;* Cr. (Liability)
        ENTRY<AC.STE.AMOUNT.FCY> = FRA.CON.REC<COUNTER.VAR,5>
        IF ENTRY<AC.STE.CURRENCY> = LCCY THEN
            ENTRY<AC.STE.AMOUNT.LCY> = FRA.CON.REC<COUNTER.VAR,5>
        END
    END
    ENTRY<AC.STE.CRF.TYPE> = FRA.CON.REC<COUNTER.VAR,3>
    ENTRY<AC.STE.OUR.REFERENCE> = FRA.CON.REC<COUNTER.VAR,17>[1,12]
    ENTRY<AC.STE.CUSTOMER.ID> = FRA.CON.REC<COUNTER.VAR,18>
    ENTRY<AC.STE.CRF.TXN.CODE> = FRA.CON.REC<COUNTER.VAR,19>
    ENTRY<AC.STE.EXCHANGE.RATE> = FRA.CON.REC<COUNTER.VAR,20>
    ENTRY<AC.STE.ACCOUNT.OFFICER> = FRA.CON.REC<COUNTER.VAR,21>
    ENTRY<AC.STE.PRODUCT.CATEGORY> = FRA.CON.REC<COUNTER.VAR,22>
    ENTRY<AC.STE.VALUE.DATE> = FRA.CON.REC<COUNTER.VAR,8>
    ENTRY<AC.STE.CRF.MAT.DATE> = FRA.CON.REC<COUNTER.VAR,9>
    ENTRY<AC.STE.SYSTEM.ID> = 'FR'
    SYSTEM.ID = 'FRC'
    UPD.MODE = 'SAO'
    FRA.ENTRY<-1> = LOWER(ENTRY)
*
    RETURN
*
END

