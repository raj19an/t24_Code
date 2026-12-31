* Version 3 28/09/00  GLOBUS Release No. G11.0.00 29/06/00
    SUBROUTINE PM.SETUP.PARAM.SC
*-----------------------------------------------------------------------------
* <Rating>-2</Rating>
*-----------------------------------------------------------------------------
*    This routine opens all the Position Management files and loads the
*    PM.PARAMETER record into PM.COMMON.SC
*    In addition, it also opens the DEALER.DESK file
*------------------------------------------------------------------------
*
* 19/09/02 - EN_10001174
*            Conversion of error messages to error codes.
* 22/09/04 - CI_10023388
*            make sure the SC common is loaded
*
* 03/07/06 - GLOBUS_BG_100011580
*            Use cache.read for performance.
*
* 18/12/09 - BG_100026275
*            T24 Session number used instead of port number
*
*-----------------------------------------------------------------------------
    $INSERT I_COMMON
    $INSERT I_PM.COMMON.SC
    $INSERT I_EQUATE
    $INSERT I_F.DATES
    $INSERT I_F.SC.TRANS.TYPE

    IF SC.TXN.DRCR NE '' AND SC.TXN.DRCR NE 0 THEN
        RETURN      ;* already loaded
    END

    CALL OPF ('F.PM.TRAN.ACTIVITY',F.PM.TRAN.ACTIVITY)
    CALL OPF ('F.PM.DLY.POSN.CLASS',F.PM.DLY.POSN.CLASS)
    CALL OPF ('F.PM.POSN.REFERENCE',F.PM.POSN.REFERENCE.DLY)
    CALL OPF ('F.DEALER.DESK',F.DEALER.DESK)
    IF APPLICATION = 'MM.MONEY.MARKET' OR APPLICATION = 'MM.PAYMENT.ENTRY' OR APPLICATION = 'MM.RECEIPT.ENTRY' THEN
        CALL OPF ('F.LMM.ACCOUNT.BALANCES',F.LMM.ACCOUNT.BALANCES)
    END

    F.PM.SC.PARAM.INV = ''
    CALL OPF('F.PM.SC.PARAM.INV', F.PM.SC.PARAM.INV)
    F.SC.TRANS.TYPE = ''
    CALL OPF ('F.SC.TRANS.TYPE',F.SC.TRANS.TYPE)
    RETURN.CODE = ""
    CALL CACHE.READ("F.PM.PARAMETER", "SYSTEM", PM.PARAM.REC, RETURN.CODE)      ;* BG_100011580
    IF RETURN.CODE THEN
        ETEXT ='PM.RTN.PM.OPF.MISS.PM.PARAMETER.REC'
        RETURN
    END

    PM.TODAY = TODAY
    PM.NEXT.WKG.DAY = R.DATES(EB.DAT.NEXT.WORKING.DAY)
    IF RUNNING.UNDER.BATCH THEN
        PM.DATE.SFX = 8
    END ELSE
        PM.DATE.SFX = ABS(C$T24.SESSION.NO)       ;*T24 Session number used instead of port number
    END

    SC.TRANS.REC = ''
    RETURN.CODE = ''
    SC.TXN.DRCR = ''
    II = 0
    SELECT F.SC.TRANS.TYPE
    LOOP
        READNEXT SID ELSE
            SID = ''
        END
    WHILE SID
        CALL CACHE.READ("F.SC.TRANS.TYPE", SID, SC.TRANS.REC, RETURN.CODE)      ;* BG_100011580
        IF RETURN.CODE THEN
            ETEXT ='PM.RTN.MISS.SC.TRANS.TYPE':FM:SID
            CLEARSELECT
            RETURN
        END
        SC.TXN.DRCR<1,II+1> = SC.TRANS.REC<SC.TRN.SECURITY.DR.CODE>
        SC.TXN.DRCR<2,II+1> = 'D'
        SC.TXN.DRCR<1,II+2> = SC.TRANS.REC<SC.TRN.SECURITY.CR.CODE>
        SC.TXN.DRCR<2,II+2> = 'C'
        II = II + 2
    REPEAT

**************************************************************
    RETURN
END
