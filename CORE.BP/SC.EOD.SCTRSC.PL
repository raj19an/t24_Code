* Version 7 16/05/01  GLOBUS Release No. G12.0.00 29/06/01
*-----------------------------------------------------------------------------
* <Rating>-133</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE SC.EOD.SCTRSC.PL(K.SEC.ACC,TRANSACTION.ID)
*-----------------------------------------------------------------------------
* This subroutine was written as part of PIF GB9200646 to update the
* SC.SEC.ACC.PL (Portfolio Profit and Loss file) from SECURITY BUY and
* SELL transactions. It is called by SC.EOD.CALC.PL.
* pete 17/11/92.
*
* GB9700817 - 15/07/97
*             A null record may be written away.
*             Does no harm, so clear it first.
*
* 23/07/97 - GB970841
*            Date check to ensure century compliance
*
* 23/09/02 - EN_10001214
*            Conversion of error messages to error codes.
*
* 06/03/03 - GLOBUS_CI_10007054
*            The Error message set when the Record is found need not
*            be converted into Error code. It is used for internal
*            purpose only.
*
* 25/11/03 - GLOBUS_CI_10015214
*            Constraint Error in SC.EOD.TFR.CALC
*
* 10/03/04 - GLOBUS_CI_10017989
*            The files SC.SCTRSC.PL & SC.SEC.ACC.PL are locked
*            by READU but not deliberately released if not written,
*            hence leading to locking during COB.
*
* 12/05/05 - CI_10030136
*            Performance changes.
*
* 31/07/06 - GLOBUS_BG_100011793
*            performance changes, read from security.trans can be
*            derived directly from the transaction, changes to calling
*            routine to help derive the key
*
* 20/01/07 - GLOBUS_CI_10046759
*            Undefined variable
*
*--------------------------------------------------------------------
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.USER
    $INSERT I_F.SC.TRANS.TYPE
    $INSERT I_F.SC.SEC.ACC.PL
    $INSERT I_F.SECURITY.TRANS
    $INSERT I_SC.EOD.CALC.PL.COMMON     ;* BG_100011793

* GB9700817
    GOSUB READ.SECURITY.TRANS
*
    IF SECURITY.TRANS.REC THEN
        GOSUB INITIALISE.PL

        GOSUB READ.RECORDS    ;* BG_100011793
*
        TRADE.CCY = SECURITY.TRANS.REC<SC.SCT.TRADE.CURRENCY>
        REF.CCY = SECURITY.TRANS.REC<SC.SCT.REF.CURRENCY>
*
        GOSUB CRED.OR.DEB
*
        IF SECURITY.TRANS.REC<SC.SCT.REVERSAL.DATE> THEN
            GOSUB UPDATE.REVERSAL
        END ELSE
            GOSUB UPDATE.RECORD
        END
        CALL F.WRITE(FN.SC.SEC.ACC.PL,K.SEC.ACC,R.SC.SEC.ACC.PL)      ;* BG_100011793
        IF NOT(LOCKS.RELEASED) THEN     ;* BG_100011793 s
            GOSUB RELEASE.RECORDS
        END         ;* BG_100011793 e
    END
*
    RETURN

*-----------------------------------------------------------------------------
INITIALISE.PL:

    JUL.TRADE.DATE = TRANSACTION.ID[7,5]
* GB9700841
    CALL EB.CHECK.DATE(JUL.TRADE.DATE)

    TRADE.DATE = ''
    CALL JULDATE(TRADE.DATE,JUL.TRADE.DATE)
    TRADE.YEAR = TRADE.DATE[3,2]
    TRADE.MONTH = TRADE.DATE[5,2]
    IF TRADE.YEAR = CURR.YEAR AND TRADE.MONTH = CURR.MONTH THEN
        TRADE.YEAR = ''
        TRADE.MONTH = ''
    END
*
    IF TRADE.MONTH NE '' THEN ;* BG_100011793 s
        GOSUB OPEN.TRADE.MONTH.FILES    ;* Open the month suffixed files
    END   ;* BG_100011793 e
*
    LOCKS.RELEASED = @FALSE   ;* BG_100011793

    RETURN

*-----------------------------------------------------------------------------
CRED.OR.DEB:

    TRANS.TYPE.KEY = ''
    CREDIT = @FALSE
    DEBIT = @FALSE
    TRANS.CODE = SECURITY.TRANS.REC<SC.SCT.TRANS.TYPE>
    CALL CACHE.READ('F.SC.TRA.CODE',TRANS.CODE,R.SC.TRA.CODE,YERR)    ;* BG_100011793
    TRANS.TYPE.KEY = R.SC.TRA.CODE<1>   ;* concat file, no layout  ; * BG_100011793
    IF TRANS.TYPE.KEY THEN
        SC.TRANS.TYPE.REC = ''
        CALL CACHE.READ('F.SC.TRANS.TYPE',TRANS.TYPE.KEY,SC.TRANS.TYPE.REC,ETEXT)
        IF SC.TRANS.TYPE.REC<SC.TRN.SECURITY.CR.CODE> = TRANS.CODE THEN
            CREDIT = @TRUE
        END
        IF SC.TRANS.TYPE.REC<SC.TRN.SECURITY.DR.CODE> = TRANS.CODE THEN
            DEBIT = @TRUE
        END
    END
*
    RETURN

*-----------------------------------------------------------------------------
UPDATE.REVERSAL:

    LOCATE TRANSACTION.ID IN R.SC.SCTRSC.PL<1,1> SETTING POSN THEN
        IF SECURITY.TRANS.REC<SC.SCT.INTEREST.AMT> THEN
            TRADE.AMT = SECURITY.TRANS.REC<SC.SCT.INTEREST.AMT>
            IF REF.CCY = TRADE.CCY THEN
                REF.AMT = TRADE.AMT
            END ELSE
                GOSUB CONVERT.AMTS
            END
            IF CREDIT = @TRUE THEN
                R.SC.SEC.ACC.PL<SC.APL.REAL.PL.INC> = R.SC.SEC.ACC.PL<SC.APL.REAL.PL.INC> - REF.AMT
            END
            IF DEBIT = @TRUE THEN
                R.SC.SEC.ACC.PL<SC.APL.REAL.PL.INC> = R.SC.SEC.ACC.PL<SC.APL.REAL.PL.INC> + REF.AMT
            END
        END
*
        TOT.COMMISSION = 0
        TOT.COMMISSION += SECURITY.TRANS.REC<SC.SCT.BROKER.COMMS>
        TOT.COMMISSION += SECURITY.TRANS.REC<SC.SCT.STOCK.EXCHNGE.FEES>
        TOT.COMMISSION += SECURITY.TRANS.REC<SC.SCT.OTHER.FOREIGN.FEES>
        TOT.COMMISSION += SECURITY.TRANS.REC<SC.SCT.COMMISSION>
        TOT.COMMISSION += SECURITY.TRANS.REC<SC.SCT.STAMP.TAX>
        TOT.COMMISSION += SECURITY.TRANS.REC<SC.SCT.EBV.FEES>
        TOT.COMMISSION += SECURITY.TRANS.REC<SC.SCT.FEES.MISC>
        TRADE.AMT = TOT.COMMISSION
        IF REF.CCY = TRADE.CCY THEN
            REF.AMT = TRADE.AMT
        END ELSE
            GOSUB CONVERT.AMTS
        END
        R.SC.SEC.ACC.PL<SC.APL.REAL.PL.COMM> = R.SC.SEC.ACC.PL<SC.APL.REAL.PL.COMM> + REF.AMT
*
        IF CREDIT = @TRUE THEN
            R.SC.SEC.ACC.PL<SC.APL.REAL.PL.MKT> = R.SC.SEC.ACC.PL<SC.APL.REAL.PL.MKT> - SECURITY.TRANS.REC<SC.SCT.RLZ.MRK.GAINS.PORT>
            R.SC.SEC.ACC.PL<SC.APL.REAL.PL.CHG> = R.SC.SEC.ACC.PL<SC.APL.REAL.PL.CHG> - SECURITY.TRANS.REC<SC.SCT.RLZ.CCY.GAINS.PORT>
        END
*
        DEL R.SC.SCTRSC.PL<1,POSN>
        GOSUB WRITE.RECORDS   ;* BG_100011793
    END
*
    RETURN

*-----------------------------------------------------------------------------
UPDATE.RECORD:

    LOCATE TRANSACTION.ID IN R.SC.SCTRSC.PL<1,1> SETTING POSN ELSE
        IF SECURITY.TRANS.REC<SC.SCT.INTEREST.AMT> THEN
            TRADE.AMT = SECURITY.TRANS.REC<SC.SCT.INTEREST.AMT>
            IF REF.CCY = TRADE.CCY THEN
                REF.AMT = TRADE.AMT
            END ELSE
                GOSUB CONVERT.AMTS
            END
            IF CREDIT = @TRUE THEN
                R.SC.SEC.ACC.PL<SC.APL.REAL.PL.INC> = R.SC.SEC.ACC.PL<SC.APL.REAL.PL.INC> + REF.AMT
            END
            IF DEBIT = @TRUE THEN
                R.SC.SEC.ACC.PL<SC.APL.REAL.PL.INC> = R.SC.SEC.ACC.PL<SC.APL.REAL.PL.INC> - REF.AMT
            END
        END
*
        TOT.COMMISSION = 0
        TOT.COMMISSION += SECURITY.TRANS.REC<SC.SCT.BROKER.COMMS>
        TOT.COMMISSION += SECURITY.TRANS.REC<SC.SCT.STOCK.EXCHNGE.FEES>
        TOT.COMMISSION += SECURITY.TRANS.REC<SC.SCT.OTHER.FOREIGN.FEES>
        TOT.COMMISSION += SECURITY.TRANS.REC<SC.SCT.COMMISSION>
        TOT.COMMISSION += SECURITY.TRANS.REC<SC.SCT.STAMP.TAX>
        TOT.COMMISSION += SECURITY.TRANS.REC<SC.SCT.EBV.FEES>
        TOT.COMMISSION += SECURITY.TRANS.REC<SC.SCT.FEES.MISC>
        TRADE.AMT =TOT.COMMISSION
        IF REF.CCY = TRADE.CCY THEN
            REF.AMT = TRADE.AMT
        END ELSE
            GOSUB CONVERT.AMTS
        END
        R.SC.SEC.ACC.PL<SC.APL.REAL.PL.COMM> = R.SC.SEC.ACC.PL<SC.APL.REAL.PL.COMM> - REF.AMT
*
        IF CREDIT = @TRUE THEN
            R.SC.SEC.ACC.PL<SC.APL.REAL.PL.MKT> = R.SC.SEC.ACC.PL<SC.APL.REAL.PL.MKT> + SECURITY.TRANS.REC<SC.SCT.RLZ.MRK.GAINS.PORT>
            R.SC.SEC.ACC.PL<SC.APL.REAL.PL.CHG> = R.SC.SEC.ACC.PL<SC.APL.REAL.PL.CHG> + SECURITY.TRANS.REC<SC.SCT.RLZ.CCY.GAINS.PORT>
        END
*
        R.SC.SCTRSC.PL<1,-1> = TRANSACTION.ID
        GOSUB WRITE.RECORDS   ;* BG_100011793
    END

    RETURN

*-----------------------------------------------------------------------------
READ.SECURITY.TRANS:

    CNT = K.SEC.ACC<2>        ;* BG_100011793 s
    IF CNT = '' THEN
        CNT = 1
    END
    K.SEC.ACC = K.SEC.ACC<1>  ;* BG_100011793 w

    SEC.TRANS.KEY = TRANSACTION.ID:'.':CNT
    CALL F.READ('F.SECURITY.TRANS',SEC.TRANS.KEY,SECURITY.TRANS.REC,F.SECURITY.TRANS,YERR)
    IF YERR NE '' THEN
        SECURITY.TRANS.REC = ''
    END

    RETURN

*-----------------------------------------------------------------------------
READ.RECORDS:
* read the records to be updated
* BG_100011793 new subroutine

    R.SC.SEC.ACC.PL = ''
    R.SC.SCTRSC.PL = ''
    IF TRADE.MONTH = '' THEN
        CALL F.READU(FN.SC.SEC.ACC.PL,K.SEC.ACC,R.SC.SEC.ACC.PL,F.SC.SEC.ACC.PL,YERR,"")
        CALL F.READU(FN.SC.SCTRSC.PL,K.SEC.ACC,R.SC.SCTRSC.PL,F.SC.SCTRSC.PL,YERR,"")
    END ELSE
        CALL F.READU(FN.SC.SEC.ACC.PL.MM,K.SEC.ACC,R.SC.SEC.ACC.PL,F.SC.SEC.ACC.PL.MM,YERR,"")
        CALL F.READU(FN.SC.SCTRSC.PL.MM,K.SEC.ACC,R.SC.SCTRSC.PL,F.SC.SCTRSC.PL.MM,YERR,"")
    END

    RETURN

*-----------------------------------------------------------------------------
WRITE.RECORDS:
* write the updated records away,
* BG_100011793 new subroutine,

    IF TRADE.MONTH = '' THEN
        CALL F.WRITE(FN.SC.SCTRSC.PL,K.SEC.ACC,R.SC.SCTRSC.PL)
        CALL F.WRITE(FN.SC.SEC.ACC.PL,K.SEC.ACC,R.SC.SEC.ACC.PL)
    END ELSE
        CALL F.WRITE(FN.SC.SCTRSC.PL.MM,K.SEC.ACC,R.SC.SCTRSC.PL) 
        CALL F.WRITE(FN.SC.SEC.ACC.PL.MM,K.SEC.ACC,R.SC.SEC.ACC.PL)
    END
    LOCKS.RELEASED = @TRUE

    RETURN

*-----------------------------------------------------------------------------
RELEASE.RECORDS:
* release records that have not been updated
* BG_100011793 new subroutine

    IF TRADE.MONTH = '' THEN
        CALL F.RELEASE(FN.SC.SEC.ACC.PL,K.SEC.ACC,F.SC.SEC.ACC.PL)
        CALL F.RELEASE(FN.SC.SCTRSC.PL,K.SEC.ACC,F.SC.SCTRSC.PL)
    END ELSE
        CALL F.RELEASE(FN.SC.SEC.ACC.PL.MM,K.SEC.ACC,F.SC.SEC.ACC.PL.MM)
        CALL F.RELEASE(FN.SC.SCTRSC.PL.MM,K.SEC.ACC,F.SC.SCTRSC.PL.MM)
    END

    RETURN

*-----------------------------------------------------------------------------
CONVERT.AMTS:

    E = '' ; ETEXT = '' ; RET.CODE = ''
    REF.AMT = ''
    XCHANGE = ''
    Y3 = '' ; Y5 = '' ; Y6 = ''
    CALL EXCHRATE('1',TRADE.CCY,TRADE.AMT,REF.CCY,REF.AMT,Y3,XCHANGE,Y5,Y6,RET.CODE)
    IF ETEXT > '' OR RET.CODE<1> THEN
        MESS = ETEXT
        FNAME = 'EXCHRATE'
        FKEY = REF.CCY
        GOSUB LOG.EXCEPTIONS
    END
*
    RETURN

*-----------------------------------------------------------------------------
LOG.EXCEPTIONS:

    TYPE = 'S'
    APP = 'SC'
    ROUTINE = ''
    MODULE = 'SC.EOD.SCTRSC.PL'
    CODE = '920'
    VALUE = ''
    CURR.NO = '1'
    DEPT = R.USER<EB.USE.DEPARTMENT.CODE>
    CALL EXCEPTION.LOG(TYPE,APP,ROUTINE,MODULE,CODE,VALUE,FNAME,FKEY,CURR.NO,MESS,DEPT)
*
    RETURN

*-----------------------------------------------------------------------------
*** <region name= OPEN.TRADE.MONTH.FILES>
OPEN.TRADE.MONTH.FILES:
*** <desc>Open the month suffixed files</desc>
* we only want to open files once so we use the common
* variables to store what we've opened to save repetitive
* opens. The non-suffixed files are already opened to
* common variables
* BG_100011793 new subroutine

    IF TRADE.MONTH.FILES.LIST<TRADE.MONTH> = '' THEN
* files not opened so open and store
        FN.SC.SEC.ACC.PL.MM = "F.SC.SEC.ACC.PL":TRADE.MONTH
        F.SC.SEC.ACC.PL.MM = ''
        CALL OPF(FN.SC.SEC.ACC.PL.MM,F.SC.SEC.ACC.PL.MM)
        TRADE.MONTH.FILES.LIST<TRADE.MONTH,1> = FN.SC.SEC.ACC.PL.MM
        SC.SEC.ACC.PL.TRADE.MONTH.FILES(TRADE.MONTH) = F.SC.SEC.ACC.PL.MM

        FN.SC.SCTRSC.PL.MM = "F.SC.SCTRSC.PL":TRADE.MONTH
        F.SC.SCTRSC.PL.MM = ''
        CALL OPF(FN.SC.SCTRSC.PL.MM,F.SC.SCTRSC.PL.MM)
        TRADE.MONTH.FILES.LIST<TRADE.MONTH,2> = FN.SC.SCTRSC.PL.MM
        SC.SCTRSC.PL.TRADE.MONTH.FILES(TRADE.MONTH) = F.SC.SCTRSC.PL.MM
    END ELSE
* files opened so retrieve from store
        FN.SC.SEC.ACC.PL.MM = TRADE.MONTH.FILES.LIST<TRADE.MONTH,1>
        F.SC.SEC.ACC.PL.MM = SC.SEC.ACC.PL.TRADE.MONTH.FILES(TRADE.MONTH)
        FN.SC.SCTRSC.PL.MM = TRADE.MONTH.FILES.LIST<TRADE.MONTH,2>
        F.SC.SCTRSC.PL.MM = SC.SCTRSC.PL.TRADE.MONTH.FILES(TRADE.MONTH)
    END

    RETURN
*** </region>
END
