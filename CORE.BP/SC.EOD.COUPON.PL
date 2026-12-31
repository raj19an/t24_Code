* Version 5 22/01/01  GLOBUS Release No. G11.2.00 28/03/01
*-----------------------------------------------------------------------------
* <Rating>-88</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE SC.EOD.COUPON.PL(K.SEC.ACC,TRANSACTION.ID,RECORD.TYPE)
*-----------------------------------------------------------------------------
* This subroutine was written as part of PIF GB9200646 to update the
* SC.SEC.ACC.PL (Portfolio Profit and Loss file) from COUPON and
* DIVIDEND transactions. It is called by SC.EOD.CALC.PL.
* pete 17/11/92.
*
*-----------------------------------------------------------------------------
* Modification history:
*
* 01/08/06 - GLOBUS_BG_100011793
*            Performance changes, file opens in load.
*
* 09/06/05 - BG_100024019
*            Variable unintialised 'R.SC.COUPON.PL.MM'
*
* 06/01/10 - 11137 - dgearing@temenos.com
*            PACS - PB - HD1000341 - COB Routine gives warning message
*            Remove BG_100024019, it's wrong.
*            Replace write of r.sc.coupon.pl.mm with r.sc.coupon.pl
*--------------------------------------------------------------------
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.USER
    $INSERT I_F.DATES
    $INSERT I_F.DIV.COUP.CUS
    $INSERT I_F.STOCK.DIV.CUS
    $INSERT I_F.SC.SEC.ACC.PL
    $INSERT I_SC.EOD.CALC.PL.COMMON     ;* BG_100011793
*
    GOSUB INITIALISE.PL
*
    GOSUB READ.RECORDS        ;* BG_100011793
*
    BEGIN CASE
    CASE RECORD.TYPE = "COUPSC"
        GOSUB DIV.COUP.CUS.UPDATE

    CASE RECORD.TYPE = "STKDSC"
        GOSUB STOCK.DIV.CUS.UPDATE

    END CASE
*
    CALL F.WRITE(FN.SC.SEC.ACC.PL,K.SEC.ACC,R.SC.SEC.ACC.PL)          ;* BG_100011793
*
    RETURN

*----------------------------------------------------------------------------
INITIALISE.PL:

    TRADE.DATE = FIELD(TRANSACTION.ID,'.',4)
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
    RETURN

*-----------------------------------------------------------------------------
DIV.COUP.CUS.UPDATE:

    ETEXT = ''
    CALL F.READ(FN.DIV.COUP.CUS,TRANSACTION.ID,R.DIV.COUP.CUS,F.DIV.COUP.CUS,ETEXT)       ;* BG_100011793
    IF ETEXT ELSE
        LOCATE R.DIV.COUP.CUS<SC.DPC.REFERENCE.NO> IN R.SC.COUPON.PL<1,1> SETTING POSN ELSE
*
            REF.CCY = R.DIV.COUP.CUS<SC.DPC.REFERENCE.CUR>
            TRADE.CCY = R.DIV.COUP.CUS<SC.DPC.DIV.CUR>
*
            TOT.COMMISSION = 0
            TOT.COMMISSION += R.DIV.COUP.CUS<SC.DPC.FOREIGN.CHGES.AMT>
            TOT.COMMISSION += R.DIV.COUP.CUS<SC.DPC.SOURCE.TAX.AMT>
            TOT.COMMISSION += R.DIV.COUP.CUS<SC.DPC.LOCAL.TAX.AMT>
            TOT.COMMISSION += R.DIV.COUP.CUS<SC.DPC.RECOVERABLE.TAX>
            TOT.COMMISSION += R.DIV.COUP.CUS<SC.DPC.COMMISSION.AMT>
            TRADE.AMT = TOT.COMMISSION
            IF REF.CCY = TRADE.CCY THEN
                REF.AMT = TRADE.AMT
            END ELSE
                GOSUB CONVERT.AMTS
            END
            R.SC.SEC.ACC.PL<SC.APL.REAL.PL.COMM> = R.SC.SEC.ACC.PL<SC.APL.REAL.PL.COMM> - REF.AMT
*
            TRADE.AMT = R.DIV.COUP.CUS<SC.DPC.AMT.DIV.CUR>
            IF REF.CCY = TRADE.CCY THEN
                REF.AMT = TRADE.AMT
            END ELSE
                GOSUB CONVERT.AMTS
            END
            R.SC.SEC.ACC.PL<SC.APL.REAL.PL.INC> = R.SC.SEC.ACC.PL<SC.APL.REAL.PL.INC> + REF.AMT
*
            R.SC.COUPON.PL<1,-1> = R.DIV.COUP.CUS<SC.DPC.REFERENCE.NO>
            * write the record back to the file from which it was read
            IF TRADE.MONTH = '' THEN    ;* BG_100011793 s
                CALL F.WRITE(FN.SC.COUPON.PL,K.SEC.ACC,R.SC.COUPON.PL)
            END ELSE
                CALL F.WRITE(FN.SC.COUPON.PL.MM,K.SEC.ACC,R.SC.COUPON.PL)
            END     ;* BG_100011793 e
        END
    END
*
    RETURN
*
*-----------------------------------------------------------------------------
STOCK.DIV.CUS.UPDATE:

    ETEXT = ''
    CALL F.READ(FN.STOCK.DIV.CUS,TRANSACTION.ID,R.STOCK.DIV.CUS,F.STOCK.DIV.CUS,ETEXT)    ;* BG_100011793
    IF ETEXT ELSE
        LOCATE R.STOCK.DIV.CUS<SC.SDD.REFERENCE.NO> IN R.SC.COUPON.PL<1,1> SETTING POSN ELSE
*
            REF.CCY = R.STOCK.DIV.CUS<SC.SDD.REFERENCE.CURRENCY>
            TRADE.CCY = R.STOCK.DIV.CUS<SC.SDD.PRICE.CURRENCY>
*
            TOT.COMMISSION = 0
            TOT.COMMISSION += R.STOCK.DIV.CUS<SC.SDD.STAMP.TAX>
            TOT.COMMISSION += R.STOCK.DIV.CUS<SC.SDD.EBV.FEES>
            TOT.COMMISSION += R.STOCK.DIV.CUS<SC.SDD.FOREIGN.CHGES.AMT>
            TOT.COMMISSION += R.STOCK.DIV.CUS<SC.SDD.COMMISSION.AMOUNT>
            TRADE.AMT = TOT.COMMISSION
            IF REF.CCY = TRADE.CCY THEN
                REF.AMT = TRADE.AMT
            END ELSE
                GOSUB CONVERT.AMTS
            END
            R.SC.SEC.ACC.PL<SC.APL.REAL.PL.COMM> = R.SC.SEC.ACC.PL<SC.APL.REAL.PL.COMM> - REF.AMT
*
            R.SC.COUPON.PL<1,-1> = R.STOCK.DIV.CUS<SC.SDD.REFERENCE.NO>
            * write the record back to the file from which it was read
            IF TRADE.MONTH = '' THEN    ;* BG_100011793 s
                CALL F.WRITE(FN.SC.COUPON.PL,K.SEC.ACC,R.SC.COUPON.PL)
            END ELSE
                CALL F.WRITE(FN.SC.COUPON.PL.MM,K.SEC.ACC,R.SC.COUPON.PL)
            END     ;* BG_100011793 e
        END
    END
*
    RETURN
*
*-----------------------------------------------------------------------------
READ.RECORDS:
* read the records to be updated,
* BG_100011793 new subroutine

    R.SC.SEC.ACC.PL = ''
    R.SC.COUPON.PL = ''
    * the same records (variables) are read from the different files
    * so the updates are simpler, then the write is back to the
    * original files.
    IF TRADE.MONTH = '' THEN
        CALL F.READ(FN.SC.SEC.ACC.PL,K.SEC.ACC,R.SC.SEC.ACC.PL,F.SC.SEC.ACC.PL,YERR)
        CALL F.READ(FN.SC.COUPON.PL,K.SEC.ACC,R.SC.COUPON.PL,F.SC.COUPON.PL,YERR)
    END ELSE
        CALL F.READ(FN.SC.SEC.ACC.PL.MM,K.SEC.ACC,R.SC.SEC.ACC.PL,F.SC.SEC.ACC.PL.MM,YERR)
        CALL F.READ(FN.SC.COUPON.PL.MM,K.SEC.ACC,R.SC.COUPON.PL,F.SC.COUPON.PL.MM,YERR)
    END

    RETURN

*-----------------------------------------------------------------------------
CONVERT.AMTS:

    E = '';ETEXT = ''; RET.CODE = ''
    REF.AMT = ''
    XCHANGE = ''
    Y3 = ''; Y5 = ''; Y6 = ''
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

        FN.SC.COUPON.PL.MM = "F.SC.COUPON.PL":TRADE.MONTH
        F.SC.COUPON.PL.MM = ''
        CALL OPF(FN.SC.COUPON.PL.MM,F.SC.COUPON.PL.MM)
        TRADE.MONTH.FILES.LIST<TRADE.MONTH,2> = FN.SC.COUPON.PL.MM
        SC.COUPON.PL.TRADE.MONTH.FILES(TRADE.MONTH) = F.SC.COUPON.PL.MM
    END ELSE
* files opened so retrieve from store
        FN.SC.SEC.ACC.PL.MM = TRADE.MONTH.FILES.LIST<TRADE.MONTH,1>
        F.SC.SEC.ACC.PL.MM = SC.SEC.ACC.PL.TRADE.MONTH.FILES(TRADE.MONTH)
        FN.SC.COUPON.PL.MM = TRADE.MONTH.FILES.LIST<TRADE.MONTH,2>
        F.SC.COUPON.PL.MM = SC.COUPON.PL.TRADE.MONTH.FILES(TRADE.MONTH)
    END

    RETURN
*** </region>
*-----------------------------------------------------------------------------
LOG.EXCEPTIONS:

    TYPE = 'S'
    APP = 'SC'
    ROUTINE = ''
    MODULE = 'SC.EOD.COUPON.PL'
    CODE = '920'
    VALUE = ''
    CURR.NO = '1'
    DEPT = R.USER<EB.USE.DEPARTMENT.CODE>
    CALL EXCEPTION.LOG(TYPE,APP,ROUTINE,MODULE,CODE,VALUE,FNAME,FKEY,CURR.NO,MESS,DEPT)
*
    RETURN

END
