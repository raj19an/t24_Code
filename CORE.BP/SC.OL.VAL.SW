* Version 1 07/12/2001  GLOBUS Release No. G12.2.00 12/03/02
*-----------------------------------------------------------------------------
* <Rating>2674</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE SC.OL.VAL.SW(ID.SEC.ACC.NO)
*************************************************************************
* Modifications :
* 04/04/02 - GLOBUS_BG_100000826
*            Problem with GOTO statement and also variable
*            initialisation
*
* 01/10/02 - EN_10001344
*            MARGIN.VALUE is set to  zero if MARGIN.ALLOWED is 'NONE'
*            in SEC.ACC.MASTER.
*
* 18/03/03 - GLOBUS_CI_10007913
*            Re-write to make it faster.
*
* 14/07/03 - BG_100004794
*            Bug fix for SC.CUSTOMER.MARGIN. Added two more arguments while
*            calling SC.CALCULATE.MARGIN, to get the MARGIN.RATE if any set
*            in SC.CUSTOMER.MARGIN Application.
*
* 18/12/03 - CI_10014084
*            Changes done for broken period management fees calculation
*
* 06/01/03 - CI_10016500
*            Double valuation on fresh SWAP contracts to be removed.
*
* 19/02/04 - BG_100006269
*            G142 Transaction management and Performance Fixes
*            Removing Release line 567 which was in fix 'GB9900877'
*
* 17/02/04 - CI_10017524
*            Call to the routine SC.POS.ASSET.ZERO.POS.create
*            is with wrong value in ID
*
* 02/04/04 - CI_10018689
*            Reversal of  CI_10014084/7524
*
* 15/05/04 - GLOBUS_BG_100006641
*            Remove PRINT statements
*
* 29/07/04 - BG_100007017
*            Replacing F.READs with CACHE.READ.
*
* 05/01/05 - EN_10002382
*            SC Phase I non stop processing.
*
* 27/01/05 - BG_100007968
*            Bug fixes for non stop processing phase I.
*
* 12/05/05 - CI_10030136
*            Performance changes.
*
* 16/07/05 - CI_10032380
*            Problem with REMOVE.
*
* 04/08/05 - GLOBUS_CI_10033076
*            Accrued interest holds the interest accrual for the
*            entire period instead of showing the accruals from
*            the interest payment till current date.
*
* 30/11/05 - GLOBUS_CI_10036556
*            Do not call journal update when SC.OL.VAL.SEC gets called from
*            application SEC.TRADE and SECURITY.TRANSFER.
*
* 12/01/06 - GLOBUS_CI_10038137
*            ACCRUED.INT is incorrectly updated in SC.POS.ASSET for backdated SWAP
*
* 08/01/07 - GLOBUS_CI_10046518
*            replace internal code to get sam from SEC.ACC.CUST with a new
*            external subroutine so that it can be called from all the other
*            sc.ol.val... routines. This is so that closed portfolios can be
*            excluded from valuations.
*
* 25/01/07 - BG_100012843
*            Fatal error in SC.OL.VAL.SW preventing AM online valuation in browser
*
* 03/06/08 - CI_10055841 - dadkinson@temenos.com
*            HD0812095
*            Incorrect values on Valuation Report
*
* 11/07/08 - CI_10056662
*            Locking prob when user runs the enq SC.VAL.COST for same portfolio in 2 sessions
*
* 15/12/08 - CI_10059465 - dadkinson@temenos.com
*            Subroutine call failure when valuation routines run via service
*
* 21/01/09 - GLOBUS_CI_10060166
*            Routine compiled due to the changes in Common.
*
* 07/06/10 - TASK 51774
*            Routine compiled due to the changes in Common.
*
* 09/09/10 - Task 76273
*            Change the reads to Customer to use the Customer
*            Service api calls
*
* 01/07/10 - TASK 18655
*            Online Portfolio Valuation and Buying Power
*
* 21/09/10 -  Defect 18083 / Task 33157
*             Linear method of NPV revaluation.
*
* 26/11/10 - DEFECT 112168 TASK 112171
*            REV.FLAG varible is initialized.
*
* 21/02/11 - TASK - 158076
*            Restructing Online Valuation inorder to reduce the I/O count.
*
* 22/06/11 - Enhancement : 126121
*            Currency volatility based margins
*
*************************************************************************
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.SC.POS.ASSET
    $INSERT I_F.ASSET.TYPE
    $INSERT I_F.SEC.ACC.MASTER
    $INSERT I_F.COMPANY
    $INSERT I_F.CATEGORY
    $INSERT I_F.CURRENCY
    $INSERT I_F.USER
    $INSERT I_F.SUB.ASSET.TYPE
    $INSERT I_F.DATES
    $INSERT I_F.ASSET.BY.CATEG
    $INSERT I_F.SWAP
    $INSERT I_F.SWAP.PARAMETER
    $INSERT I_F.SWAP.REVAL.PARAMETER
    $INSERT I_F.SWAP.BALANCES
    $INSERT I_F.BASIC.INTEREST
    $INSERT I_ENQUIRY.COMMON
    $INSERT I_SC.OL.VAL.SEC.COMMON      ;* CI_10007913
    $INSERT I_F.EB.ACCRUAL.DATA         ;* CI_10033076
    $INSERT I_CustomerService_Language
    $INSERT I_BATCH.FILES

    GOSUB INITIALISE.OPEN
*
* GLOBUS_BG_100000826
    IF SEC.ACC.NO = '' THEN   ;* EOD PROCESS
        SEC.ACC.LIST = SEC.ACC.MASTER.ALL.LIST    ;* CI_10007913
        MAT ASSET.MAT = ''
        LOOP
            REMOVE SEC.ACC.NO FROM SEC.ACC.LIST SETTING MORE
        WHILE SEC.ACC.NO:MORE DO
            GOSUB PROCESS.SW
        REPEAT
    END ELSE        ;* ONLINE PROCESS
        MAT ASSET.MAT = ''
        GOSUB PROCESS.SW
    END

    IF COMMIT.TXN THEN        ;* CI_10036556 S
        CALL JOURNAL.UPDATE(ID.SEC.ACC.NO)        ;* CI_10007913
    END   ;* CI_10036556 E
    LNGG = USER.LNGG

    RETURN
************************************************************************
*                       SUBROUTINES                                    *
************************************************************************
*---------------
INITIALISE.OPEN:
*---------------

* GLOBUS_BG_100000826
    SOFT.EXIT = @FALSE
    OLD.K.SC.POS.ASSET = ''
    ASSET.KEYS = ''
    MAT R.SC.POS.ASSET = ''   ;* CI_10007913
    DIM ASSET.MAT(ASSET.MAT.SIZE)       ;* CI_10007913
    SC.VAL.POSITIONS.ASSET.KEYS = ''
    RECORD.NO = 0
    REVERSE.SIGN = 1
    OLD.SECURITY.NOS = ''
    DO.TXN.DELETE = @FALSE
    REV.FLAG = ''
    DYN.R.SC.POS.ASSET = ''
    OLD.EST.VAL = '' ; OLD.MARG.VAL = '' ; OLD.SEC.CCY = '' ; OLD.INT.AMT = ''
    IF RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL' THEN
        GOSUB SPLIT.ONLINE.VAL.ID       ;*Split the incoming online valuation id in to portfolio id and transaction ids for processing
    END ELSE
        SEC.ACC.NO = ID.SEC.ACC.NO
    END
    USER.LNGG = LNGG
    DATE.TODAY = R.DATES(EB.DAT.TODAY)
    NEXT.WORKING.DAY = R.DATES(EB.DAT.PERIOD.END)
    USER.DEF.SEL.LIST = 'N'
* PARAMETERS FOR EXCEPTION.LOG ROUTINE
    ERR.TYPE = 'U'
    APP = 'SW'
    ROUTINE = 'SC.OL.VAL.SW'
    MODULE = 'PORTFOLIO VALUATIONS'
    ERR.CODE = '970'
    ERR.VALUE = ''
    CURR.NUMBER = 0
    USER.DEPT = R.USER<EB.USE.DEPARTMENT.CODE>
* CI_10036556 S
    COMMIT.TXN = 0
    IF NOT(RUNNING.UNDER.BATCH) AND ( APPLICATION EQ '' OR APPLICATION EQ 'ENQUIRY.SELECT' ) THEN
        COMMIT.TXN = 1
    END
* CI_10036556 E

    COB.IS.ON = ''
    NS.INSTALLED = 0
    ONLINE.SESSION = ''

    CALL SC.GET.SYSTEM.STATUS(ONLINE.SESSION,COB.IS.ON,NS.INSTALLED,'','','')

    R.SWAP.REVAL.PARAMETER = '' ; ER = ''
    CALL CACHE.READ('F.SWAP.REVAL.PARAMETER','SYSTEM',R.SWAP.REVAL.PARAMETER,ER)

    RETURN

*----------
PROCESS.SW:
*----------

    K.ASSET = SEC.ACC.NO:'.':SW.SUB.ASSET.TYPE.CODE:'.':SW.ASSET.TYPE.CODE
    CUST.NO = FIELD(SEC.ACC.NO,'-',1)
*
    IF (RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL') ELSE
        GOSUB DELETE.OLD.ASSET
    END
*
    R.SEC.ACC.MASTER = ''     ;* CI_10007913 s
    YERR = ''
    CALL F.READ(FN.SEC.ACC.MASTER,SEC.ACC.NO,R.SEC.ACC.MASTER,F.SEC.ACC.MASTER,YERR)
    REF.CCY = R.SEC.ACC.MASTER<SC.SAM.REFERENCE.CURRENCY>
    MARGIN.ALLOWED = R.SEC.ACC.MASTER<SC.SAM.MARGIN.ALLOWED>          ;* CI_10007913 e
*
    IF (RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL') THEN
        R.SWAP.CUSTOMER.CONCAT = OVF.DATA
    END ELSE
        GOSUB SEL.TRANSACTION.TO.PROCESS
    END
*

* BG_100012843 S

* Do not carry out any further processing if R.SWAP.CUSTOMER.CONCAT record does not exist
* for this portfolio or if the user routine does not return any ids, or if the record is
* blank.

    IF R.SWAP.CUSTOMER.CONCAT NE '' THEN
        GOSUB PROCESS.SW.DETAIL
    END

    RETURN

*-----------------------------------------------------------------------------
PROCESS.SW.DETAIL:

* BG_100012843 E

    LOOP  ;* CI_10007913 s
        REMOVE K.SWAP FROM R.SWAP.CUSTOMER.CONCAT SETTING MORE.SWAPS
        REV.FLAG = ''
        REV.FLAG = FIELD(K.SWAP,'.',2)
        TXN.ID = FIELD(K.SWAP,'.',1)
        IF RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL' AND TXN.ID AND REV.FLAG THEN
            DO.TXN.DELETE = @TRUE
            R.SC.VAL.POSITIONS = SC.POS.ASSET.KEY
            K.SWAP = TXN.ID:'A'
            GOSUB DELETE.OLD.ASSET
            GOSUB UPDATE.SAM.VAL.AMT.AND.MARG.AMT ;*To update Valuation amt and Margin Amt of the transaction to the portfolio in SEC.ACC.MASTER file
            K.SWAP = TXN.ID:'L'
            GOSUB DELETE.OLD.ASSET
            GOSUB UPDATE.SAM.VAL.AMT.AND.MARG.AMT ;*To update Valuation amt and Margin Amt of the transaction to the portfolio in SEC.ACC.MASTER file
            CONTINUE
        END
    WHILE K.SWAP:MORE.SWAPS   ;* CI_10007913 e

        IF COB.IS.ON AND NS.INSTALLED AND NOT(ONLINE.SESSION) THEN
            AFTER.COB.TXN = 0
            TXN.ID = K.SWAP
            CALL NS.CONTRACT.CHECK(TXN.ID,AFTER.COB.TXN)
            IF AFTER.COB.TXN THEN
                CONTINUE
            END
        END

        GOSUB PROCESS.OR.NOT
        IF SECURITY.CUST THEN
            SEC.ACC.NO = SW.CUST:'-':PORTFOLIO.NO
            YERR = ''
            customerKey = SW.CUST
            customerLanguage = ''
            CALL CustomerService.getLanguage(customerKey,customerLanguage)
            LNGG = customerLanguage<Language.language>
            K.SC.POS.ASSET = SEC.ACC.NO:'.':SW.SUB.ASSET.TYPE.CODE:'.':SW.ASSET.TYPE.CODE
            YSWAP.TYPE = R.SWAP<SW.SWAP.TYPE>
            YCATEGORY = R.SWAP<SW.PRODUCT.CATEGORY>
            R.CATEGORY = ''   ;* CI_10007913 s
            YERR = ''
            CALL CACHE.READ(FN.CATEGORY,YCATEGORY,R.CATEGORY,YERR)
            CAT.SH.NAME = R.CATEGORY<EB.CAT.SHORT.NAME,LNGG>
            IF CAT.SH.NAME = '' THEN
                CAT.SH.NAME = R.CATEGORY<EB.CAT.SHORT.NAME,1>
            END     ;* CI_10007913 e
            ASSET.BY.CATEG.REC = ""
            ETEXT = ""
            CALL CACHE.READ(FN.ASSET.BY.CATEG,YCATEGORY,ASSET.BY.CATEG.REC,ETEXT)
            IF NOT(ETEXT) THEN
                GOSUB TEST.SC.POS.ASSET.KEY
            END
            IF K.SC.POS.ASSET NE OLD.K.SC.POS.ASSET THEN
                NEW.ASSET = @FALSE
                LOCATE K.SC.POS.ASSET IN ASSET.KEYS<1,1> SETTING ASSET.NO ELSE
                    NEW.ASSET = @TRUE
                END
                IF NEW.ASSET THEN
                    DYN.R.SC.POS.ASSET = '' ; ER = '' ; RETRY = ''    ;* CI_10007913
                    CALL F.READU(FN.SC.POS.ASSET,K.SC.POS.ASSET,DYN.R.SC.POS.ASSET,F.SC.POS.ASSET,ER,RETRY)
                    MATPARSE R.SC.POS.ASSET FROM DYN.R.SC.POS.ASSET   ;*CI_10016500
                END ELSE
                    MATPARSE R.SC.POS.ASSET FROM ASSET.MAT(ASSET.NO)  ;* CI_10007913
                END
            END
            GOSUB CALC.SW.NPV
            REVERSE.SIGN = 1
            IF R.SWAP<SW.AS.CURRENCY> THEN
                GOSUB UPDATE.ASSET
            END
            IF (RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL') AND ERR.SW.BAL THEN
                CONTINUE
            END
            IF R.SWAP<SW.LB.CURRENCY> THEN
                GOSUB UPDATE.LIAB
            END
            GOSUB STORE.ASSETS
            OLD.K.SC.POS.ASSET = K.SC.POS.ASSET
            IF RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL' THEN
                GOSUB UPDATE.SAM.VAL.AMT.AND.MARG.AMT       ;*To update Valuation amt and Margin Amt of the transaction to the portfolio in SEC.ACC.MASTER file
            END
        END
    REPEAT
*
    GOSUB WRITE.ASSETS
*
    RETURN

*--------------------------------
SEL.TRANSACTION.TO.PROCESS:
*--------------------------------
    SECURITY.CUST = @FALSE
    USER.DEF.SEL.LIST = 'N'
    OUT.ID.LIST = ''
    IF SW.USR.PORT.RTN1 THEN
        PORT.SUBR = SW.USR.PORT.RTN1    ;* Don't corrupt the original Common variable with an object pointer
        CALL @PORT.SUBR(SEC.ACC.NO,OUT.ID.LIST,'','')
    END
    IF OUT.ID.LIST THEN
        R.SWAP.CUSTOMER.CONCAT = OUT.ID.LIST
        USER.DEF.SEL.LIST = 'Y'
    END ELSE
        CALL F.READ(FN.SWAP.CUSTOMER.CONCAT,CUST.NO,R.SWAP.CUSTOMER.CONCAT,F.SWAP.CUSTOMER.CONCAT,YERR)       ;* BG_100012843 S/E
    END

    RETURN

*--------------
PROCESS.OR.NOT:
*--------------
    SECURITY.CUST = @TRUE
    CALL F.READ(FN.SWAP,K.SWAP,R.SWAP,F.SWAP,ETEXT)
    IF ETEXT THEN
        SECURITY.CUST = @FALSE
    END
    YMAT.DATE = R.SWAP<SW.MATURITY.DATE>
*
    SW.MATURED = @FALSE
    IF R.SWAP<SW.CONTRACT.STATUS> = 'MAT' THEN
        SW.MATURED = @TRUE
        SECURITY.CUST = @FALSE
    END ELSE
        IF YMAT.DATE LE TODAY THEN
            SW.MATURED = @TRUE
            SECURITY.CUST = @FALSE
        END
    END
* Check revaluation type for npv calculation method
    IF R.SWAP<SW.REVALUATION.TYPE> = "" THEN
        SECURITY.CUST = @FALSE
    END
*
    IF SECURITY.CUST THEN
        IF USER.DEF.SEL.LIST EQ 'N' THEN
            SW.CUST = R.SWAP<SW.CUSTOMER>
            PORTFOLIO.NO = R.SWAP<SW.PORTFOLIO.NUMBER>
            IF PORTFOLIO.NO = '' AND DEFAULT.SW THEN
                CALL SC.OL.VAL.PORT.SFX(SW.CUST,PORTFOLIO.NO)         ;* Get portfolio suffix from SEC.ACC.CUST list ; * CI_10046518
            END
        END ELSE
            SW.CUST = FIELD(SEC.ACC.NO,'-',1)
            PORTFOLIO.NO = FIELD(SEC.ACC.NO,'-',2)
        END
        IF SEC.ACC.NO # SW.CUST:'-':PORTFOLIO.NO THEN
            SECURITY.CUST = @FALSE
        END
    END

    RETURN

*-----------------
DELETE.OLD.ASSET:
*-----------------

    IF NS.INSTALLED AND COB.IS.ON AND ONLINE.SESSION ELSE
        OLD.COST.REF.CCY.LIST = ''
        OLD.SECURITY.NOS = ''
        DEL.ARRAY = ''
        GOSUB RESET.POINTER
        *
        LOOP        ;* CI_10007913 s
            REMOVE K.SC.VAL.POSITIONS FROM R.SC.VAL.POSITIONS SETTING MORE.SECS
        WHILE K.SC.VAL.POSITIONS:MORE.SECS
            CALL F.READ(FN.SC.POS.ASSET,K.SC.VAL.POSITIONS,DYN.R.SC.POS.ASSET,F.SC.POS.ASSET,ETEXT)
            IF ETEXT = '' THEN
                MATPARSE R.SC.POS.ASSET FROM DYN.R.SC.POS.ASSET
                DONE.A.DELETE = @FALSE
                NO.FLDS = DCOUNT(DYN.R.SC.POS.ASSET,FM)
                IF DO.TXN.DELETE THEN
                    IF REV.FLAG THEN
                        LOCATE K.SWAP IN R.SC.POS.ASSET(SC.PAS.SECURITY.NO)<1,1> SETTING DEAL.POS ELSE
                        END
                    END
                    ACC.LIST = R.SC.POS.ASSET(SC.PAS.SECURITY.NO)<1,DEAL.POS>
                    COST.REF.CCY.LIST = R.SC.POS.ASSET(SC.PAS.COST.REF.CCY)<1,DEAL.POS>
                    OLD.EST.VAL = R.SC.POS.ASSET(SC.PAS.ESTIMATION)<1,DEAL.POS>
                    OLD.MARG.VAL =  R.SC.POS.ASSET(SC.PAS.MARGIN.VALUE)<1,DEAL.POS>
                    OLD.SEC.CCY = R.SC.POS.ASSET(SC.PAS.SECURITY.CCY)<1,DEAL.POS>
                    OLD.INT.AMT = R.SC.POS.ASSET(SC.PAS.ACCRUED.INT)<1,DEAL.POS>
                END ELSE
                    ACC.LIST = R.SC.POS.ASSET(SC.PAS.SECURITY.NO)
                    COST.REF.CCY.LIST = R.SC.POS.ASSET(SC.PAS.COST.REF.CCY)
                END
                LOOP
                    REMOVE K.SECURITY.NO FROM ACC.LIST SETTING MORE.SEC.NOS
                    REMOVE COST.REF.CCY FROM COST.REF.CCY.LIST SETTING DUMMY.FLG
                WHILE K.SECURITY.NO:MORE.SEC.NOS
                    IF K.SECURITY.NO[1,2] = "SW" THEN
                        IF OLD.SECURITY.NOS = '' THEN
                            OLD.SECURITY.NOS = K.SECURITY.NO
                            OLD.COST.REF.CCY.LIST = COST.REF.CCY
                        END ELSE
                            OLD.SECURITY.NOS := FM:K.SECURITY.NO
                            OLD.COST.REF.CCY.LIST := FM:COST.REF.CCY
                        END
                        LOCATE K.SECURITY.NO IN R.SC.POS.ASSET(SC.PAS.SECURITY.NO)<1,1> SETTING CNT THEN
                            * CI_10018689 S
                            FOR COWNT = 1 TO NO.FLDS
                                DEL R.SC.POS.ASSET(COWNT)<1,CNT>
                            NEXT COWNT
                            * CI_10018689 E
                            DONE.A.DELETE = @TRUE
                            IF (RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL') AND R.SC.POS.ASSET(SC.PAS.SECURITY.NO)<1,1> NE '' THEN
                                GOSUB WRITE.SC.POS.ASSET ; *Write SC.POS.ASSET file
                            END
                        END
                    END
                REPEAT
                IF DO.TXN.DELETE AND REV.FLAG AND R.SC.POS.ASSET(SC.PAS.SECURITY.NO)<1,1> EQ '' THEN
                    CALL F.DELETE(FN.SC.POS.ASSET,K.SC.VAL.POSITIONS)
                    VAL.ERR = ''
                    R.SC.VAL.POS = ''
                    RETRY = ''
                    CALL F.READU(FN.SC.VAL.POSITIONS,SEC.ACC.NO,R.SC.VAL.POS,F.SC.VAL.POSITIONS,VAL.ERR,RETRY)
                    IF R.SC.VAL.POS THEN
                        LOCATE K.SC.VAL.POSITIONS IN R.SC.VAL.POS<1> SETTING VAL.KEY THEN
                            DEL R.SC.VAL.POS<VAL.KEY>
                            IF R.SC.VAL.POS = '' THEN
                                CALL F.DELETE(FN.SC.VAL.POSITIONS,SEC.ACC.NO)
                            END ELSE
                                CALL F.WRITE(FN.SC.VAL.POSITIONS,SEC.ACC.NO,R.SC.VAL.POS)
                            END
                        END
                    END ELSE
                        CALL F.RELEASE(FN.SC.VAL.POSITIONS,SEC.ACC.NO,F.SC.VAL.POSITIONS)
                    END
                END
                IF (RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL') ELSE
                    IF DONE.A.DELETE THEN
                        K.SC.POS.ASSET = K.SC.VAL.POSITIONS
                        GOSUB STORE.ASSETS

                        IF R.SC.POS.ASSET(SC.PAS.SECURITY.NO) = '' THEN
                            CALL F.DELETE(FN.SC.POS.ASSET,K.SC.VAL.POSITIONS)
                            IF SOFT.PORTFOLIO THEN
                                DYN.R.SC.POS.ASSET = ''
                                CALL SC.CASH.FLOW.UPD(K.SC.VAL.POSITIONS,DYN.R.SC.POS.ASSET,'DEL')
                            END
                            IF DEL.ARRAY = '' THEN
                                DEL.ARRAY = K.SC.VAL.POSITIONS
                            END ELSE
                                DEL.ARRAY := FM:K.SC.VAL.POSITIONS
                            END
                        END
                    END
                END
            END ELSE
                ETEXT = ''
            END
        REPEAT
        *
        IF (RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL') ELSE
            LOOP
                REMOVE K.SC.VAL.POSITIONS FROM DEL.ARRAY SETTING MORE.DELS
            WHILE K.SC.VAL.POSITIONS:MORE.DELS
                * CI_10030136 S
                LOCATE K.SC.VAL.POSITIONS IN R.SC.VAL.POSITIONS<1> SETTING KEY.FOUND THEN
                    DEL R.SC.VAL.POSITIONS<KEY.FOUND>
                END
                * CI_10030136 E
            REPEAT  ;* CI_10007913 e
        END
    END
    RETURN

*-------------------
TEST.SC.POS.ASSET.KEY:
*-------------------
    CATEG.ASSET.TYPE = ""
    CATEG.SUB.ASSET = ""
    CATEG.SUB.ASSET = ASSET.BY.CATEG.REC<SC.ABC.SUB.ASSET.TYPE>
    IF CATEG.SUB.ASSET THEN
        R.SUB.ASSET.TYPE = '' ;* CI_10007913 s
        YERR = ''
        CALL CACHE.READ(FN.SUB.ASSET.TYPE,CATEG.SUB.ASSET,R.SUB.ASSET.TYPE,YERR)
        CATEG.ASSET.TYPE = R.SUB.ASSET.TYPE<SC.CSG.ASSET.TYPE.CODE>   ;* CI_10007913 e
        IF CATEG.ASSET.TYPE THEN
            K.SC.POS.ASSET = SEC.ACC.NO:'.':CATEG.SUB.ASSET:'.':CATEG.ASSET.TYPE
        END
    END

    RETURN

*----------------
CALC.SW.NPV:
*----------------
    O.DATA = ''
    ID = K.SWAP
    CALL E.SW.PROFIT.LOSS
    NPV.A = O.DATA['*',1,1]
    NPV.L = O.DATA['*',2,1]
    O.DATA = ''

    RETURN

*------------------
UPDATE.ASSET:
*------------------
    YDEAL.NO = K.SWAP:'.A'
    YSEC.NO = K.SWAP:'A'
    REVERSE.SIGN = -1
    GOSUB READ.SW.BAL
    IF (RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL') AND ERR.SW.BAL THEN
        RETURN
    END
    INT.CCY = R.SWAP<SW.AS.CURRENCY>
    IF R.SWAP<SW.AS.CURRENT.RATE> NE '' THEN
        YINT.RATE = R.SWAP<SW.AS.CURRENT.RATE>
    END ELSE
        INT.TABLE = R.SWAP.REVAL.PARAMETER<SW.REVAL.PARAM.COUPON.CURVE.RATE>
        INT.REC = ''
        RATE1 = ''
        RATE2 = ''
        CALL TERMRATE('',INT.TABLE,'',INT.CCY,TODAY,'B','',TODAY,'',RATE1,'','','',PERIOD.DAYS,'')
        CALL TERMRATE('',INT.TABLE,'',INT.CCY,TODAY,'O','',TODAY,'',RATE2,'','','',PERIOD.DAYS,'')
        PERIOD.RATE = (RATE1 + RATE2) / 2
        YINT.RATE = PERIOD.RATE + R.SWAP<SW.AS.SPREAD>
    END
    SH.DESC = YINT.RATE:' ':CAT.SH.NAME:' MAT ':YMAT.DATE
    YCURRENCY = R.SWAP<SW.AS.CURRENCY>
    YNOMINAL = R.SWAP<SW.AS.PRINCIPAL>
    YESTIMATION = ''
    YESTIMATION = NPV.A
    CALL SC.FORMAT.CCY.AMT(YCURRENCY,YESTIMATION)
    GOSUB CALL.MARGIN.VAL
    YEST.INCOME = YNOMINAL * YINT.RATE/100
    YCOST.REF.CCY = ''
    IF YESTIMATION THEN
        GOSUB CONV.REF.CCY.AMT
        YCOST.REF.CCY = REF.AMT
    END
    GOSUB CALC.TOT.UNRL.CCY
*
    GOSUB UPDATE.POS.ASSET
*
    RETURN

*------------------
UPDATE.LIAB:
*------------------
    YDEAL.NO = K.SWAP:'.L'
    YSEC.NO = K.SWAP:'L'
    REVERSE.SIGN = 1
    GOSUB READ.SW.BAL
    IF (RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL') AND ERR.SW.BAL THEN
        RETURN
    END
    INT.CCY = R.SWAP<SW.LB.CURRENCY>
    IF R.SWAP<SW.LB.CURRENT.RATE> NE '' THEN
        YINT.RATE = R.SWAP<SW.LB.CURRENT.RATE>
    END ELSE
        INT.TABLE = R.SWAP.REVAL.PARAMETER<SW.REVAL.PARAM.COUPON.CURVE.RATE>
        INT.REC = ''
        RATE1 = ''
        RATE2 = ''
        CALL TERMRATE('',INT.TABLE,'',INT.CCY,TODAY,'B','',TODAY,'',RATE1,'','','',PERIOD.DAYS,'')
        CALL TERMRATE('',INT.TABLE,'',INT.CCY,TODAY,'O','',TODAY,'',RATE2,'','','',PERIOD.DAYS,'')
        PERIOD.RATE = (RATE1 + RATE2) / 2
        YINT.RATE = PERIOD.RATE + R.SWAP<SW.LB.SPREAD>
    END
    SH.DESC = YINT.RATE:' ':CAT.SH.NAME:' MAT ':YMAT.DATE
    YCURRENCY = R.SWAP<SW.LB.CURRENCY>
    YNOMINAL = R.SWAP<SW.LB.PRINCIPAL>
    YESTIMATION = ''
    YESTIMATION = NPV.L
    CALL SC.FORMAT.CCY.AMT(YCURRENCY,YESTIMATION)
    GOSUB CALL.MARGIN.VAL
    YEST.INCOME = YNOMINAL * YINT.RATE/100
    YCOST.REF.CCY = ''
    IF YESTIMATION THEN
        GOSUB CONV.REF.CCY.AMT
        YCOST.REF.CCY = REF.AMT
    END
    GOSUB CALC.TOT.UNRL.CCY
*
    GOSUB UPDATE.POS.ASSET

    RETURN

*---------------------
CALL.MARGIN.VAL:
*---------------------
    YMARGIN.VAL = YDEAL.NO[1,2]:FM:YCATEGORY:FM:YESTIMATION
* BG_100004794 S
* SPA.ID is the SC.POS.ASSET ID, SEC.ID is passed as '' because
* SECURITY.NUMBER is required only for SC module.
    SPA.ID = K.SC.POS.ASSET ; SEC.ID = ''
    YMARGIN.VAL:= FM:SPA.ID:FM:SEC.ID:FM:CCY
* BG_100004794 - E
    CALL SC.CALCULATE.MARGIN(YMARGIN.VAL)
    MARGIN.AMT = YMARGIN.VAL<1>
    TOP.UP.AMT = YMARGIN.VAL<2>
    SELL.OUT.AMT = YMARGIN.VAL<3>
    CALL SC.FORMAT.CCY.AMT(CCY,MARGIN.AMT)
    CALL SC.FORMAT.CCY.AMT(CCY,TOP.UP.AMT)
    CALL SC.FORMAT.CCY.AMT(CCY,SELL.OUT.AMT)
    YMARGIN.VAL = MARGIN.AMT :FM: TOP.UP.AMT:FM: SELL.OUT.AMT

    RETURN

*---------------
READ.SW.BAL:
*---------------
    R.SWAL.BAL = ''
    ERR.SW.BAL = ''
    CALL F.READ(FN.SWAP.BALANCES,YDEAL.NO,R.SWAP.BALANCES,F.SWAP.BALANCES,ERR.SW.BAL)
    IF ERR.SW.BAL THEN
        IF (RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL') THEN
            RETURN
        END ELSE
            E = 'AM.RTN.SWAP.BALANCES.ID.2':FM:YDEAL.NO:VM:ERR.SW.BAL
            GOSUB FATAL
        END
    END

    YNOTIONAL = R.SWAP.BALANCES<SW.BAL.NOTIONAL>
    YINT.DATE = R.SWAP.BALANCES<SW.BAL.START.INT.PERIOD>
    IF NOT(YINT.DATE) THEN
        YINT.DATE = R.SWAP<SW.VALUE.DATE>
    END
* CI_10033076 S
    GOSUB BUILD.WORK.ARRAYS
    YINT.AMT = INTEREST.AMOUNT
* CI_10033076 E
    YYIELD = R.SWAP.BALANCES<SW.BAL.INTEREST.RATE,1>

    RETURN

*---------------------
CONV.REF.CCY.AMT:
*---------------------
    REF.AMT = ''
    IF REF.CCY NE YCURRENCY THEN
        CCY.MKT = '1'
        CALL EXCHRATE(CCY.MKT,REF.CCY,REF.AMT,YCURRENCY,YESTIMATION,'','','','',RET.CODE)
    END

    RETURN

*----------------------
CALC.TOT.UNRL.CCY:
*----------------------
    OLD.COST.REF.CCY = ''
    LOCATE YSEC.NO IN OLD.SECURITY.NOS<1> SETTING OLD.DEAL.POS THEN
        OLD.COST.REF.CCY = OLD.COST.REF.CCY.LIST<OLD.DEAL.POS>
    END ELSE
        OLD.COST.REF.CCY = YCOST.REF.CCY
    END
    YTOT.UNRL.CCY = 0
    IF REF.CCY NE YCURRENCY THEN
        YTOT.UNRL.CCY = YCOST.REF.CCY - OLD.COST.REF.CCY
    END

    RETURN

*-----------------------
UPDATE.POS.ASSET:
*-----------------------
* STORE ASSETS IN THE ORDER OF THE DEAL TYPE
* THE TWO SIDES OF THE DEAL MUST BE TOGETHER
* ASSIGNING SIGN TO THE AMOUNT BASED ON ASSET OR LIABILITY
    YNOMINAL = YNOMINAL * REVERSE.SIGN
    YESTIMATION = YESTIMATION * REVERSE.SIGN
    YMARGIN.VAL<1> = YMARGIN.VAL<1> * REVERSE.SIGN
    YMARGIN.VAL<2> = YMARGIN.VAL<2> * REVERSE.SIGN
    YMARGIN.VAL<3> = YMARGIN.VAL<3> * REVERSE.SIGN
    YINT.AMT = YINT.AMT * REVERSE.SIGN
    YEST.INCOME = YEST.INCOME * REVERSE.SIGN
    YCOST.REF.CCY = YCOST.REF.CCY * REVERSE.SIGN
    YTOT.UNRL.CCY = YTOT.UNRL.CCY * REVERSE.SIGN
*
    FOUND = @TRUE
    LOCATE YSEC.NO IN R.SC.POS.ASSET(SC.PAS.SECURITY.NO)<1,1> SETTING DEAL.POS ELSE
        FOUND = @FALSE
    END
    IF RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL' AND FOUND THEN
        DO.TXN.DELETE = @TRUE
        R.SC.VAL.POSITIONS = SC.POS.ASSET.KEY
        GOSUB DELETE.OLD.ASSET
        DO.TXN.DELETE = @FALSE
        GOSUB UPDATE.SAM.VAL.AMT.AND.MARG.AMT     ;*To update Valuation amt and Margin Amt of the transaction to the portfolio in SEC.ACC.MASTER file
        FOUND = @FALSE
    END
    IF NOT(FOUND) THEN
        INS YSEC.NO BEFORE R.SC.POS.ASSET(SC.PAS.SECURITY.NO)<1,DEAL.POS>
        INS SH.DESC BEFORE R.SC.POS.ASSET(SC.PAS.SHORT.NAME)<1,DEAL.POS>
        INS YCURRENCY BEFORE R.SC.POS.ASSET(SC.PAS.SECURITY.CCY)<1,DEAL.POS>
        INS YNOMINAL BEFORE R.SC.POS.ASSET(SC.PAS.NO.NOMINAL)<1,DEAL.POS>
        INS YESTIMATION BEFORE R.SC.POS.ASSET(SC.PAS.ESTIMATION)<1,DEAL.POS>
        * EN_10001344 S
        IF MARGIN.ALLOWED = 'NONE' THEN
            INS 0 BEFORE R.SC.POS.ASSET(SC.PAS.MARGIN.VALUE)<1,DEAL.POS>
            INS 0 BEFORE R.SC.POS.ASSET(SC.PAS.TOP.UP.MARGIN.AMT)<1,DEAL.POS>
            INS 0 BEFORE R.SC.POS.ASSET(SC.PAS.SELL.OUT.MARGN.AMT)<1,DEAL.POS>
        END ELSE    ;* EN_10001344 E
            INS YMARGIN.VAL<1> BEFORE R.SC.POS.ASSET(SC.PAS.MARGIN.VALUE)<1,DEAL.POS>
            INS YMARGIN.VAL<2> BEFORE R.SC.POS.ASSET(SC.PAS.TOP.UP.MARGIN.AMT)<1,DEAL.POS>
            INS YMARGIN.VAL<3> BEFORE R.SC.POS.ASSET(SC.PAS.SELL.OUT.MARGN.AMT)<1,DEAL.POS>
        END         ;* EN_10001344 S/E
        INS YINT.AMT BEFORE R.SC.POS.ASSET(SC.PAS.ACCRUED.INT)<1,DEAL.POS>
        INS YYIELD BEFORE R.SC.POS.ASSET(SC.PAS.YIELD)<1,DEAL.POS>
        INS YEST.INCOME BEFORE R.SC.POS.ASSET(SC.PAS.ESTIMTED.INCOME)<1,DEAL.POS>
        INS YINT.DATE BEFORE R.SC.POS.ASSET(SC.PAS.INTEREST.DATE)<1,DEAL.POS>
        INS YMAT.DATE BEFORE R.SC.POS.ASSET(SC.PAS.NAME.DATE)<1,DEAL.POS>
        INS YCOST.REF.CCY BEFORE R.SC.POS.ASSET(SC.PAS.COST.REF.CCY)<1,DEAL.POS>
        INS YNOMINAL BEFORE R.SC.POS.ASSET(SC.PAS.V.DATE.NOMINAL)<1,DEAL.POS>
        INS YESTIMATION BEFORE R.SC.POS.ASSET(SC.PAS.V.DT.ESTIMATION)<1,DEAL.POS>
        INS YMARGIN.VAL<1> BEFORE R.SC.POS.ASSET(SC.PAS.V.DATE.MARGIN)<1,DEAL.POS>
        INS YTOT.UNRL.CCY BEFORE R.SC.POS.ASSET(SC.PAS.TOT.UNRL.CCY)<1,DEAL.POS>
        INS APP BEFORE R.SC.POS.ASSET(SC.PAS.APPLICATION)<1,DEAL.POS>
    END
    RETURN

*-----------------------
STORE.ASSETS:
*-----------------------
    NEW.KEY = @FALSE
    LOCATE K.SC.POS.ASSET IN ASSET.KEYS<1,1> SETTING KEY.POS ELSE
        NEW.KEY = @TRUE
    END
    MATBUILD DYN.R.SC.POS.ASSET FROM R.SC.POS.ASSET         ;* CI_10007913
    IF NEW.KEY THEN
        RECORD.NO += 1
        ASSET.MAT(RECORD.NO) = DYN.R.SC.POS.ASSET
        ASSET.KEYS<1,RECORD.NO> = K.SC.POS.ASSET
    END ELSE
        ASSET.MAT(KEY.POS) = DYN.R.SC.POS.ASSET
    END

    RETURN

*-------------------
WRITE.ASSETS:
*-------------------
    WRITE.ASSET = @TRUE
    FOR X = 1 TO RECORD.NO
        DYN.R.SC.POS.ASSET = ASSET.MAT(X)         ;* CI_10007913
        K.ASSET = ASSET.KEYS<1,X>
        SEC.ACC.NO = FIELD(K.ASSET,'.',1)
        IF DYN.R.SC.POS.ASSET<SC.PAS.SECURITY.NO> NE '' THEN
            IF SW.USR.PORT.RTN2 THEN
                PORT.SUBR = SW.USR.PORT.RTN2      ;* Don't corrupt the original Common variable with an object pointer
                CALL @PORT.SUBR(DYN.R.SC.POS.ASSET)
            END
            CALL F.WRITE(FN.SC.POS.ASSET,K.ASSET,DYN.R.SC.POS.ASSET)

            IF NS.INSTALLED AND COB.IS.ON AND ONLINE.SESSION ELSE
                IF SOFT.PORTFOLIO THEN
                    CALL SC.CASH.FLOW.UPD(K.ASSET,DYN.R.SC.POS.ASSET,'UPD')
                END
                * CI_10030136 S
                LOCATE K.ASSET IN R.SC.VAL.POSITIONS<1> SETTING KEY.FOUND ELSE
                    INS K.ASSET BEFORE R.SC.VAL.POSITIONS<KEY.FOUND>
                END
                * CI_10030136 E
            END
        END ELSE
            RELEASE F.SC.POS.ASSET,K.ASSET
        END
    NEXT X
    IF NOT(REV.FLAG) THEN
        GOSUB UPDATE.OV.SC.VAL.POSITIONS          ;*Update SC.VAL.POSITIONS for online valuation
    END
    MAT ASSET.MAT = ''
    ASSET.KEYS = ''
    RECORD.NO = 0
    RETURN

*---------------------
BUILD.WORK.ARRAYS:  * CI_10033076 S
*---------------------
* Build the schedule details for interest calculation and pass
* the details to EB.PERFORM.ACCRUAL to derive the itnerest amount
* pertaining to the interest payment period, till date.
* build PRIN.DATA, INT.DATA, R.ACCRUAL and CALC.PERIOD for EB.PERFORM.ACCRUAL
*
    IF YDEAL.NO[1] = 'A' THEN
        INT.DAY.BASIS = R.SWAP<SW.AS.BASIS>
        CCY = R.SWAP<SW.AS.CURRENCY>
    END ELSE
        INT.DAY.BASIS = R.SWAP<SW.LB.BASIS>
        CCY = R.SWAP<SW.LB.CURRENCY>
    END
    PRIN.DATA = '' ; INT.DATA = '' ; CALC.PERIOD = ''   ; R.ACCRUAL   = ''
    INTEREST.AMOUNT = ''      ;* CI_10038137 S/E

    PRIN.DATA<EB.ACP.PRIN.AMOUNT> = R.SWAP.BALANCES<SW.BAL.PRINCIPAL>
    PRIN.DATA<EB.ACP.PRIN.EFF.DATE> = R.SWAP.BALANCES<SW.BAL.PRIN.DATE>
*
    START.INT.PERIOD = R.SWAP.BALANCES<SW.BAL.START.INT.PERIOD>
    INT.DATE.CNT = DCOUNT(R.SWAP.BALANCES<SW.BAL.EFFECTIVE.DATE>, VM)
    BAL.EFF.DATE = R.SWAP.BALANCES<SW.BAL.EFFECTIVE.DATE>
    FOR I = 1 TO INT.DATE.CNT
        EFF.DATE = BAL.EFF.DATE<I>
        IF START.INT.PERIOD GE EFF.DATE THEN
            INT.DATA<EB.ACI.INT.EFF.DATE> = R.SWAP.BALANCES<SW.BAL.EFFECTIVE.DATE,I>
            INT.DATA<EB.ACI.INT.KEY> = R.SWAP.BALANCES<SW.BAL.INTEREST.KEY,I>
            INT.DATA<EB.ACI.INT.RATE> = R.SWAP.BALANCES<SW.BAL.INTEREST.RATE,I>
        END
    NEXT I
*
    YFLD = SW.BAL.ACCR.FROM.DATE
    FOR YI = EB.AC.FROM.DATE TO EB.AC.ACCR.ACT.AMT
        R.ACCRUAL<YI> = ''
        YFLD += 1
    NEXT YI
*
    IF (RUNNING.UNDER.BATCH AND COB.IS.ON = 1) THEN         ;* CI_10055841 S/E
        ACCRUAL.TO.DATE = R.DATES(EB.DAT.PERIOD.END)
    END ELSE
        ACCRUAL.TO.DATE = TODAY
    END
    CALL CDT('', ACCRUAL.TO.DATE, '-1C')
*
    CALC.PERIOD<EB.ACD.RECORD.START> = R.SWAP.BALANCES<SW.BAL.START.INT.PERIOD>
    CALC.PERIOD<EB.ACD.ACCR.START> = R.SWAP.BALANCES<SW.BAL.START.INT.PERIOD>
    CALC.PERIOD<EB.ACD.ACCR.END> = ACCRUAL.TO.DATE
    CALC.PERIOD<EB.ACD.CONTRACT.ID> = K.SWAP
*
    IF CALC.PERIOD<EB.ACD.ACCR.START> < CALC.PERIOD<EB.ACD.ACCR.END> THEN
        GOSUB ACCRUE.TO.DATE
    END

    RETURN
*-------------------
ACCRUE.TO.DATE:
*-------------------
*
* accrue interest up to ACCRUAL.TO.DATE
*
*
    CUSTOMER = ''   ;* may need changing for rounding later
*
    OTS.AMOUNT = ''
    THIS.MONTH.ACCR = ''
    PREV.MONTH.ACCR = ''
    PREV.YEAR.ACCR = ''
*
    CALL EB.PERFORM.ACCRUAL(R.ACCRUAL,PRIN.DATA,INT.DATA,CALC.PERIOD,CCY,CUSTOMER,INT.DAY.BASIS,ACCRUAL.TO.DATE,THIS.MONTH.ACCR,PREV.MONTH.ACCR,PREV.YEAR.ACCR,OTS.AMOUNT)
    INTEREST.AMOUNT = THIS.MONTH.ACCR + PREV.MONTH.ACCR + PREV.YEAR.ACCR

    RETURN
*
* CI_10033076 E
*
**************
RESET.POINTER:
**************
    R.SC.VAL.POSITIONS = R.SC.VAL.POSITIONS

    RETURN

*------------------
FATAL:
*------------------
    TEXT = E
    CALL FATAL.ERROR('SC.OL.VAL.SW')

    RETURN
*-----------------------------------------------------------------------------

*** <region name= SPLIT.ONLINE.VAL.ID>
SPLIT.ONLINE.VAL.ID:
*** <desc>Split the incoming online valuation id in to portfolio id and transaction ids for processing </desc>

    SEC.ACC.NO = FIELD(ID.SEC.ACC.NO,'.',1)
    OVF.LEN = LEN(ID.SEC.ACC.NO)
    OVF.DATA = FIELD(ID.SEC.ACC.NO,'*',2,OVF.LEN)
    SC.POS.ASSET.KEY = FIELD(ID.SEC.ACC.NO,'*',1)

    RETURN
*** </region>


*-----------------------------------------------------------------------------

*** <region name= UPDATE.SAM.VAL.AMT.AND.MARG.AMT>
UPDATE.SAM.VAL.AMT.AND.MARG.AMT:
*** <desc>To update Valuation amt and Margin Amt of the transaction to the portfolio in SEC.ACC.MASTER file </desc>
    ESTIMATEAMT = '' ; MARGINVAL = ''
    IF DO.TXN.DELETE OR REV.FLAG THEN
        ESTIMATEAMT = OLD.EST.VAL + OLD.INT.AMT
        MARGINVAL = OLD.MARG.VAL
        IF OLD.SEC.CCY NE REF.CCY THEN
            CCY1 = OLD.SEC.CCY
            GOSUB GET.VAL.AMT.AND.MARG.AMT.REF.CCY          ;*Get Valuation Amt and Margin Value in referency ccy set in SAM
            R.SEC.ACC.MASTER<SC.SAM.VALUATION.AMT> -= ESTIMATEAMT
            R.SEC.ACC.MASTER<SC.SAM.MARGIN.VALUE> -= MARGINVAL
        END ELSE
            R.SEC.ACC.MASTER<SC.SAM.VALUATION.AMT> -= ESTIMATEAMT
            R.SEC.ACC.MASTER<SC.SAM.MARGIN.VALUE> -= MARGINVAL
        END
    END ELSE
        ESTIMATEAMT = YESTIMATION + YINT.AMT
        MARGINVAL = YMARGIN.VAL<1>
        IF YCURRENCY NE REF.CCY THEN
            CCY1 = YCURRENCY
            GOSUB GET.VAL.AMT.AND.MARG.AMT.REF.CCY          ;*Get Valuation Amt and Margin Value in referency ccy set in SAM
            R.SEC.ACC.MASTER<SC.SAM.VALUATION.AMT> += ESTIMATEAMT
            R.SEC.ACC.MASTER<SC.SAM.MARGIN.VALUE> += MARGINVAL
        END ELSE
            R.SEC.ACC.MASTER<SC.SAM.VALUATION.AMT> += ESTIMATEAMT
            R.SEC.ACC.MASTER<SC.SAM.MARGIN.VALUE> += MARGINVAL
        END
    END
    CALL F.WRITE(FN.SEC.ACC.MASTER,SEC.ACC.NO,R.SEC.ACC.MASTER)

    RETURN
*** </region>


*-----------------------------------------------------------------------------

*** <region name= GET.VAL.AMT.AND.MARG.AMT.REF.CCY>
GET.VAL.AMT.AND.MARG.AMT.REF.CCY:
*** <desc>Get Valuation Amt and Margin Value in referency ccy set in SAM </desc>

    AMT1 = ESTIMATEAMT
    IF AMT1 NE '' THEN
        GOSUB CALC.EXCHANGE   ;*Calculate exchange rate
        ESTIMATEAMT = AMT2
    END
    AMT1 = ''
    AMT1 = MARGINVAL
    IF AMT1 NE '' THEN
        GOSUB CALC.EXCHANGE   ;*Calculate exchange rate
        MARGINVAL = AMT2
    END
    RETURN
*** </region>


*-----------------------------------------------------------------------------

*** <region name= CALC.EXCHANGE>
CALC.EXCHANGE:
*** <desc>Calculate exchange rate </desc>
    Y1 = '' ; Y2 = '' ; Y3 = '' ; ETEXT = '' ; RT.CODE = ''; EX.RATE = ''
    CCY.MKT =1 ; AMT2 = ''
    CCY2 = REF.CCY
    CALL EXCHRATE(CCY.MKT,CCY1,AMT1,CCY2,AMT2,Y1,EX.RATE,Y2,Y3,RT.CODE)

    RETURN
*** </region>
*-----------------------------------------------------------------------------

*** <region name= UPDATE.OV.SC.VAL.POSITIONS>
UPDATE.OV.SC.VAL.POSITIONS:
*** <desc>Update SC.VAL.POSITIONS for online valuation </desc>

    IF (RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL') THEN
        IF DYN.R.SC.POS.ASSET<1,1> NE '' THEN
            VAL.ERR = ''
            R.SC.VAL.POS = ''
            RETRY = '' ; VAL.KEY = ''
            CALL F.READU(FN.SC.VAL.POSITIONS,SEC.ACC.NO,R.SC.VAL.POS,F.SC.VAL.POSITIONS,VAL.ERR,RETRY)
            LOCATE SC.POS.ASSET.KEY IN R.SC.VAL.POS<1> SETTING VAL.KEY THEN
                CALL F.RELEASE(FN.SC.VAL.POSITIONS,SEC.ACC.NO,F.SC.VAL.POSITIONS)
            END ELSE
                INS SC.POS.ASSET.KEY BEFORE R.SC.VAL.POS<VAL.KEY>
                CALL F.WRITE(FN.SC.VAL.POSITIONS,SEC.ACC.NO,R.SC.VAL.POS)
            END
        END
    END
    RETURN
*** </region>


*-----------------------------------------------------------------------------

*** <region name= WRITE.SC.POS.ASSET>
WRITE.SC.POS.ASSET:
*** <desc>Write SC.POS.ASSET file </desc>

    MATBUILD DYN.R.SC.POS.ASSET FROM R.SC.POS.ASSET
    CALL F.WRITE(FN.SC.POS.ASSET,K.SC.VAL.POSITIONS,DYN.R.SC.POS.ASSET)

    RETURN
*** </region>

    END

