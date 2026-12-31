* Version 13 31/05/01  GLOBUS Release No. G15.0.04 29/11/04
*-----------------------------------------------------------------------------
* <Rating>2867</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE SC.OL.VAL.MG(ID.SEC.ACC.NO)
******************************************************************************
* EN_10002424 This routine was written to include MORTGAGE in the Portfolio
*             Valuation System
*
* 12/05/05 - CI_10030136
*            Performance changes.
*
* 30/11/05 - CI_10036556
*             Do not call journal update when SC.OL.VAL.SEC gets called from
*             application SEC.TRADE and SECURITY.TRANSFER.
*
* 08/01/07 - GLOBUS_CI_10046518
*            replace internal code to get sam from SEC.ACC.CUST with a new
*            external subroutine so that it can be called from all the other
*            sc.ol.val... routines. This is so that closed portfolios can be
*            excluded from valuations.
*
* 19/07/07 - CI_10050423
*            Yield calculation incorrect in SC.POS.ASSET for MG transactions
*
* 03/12/08 - BG_100021138 - dadkinson@temenos.com
*            TTS0804706
*            Replace direct READs with F.READ calls
*
* 15/12/08 - CI_10059465 - dadkinson@temenos.com
*            Subroutine call failure when valuation routines run via service
*
* 21/01/09 - GLOBUS_CI_10060166
*            Routine compiled due to the changes in Common.
*
* 30/03/09 - GLOBUS_CI_10061758 - dgearing@temenos.com
*            Reversed mg contracts not being removed from sc.pos.asset
*            as pointer for remove is already at the end of the string
*            so needs a reset before it starts.
*
* 07/06/10 - TASK 51774
*            Routine compiled due to the changes in Common.
*
* 17/08/10 - Task 76263
*            Change the reads to Customer to use the Customer
*            Service api calls
*
* 01/07/10 - TASK 18655
*            Online Portfolio valuation and Buying Power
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
*********************************************************************
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.ASSET.TYPE
    $INSERT I_F.ASSET.BY.CATEG
    $INSERT I_F.CATEGORY
    $INSERT I_F.COMPANY
    $INSERT I_F.DATES
    $INSERT I_F.MG.PARAMETER
    $INSERT I_F.MG.MORTGAGE
    $INSERT I_F.MG.BALANCES
    $INSERT I_F.MG.TYPE.TEXT
    $INSERT I_F.SC.POS.ASSET
    $INSERT I_F.SUB.ASSET.TYPE
    $INSERT I_F.SEC.ACC.MASTER
    $INSERT I_SC.OL.VAL.SEC.COMMON
    $INSERT I_CustomerService_Language
    $INSERT I_BATCH.FILES

    OLD.K.SC.POS.ASSET = ''
    OLD.SEC.ACC = ''
    WRITE.ASSET = @FALSE
    ASSET.KEYS = ''
    MAT R.SC.POS.ASSET = ''
    DIM ASSET.MAT(ASSET.MAT.SIZE)
    SC.VAL.POSITIONS.ASSET.KEYS = ''
    RECORD.NO = 0
    DO.TXN.DELETE = @FALSE
    REV.FLAG = ''
    OLD.MARGIN.VAL = '' ; OLD.SEC.CCY = '' ; OLD.INT.AMT = ''
    IF RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL' THEN
        GOSUB SPLIT.ONLINE.VAL.ID ; *Split the incoming online valuation id in to portfolio id and transaction ids for processing
    END ELSE
        SEC.ACC.NO = ID.SEC.ACC.NO
    END
    USER.LNGG = LNGG

    OLD.COST.REF = ''
    OLD.MG.IDS = ''
    OLD.ESTIMATION = ''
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
*
*-------------------------------------------------------------
* READ MG.CUSTOMER.CONCAT.FILE TO EXTRACT MG.MORTGAGE RECORDS
*-------------------------------------------------------------
*
    IF SEC.ACC.NO = '' THEN   ;* End of Day
        SEC.ACC.MASTER.LIST = SEC.ACC.MASTER.ALL.LIST
        *
        MAT ASSET.MAT = ''
        LOOP
            REMOVE SEC.ACC.NO FROM SEC.ACC.MASTER.LIST SETTING MORE.SECS
        WHILE SEC.ACC.NO:MORE.SECS DO
            GOSUB DELETE.OLD.ASSET
        REPEAT
        *
        * Print statement has been removed for GB0003001
        SEC.ACC.MASTER.LIST = SEC.ACC.MASTER.LIST ;* reset pointer for remove
        MAT ASSET.MAT = ''

        LOOP
            READNEXT SEC.ACC.NO FROM 1 ELSE
                NULL
            END
        WHILE SEC.ACC.NO DO
            GOSUB PROCESS.DEPOSITS
        REPEAT
        *
    END ELSE
        MAT ASSET.MAT = ''
        IF (RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL') ELSE
            GOSUB DELETE.OLD.ASSET
        END
        GOSUB PROCESS.DEPOSITS
    END
    IF COMMIT.TXN THEN        ;* CI_10036556 S
        CALL JOURNAL.UPDATE(ID.SEC.ACC.NO)
    END   ;* CI_10036556 E
    LNGG = USER.LNGG

    RETURN          ;* Exit Program
*
*----------------
DELETE.OLD.ASSET:
*----------------
*
    IF NS.INSTALLED AND COB.IS.ON AND ONLINE.SESSION ELSE
        DEL.ARRAY = ''
        R.SC.VAL.POSITIONS = R.SC.VAL.POSITIONS ; * reset pointer for remove,
        *
        LOOP
            REMOVE K.SC.VAL.POSITIONS FROM R.SC.VAL.POSITIONS SETTING MORE.DELS
        WHILE K.SC.VAL.POSITIONS:MORE.DELS
            CALL F.READ(FN.SC.POS.ASSET,K.SC.VAL.POSITIONS,DYN.R.SC.POS.ASSET,F.SC.POS.ASSET,ETEXT)
            IF ETEXT = '' THEN
                MATPARSE R.SC.POS.ASSET FROM DYN.R.SC.POS.ASSET
                DONE.A.DELETE = @FALSE
                NO.FLDS = DCOUNT(DYN.R.SC.POS.ASSET,FM)
                IF DO.TXN.DELETE THEN
                    IF REV.FLAG THEN
                        LOCATE CONTRACT.NO IN R.SC.POS.ASSET(SC.PAS.SECURITY.NO)<1,1> SETTING POSN ELSE
                        END
                    END
                    SECURITY.LIST = R.SC.POS.ASSET(SC.PAS.SECURITY.NO)<1,POSN>
                    ESTIMATION.LIST = R.SC.POS.ASSET(SC.PAS.ESTIMATION)<1,POSN>
                    OLD.MARGIN.VAL = R.SC.POS.ASSET(SC.PAS.MARGIN.VALUE)<1,POSN>
                    COST.REF.CCY.LIST = R.SC.POS.ASSET(SC.PAS.COST.REF.CCY)<1,POSN>
                    OLD.SEC.CCY = R.SC.POS.ASSET(SC.PAS.SECURITY.CCY)<1,POSN>
                    OLD.INT.AMT = R.SC.POS.ASSET(SC.PAS.ACCRUED.INT)<1,POSN>
                END ELSE
                    SECURITY.LIST = R.SC.POS.ASSET(SC.PAS.SECURITY.NO)
                    ESTIMATION.LIST = R.SC.POS.ASSET(SC.PAS.ESTIMATION)
                    COST.REF.CCY.LIST = R.SC.POS.ASSET(SC.PAS.COST.REF.CCY)
                END
                LOOP
                    REMOVE K.SECURITY.NO FROM SECURITY.LIST SETTING MORE.SEC.NOS
                    REMOVE K.OLD.ESTMATION FROM ESTIMATION.LIST SETTING DUMMY
                    REMOVE K.COST.REF.CCY FROM COST.REF.CCY.LIST SETTING DUMMY
                WHILE K.SECURITY.NO:MORE.SEC.NOS
                    IF K.SECURITY.NO[1,2] = 'MG' THEN
                        GOSUB ADD.TO.OLD.ARR      ;* Add the deleted contract details to a save array
                        GOSUB DELETE.COLUMN       ;* Delete column of data from R.SC.POS.ASSET
                    END
                REPEAT
                IF (RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL') AND R.SC.POS.ASSET(SC.PAS.SECURITY.NO)<1,1> NE '' THEN
                    GOSUB WRITE.SC.POS.ASSET ; *Write SC.POS.ASSET record
                END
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
                                DYN.R.SC.POS.ASSET.REC = ''
                                CALL SC.CASH.FLOW.UPD(K.SC.VAL.POSITIONS,DYN.SC.POS.ASSET,'DEL')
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
                IF RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL' THEN
                    ETEXT = ''
                END ELSE
                    MSG = 'SC.POS.ASSET RECORD MISSING &':@FM:K.SC.VAL.POSITIONS
                    CALL TXT(MSG)
                    ETEXT = ''
                END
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
            REPEAT
        END
    END
*
    RETURN
*
*----------------
PROCESS.DEPOSITS:
*----------------

    CUST.NO = FIELD(SEC.ACC.NO,'-',1)
    USER.DEF.SEL.LIST = 'N'
    OUT.ID.LIST = ''
    IF (RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL') THEN
        R.MG.CUSTOMER = OVF.DATA
    END ELSE
        IF MG.USR.PORT.RTN1 THEN
            PORT.SUBR = MG.USR.PORT.RTN1    ;* Don't corrupt the original Common variable with an object pointer
            CALL @PORT.SUBR(SEC.ACC.NO,OUT.ID.LIST,'','')
        END
        IF OUT.ID.LIST THEN
            R.MG.CUSTOMER = OUT.ID.LIST
            USER.DEF.SEL.LIST = 'Y'
        END ELSE
            YERR = ''
            R.MG.CUSTOMER = ''
            CALL F.READ(FN.MG.CUSTOMER,CUST.NO,R.MG.CUSTOMER,F.MG.CUSTOMER,YERR)
            IF YERR NE '' THEN
                SECURITY.CUST = @FALSE
            END
        END
    END
    LOOP
        REMOVE CONTRACT.NO FROM R.MG.CUSTOMER SETTING MORE.CONS
        REV.FLAG = ''
        REV.FLAG = FIELD(CONTRACT.NO,'.',2)
        CONTRACT.NO = FIELD(CONTRACT.NO,'.',1)
        IF (RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL') AND CONTRACT.NO AND REV.FLAG THEN
            IF REV.FLAG THEN
                DO.TXN.DELETE = @TRUE
                R.SC.VAL.POSITIONS = SC.POS.ASSET.KEY
                GOSUB DELETE.OLD.ASSET
                GOSUB UPDATE.SAM.VAL.AMT.AND.MARG.AMT ; *To update Valuation amt and Margin Amt of the transaction to the portfolio in SEC.ACC.MASTER file
                CONTINUE
            END
        END
    WHILE CONTRACT.NO:MORE.CONS
        SECURITY.CUST = @TRUE
        *
        YERR = ''
        R.MORTGAGE = ''
        CALL F.READ(FN.MG.MORTGAGE,CONTRACT.NO,R.MORTGAGE,F.MG.MORTGAGE,YERR)
        IF YERR NE '' THEN
            IF (RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL') THEN
                SECURITY.CUST = @FALSE
            END ELSE
                E = 'MG.RTN.REC.NOT.FOUND.ON.FILE.F.MG.MORTGAGE':FM:CONTRACT.NO:VM:FN.MG.MORTGAGE
                GOSUB FATAL
            END
        END
        *
        IF USER.DEF.SEL.LIST = 'N' THEN
            MG.SEC.ACC.SUFF = R.MORTGAGE<MG.PORTFOLIO.NUMBER>
            MG.SEC.ACC.SUFF = FIELD(MG.SEC.ACC.SUFF,'-',2)
            DEP.CUST = R.MORTGAGE<MG.CUSTOMER>
            IF MG.SEC.ACC.SUFF EQ '' & DEFAULT.MG THEN
                CUST.ID = R.MORTGAGE<MG.CUSTOMER> ;* CI_10045618
                CALL SC.OL.VAL.PORT.SFX(CUST.ID,MG.SEC.ACC.SUFF)      ;* Get portfolio suffix from SEC.ACC.CUST list ; * CI_10046518
            END
        END ELSE
            DEP.CUST = FIELD(SEC.ACC.NO,'-',1)
            MG.SEC.ACC.SUFF = FIELD(SEC.ACC.NO,'-',2)
        END
        IF MG.SEC.ACC.SUFF EQ '' THEN
            GOTO GET.NEXT.REC
        END
        IF SEC.ACC.NO NE DEP.CUST:'-':MG.SEC.ACC.SUFF THEN
            SECURITY.CUST = @FALSE
        END
        customerKey = DEP.CUST
        customerLanguage = ''
        CALL CustomerService.getLanguage(customerKey,customerLanguage)
        LNGG = customerLanguage<Language.language>
        ETEXT = ''

        DEPOSIT.CCY = R.MORTGAGE<MG.CURRENCY>
        INTEREST.CCY = DEPOSIT.CCY
        INTEREST.RATE = MAXIMUM(R.MORTGAGE<MG.INTEREST.RATE>)         ;* CI_10050423 S/E
        MATURITY.DATE = R.MORTGAGE<MG.MATURITY.DATE>
        INTEREST.DATE = ''
        CATEGORY = R.MORTGAGE<MG.CATEGORY>
        GOSUB READ.MG.BALANCES
        IF INTEREST.AMT EQ '' THEN
            INTEREST.AMT = 0
        END
        IF INTEREST.DATE ELSE
            INTEREST.DATE = R.MORTGAGE<MG.VALUE.DATE>
        END
        VALUE.DATE = R.MORTGAGE<MG.VALUE.DATE>
        PRINCIPAL.AMT = PRIN.BALANCE * (-1)
        ESTIMATION.AMT = PRIN.BALANCE * (-1)
        ASSET.TYPE.CODE = MG.ASSET.TYPE.CODE
        ASSET.BY.CATEG.REC = ""
        ETEXT = ""
        CALL CACHE.READ('F.ASSET.BY.CATEG',CATEGORY,ASSET.BY.CATEG.REC,ETEXT)
        MARGIN.RATE = ''
        CATEG.ASSET.TYPE = ''
        CATEG.SUB.ASSET = ''
        IF ETEXT ELSE
            GOSUB TEST.SC.POS.ASSET.KEY
            MARGIN.RATE = ASSET.BY.CATEG.REC<SC.ABC.MARGIN.RATE>
        END

        IF MARGIN.RATE EQ '' THEN
            R.ASSET.TYPE = ''
            YERR = ''
            CALL CACHE.READ('F.ASSET.TYPE',ASSET.TYPE.CODE,R.ASSET.TYPE,YERR)
            MARGIN.RATE = R.ASSET.TYPE<SC.ASS.MARGIN.RATE>
        END
        *
        IF SECURITY.CUST THEN
            *
            SEC.ACC.NO = DEP.CUST:'-':MG.SEC.ACC.SUFF
            R.SEC.ACC.MASTER = ''
            YERR = ''
            CALL F.READ(FN.SEC.ACC.MASTER,SEC.ACC.NO,R.SEC.ACC.MASTER,F.SEC.ACC.MASTER,YERR)
            MARGIN.ALLOWED = R.SEC.ACC.MASTER<SC.SAM.MARGIN.ALLOWED>
            REF.CCY = R.SEC.ACC.MASTER<SC.SAM.REFERENCE.CURRENCY>
            IF R.MORTGAGE<MG.CONTRACT.STATUS> NE 'CUR' THEN
                ESTIMATION.AMT = 0
                GOSUB MG.MATURITY
                GOTO GET.NEXT.REC       ;* RECORD HAS MATURED.
            END
            *
            IF CATEG.ASSET.TYPE = '' OR CATEG.SUB.ASSET = '' THEN
                K.ASSET.TYPE = ASSET.TYPE.CODE
                K.SC.POS.ASSET = SEC.ACC.NO:'.':MG.SUB.ASSET.TYPE.CODE:'.':MG.ASSET.TYPE.CODE
            END ELSE
                K.SC.POS.ASSET = SEC.ACC.NO:'.':CATEG.SUB.ASSET:'.':CATEG.ASSET.TYPE
            END
            IF K.SC.POS.ASSET NE OLD.K.SC.POS.ASSET THEN
                NEW.ASSET = @FALSE
                LOCATE K.SC.POS.ASSET IN ASSET.KEYS<1,1> SETTING ASSET.NO ELSE
                    NEW.ASSET = @TRUE
                END
                IF NEW.ASSET THEN
                    ETEXT = ''
                    DYN.R.SC.POS.ASSET = ''
                    CALL F.READ('F.SC.POS.ASSET',K.SC.POS.ASSET,DYN.R.SC.POS.ASSET,F.SC.POS.ASSET,ETEXT)
                    IF ETEXT THEN
                        DYN.R.SC.POS.ASSET = '' ; ER = '' ; RETRY = ''
                    END
                    MATPARSE R.SC.POS.ASSET FROM DYN.R.SC.POS.ASSET
                END ELSE
                    MATPARSE R.SC.POS.ASSET FROM ASSET.MAT(ASSET.NO)
                END
            END
            GOSUB CALC.VALUATIONS
            GOSUB STORE.ASSETS
            OLD.K.SC.POS.ASSET = K.SC.POS.ASSET
            IF (RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL') THEN
                GOSUB UPDATE.SAM.VAL.AMT.AND.MARG.AMT ; *To update Valuation amt and Margin Amt of the transaction to the portfolio in SEC.ACC.MASTER file
            END
        END
        *
GET.NEXT.REC:
    REPEAT
    GOSUB WRITE.ASSETS
*
*---------------------------
* END OF JOB
*---------------------------
*
    RETURN          ;* To SC.OL.VAL.SEC
*
*---------------------
TEST.SC.POS.ASSET.KEY:
*---------------------
*
    CATEG.SUB.ASSET = ASSET.BY.CATEG.REC<SC.ABC.SUB.ASSET.TYPE>
    IF CATEG.SUB.ASSET THEN
        R.SUB.ASSET.TYPE = ''
        YERR = ''
        CALL CACHE.READ('F.SUB.ASSET.TYPE',CATEG.SUB.ASSET,R.SUB.ASSET.TYPE,YERR)
        CATEG.ASSET.TYPE = R.SUB.ASSET.TYPE<SC.CSG.ASSET.TYPE.CODE>
    END
*
    RETURN
*
*---------------
CALC.VALUATIONS:
*---------------
    LOCATE CONTRACT.NO IN OLD.MG.IDS<1> SETTING POSN THEN
        COST.REF.CCY = OLD.COST.REF<POSN>
    END ELSE
        IF REF.CCY = DEPOSIT.CCY THEN
            COST.REF.CCY = ESTIMATION.AMT
        END ELSE
            AMT1 = ESTIMATION.AMT
            CCY1 = DEPOSIT.CCY
            CCY2 = REF.CCY
            GOSUB EXCHANGE
            COST.REF.CCY = AMT2
        END
    END
*

    SHORT.NAME = ''
    DISP.INTEREST = INTEREST.RATE:" % "
    IF INTEREST.RATE THEN
        SHORT.NAME = DISP.INTEREST
    END ELSE
        SHORT.NAME = ''
    END
    MG.DESC = '' ; Y.CONTRACT.TYPE = ''
    Y.CONTRACT.TYPE = R.MORTGAGE<MG.CONTRACT.TYPE>
    CALL DBR('MG.TYPE.TEXT':FM:MG.TT.DESCRIPTION,Y.CONTRACT.TYPE,MG.DESC)
    SHORT.NAME := ' ':MG.DESC

    IF LEN(MATURITY.DATE) = 8 THEN
        MAT.DATE = ''
        CALL DIETER.DATE(MATURITY.DATE,MAT.DATE,'D2/E')
        VAL.DATE = ''
        CALL DIETER.DATE(VALUE.DATE,VAL.DATE,'D2/E')
        MAT.TXT = 'MAT'
        CALL TXT(MAT.TXT)
        SHORT.NAME := ' ':MAT.TXT:' ':MAT.DATE
    END

    FOUND = @TRUE
    LOCATE CONTRACT.NO IN R.SC.POS.ASSET(SC.PAS.SECURITY.NO)<1,1> BY 'AL' SETTING POSN ELSE
        FOUND = @FALSE
    END
    IF RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL' AND FOUND THEN
        DO.TXN.DELETE = @TRUE
        R.SC.VAL.POSITIONS = SC.POS.ASSET.KEY
        GOSUB DELETE.OLD.ASSET
        DO.TXN.DELETE = @FALSE
        GOSUB UPDATE.SAM.VAL.AMT.AND.MARG.AMT
        FOUND = @FALSE
    END
    IF NOT(FOUND) THEN
        INS CONTRACT.NO BEFORE R.SC.POS.ASSET(SC.PAS.SECURITY.NO)<1,POSN>
        INS TRIM(SHORT.NAME) BEFORE R.SC.POS.ASSET(SC.PAS.SHORT.NAME)<1,POSN>
        INS DEPOSIT.CCY BEFORE R.SC.POS.ASSET(SC.PAS.SECURITY.CCY)<1,POSN>
        CALL SC.FORMAT.CCY.AMT(DEPOSIT.CCY,PRINCIPAL.AMT)
        CALL SC.FORMAT.CCY.AMT(DEPOSIT.CCY,ESTIMATION.AMT)
        INS PRINCIPAL.AMT BEFORE R.SC.POS.ASSET(SC.PAS.NO.NOMINAL)<1,POSN>
        INS ESTIMATION.AMT BEFORE R.SC.POS.ASSET(SC.PAS.ESTIMATION)<1,POSN>
        INS PRINCIPAL.AMT BEFORE R.SC.POS.ASSET(SC.PAS.V.DATE.NOMINAL)<1,POSN>
        INS ESTIMATION.AMT BEFORE R.SC.POS.ASSET(SC.PAS.V.DT.ESTIMATION)<1,POSN>
        IF ESTIMATION.AMT THEN
            MARGIN.VALUE = CONTRACT.NO[1,2]:FM:CATEGORY:FM:ESTIMATION.AMT
            * SPA.ID is the SC.POS.ASSET ID, SEC.ID is passed as '' because
            * SECURITY.NUMBER is required only for SC module.
            SPA.ID = K.SC.POS.ASSET ; SEC.ID = ''
            MARGIN.VALUE:= FM:SPA.ID:FM:SEC.ID:FM:DEPOSIT.CCY
            CALL SC.CALCULATE.MARGIN(MARGIN.VALUE)
            MARGIN.AMT = MARGIN.VALUE<1>
            TOP.UP.AMT = MARGIN.VALUE<2>
            SELL.OUT.AMT = MARGIN.VALUE<3>
            EST.INCOME = ESTIMATION.AMT * (INTEREST.RATE / 100)
        END ELSE
            MARGIN.VALUE = 0
            TOP.UP.AMT = 0
            SELL.OUT.AMT = 0
            EST.INCOME = 0
        END
        CALL SC.FORMAT.CCY.AMT(DEPOSIT.CCY,MARGIN.AMT)
        CALL SC.FORMAT.CCY.AMT(DEPOSIT.CCY,TOP.UP.AMT)
        CALL SC.FORMAT.CCY.AMT(DEPOSIT.CCY,SELL.OUT.AMT)
        MARGIN.VALUE = MARGIN.AMT :FM: TOP.UP.AMT:FM: SELL.OUT.AMT
        IF MARGIN.ALLOWED = 'NONE' THEN
            INS 0 BEFORE R.SC.POS.ASSET(SC.PAS.MARGIN.VALUE)<1,POSN>
            INS 0 BEFORE R.SC.POS.ASSET(SC.PAS.TOP.UP.MARGIN.AMT)<1,POSN>
            INS 0 BEFORE R.SC.POS.ASSET(SC.PAS.SELL.OUT.MARGN.AMT)<1,POSN>
        END ELSE
            INS MARGIN.VALUE<1> BEFORE R.SC.POS.ASSET(SC.PAS.MARGIN.VALUE)<1,POSN>
            INS MARGIN.VALUE<2> BEFORE R.SC.POS.ASSET(SC.PAS.TOP.UP.MARGIN.AMT)<1,POSN>
            INS MARGIN.VALUE<3> BEFORE R.SC.POS.ASSET(SC.PAS.SELL.OUT.MARGN.AMT)<1,POSN>
        END
        INS MARGIN.VALUE<1> BEFORE R.SC.POS.ASSET(SC.PAS.V.DATE.MARGIN)<1,POSN>
        INS '' BEFORE R.SC.POS.ASSET(SC.PAS.V.DATE.COST)<1,POSN>
        INS INTEREST.AMT BEFORE R.SC.POS.ASSET(SC.PAS.ACCRUED.INT)<1,POSN>
        INS INTEREST.RATE BEFORE R.SC.POS.ASSET(SC.PAS.YIELD)<1,POSN>
        CALL SC.FORMAT.CCY.AMT(DEPOSIT.CCY,EST.INCOME)
        INS EST.INCOME BEFORE R.SC.POS.ASSET(SC.PAS.ESTIMTED.INCOME)<1,POSN>
        INS INTEREST.DATE BEFORE R.SC.POS.ASSET(SC.PAS.INTEREST.DATE)<1,POSN>
        INS MATURITY.DATE BEFORE R.SC.POS.ASSET(SC.PAS.NAME.DATE)<1,POSN>
        INS COST.REF.CCY BEFORE R.SC.POS.ASSET(SC.PAS.COST.REF.CCY)<1,POSN>
        INS "MG" BEFORE R.SC.POS.ASSET(SC.PAS.APPLICATION)<1,POSN>
    END

    RETURN
*
*------------
STORE.ASSETS:
*------------
*
    NEW.KEY = @FALSE
    LOCATE K.SC.POS.ASSET IN ASSET.KEYS<1,1> SETTING KEY.POS ELSE
        NEW.KEY = @TRUE
    END
    MATBUILD DYN.R.SC.POS.ASSET FROM R.SC.POS.ASSET
    IF NEW.KEY THEN
        RECORD.NO += 1
        ASSET.MAT(RECORD.NO) = DYN.R.SC.POS.ASSET
        ASSET.KEYS<1,RECORD.NO> = K.SC.POS.ASSET
    END ELSE
        ASSET.MAT(KEY.POS) = DYN.R.SC.POS.ASSET
    END

    RETURN
*
*------------
WRITE.ASSETS:
*------------
*
    WRITE.ASSET = @TRUE
    FOR X = 1 TO RECORD.NO
        DYN.R.SC.POS.ASSET = ASSET.MAT(X)
        K.ASSET = ASSET.KEYS<1,X>
        SEC.ACC.NO = FIELD(K.ASSET,'.',1)

        IF DYN.R.SC.POS.ASSET<SC.PAS.SECURITY.NO> NE '' THEN          ;* CONTRACT.NO
            IF MG.USR.PORT.RTN2 THEN
                PORT.SUBR = MG.USR.PORT.RTN2      ;* Don't corrupt the original Common variable with an object pointer
                CALL @PORT.SUBR(DYN.R.SC.POS.ASSET)
            END
            CALL F.WRITE(FN.SC.POS.ASSET,K.ASSET,DYN.R.SC.POS.ASSET)
            IF SOFT.PORTFOLIO THEN
                CALL SC.CASH.FLOW.UPD(K.ASSET,DYN.R.SC.POS.ASSET,'UPD')
            END
            IF NS.INSTALLED AND COB.IS.ON AND ONLINE.SESSION ELSE
                * CI_10030136 S
                LOCATE K.ASSET IN R.SC.VAL.POSITIONS<1> SETTING KEY.FOUND ELSE
                    INS K.ASSET BEFORE R.SC.VAL.POSITIONS<KEY.FOUND>
                END
                * CI_10030136 E
            END
        END
    NEXT X
    IF NOT(REV.FLAG) THEN
        GOSUB UPDATE.OV.SC.VAL.POSITIONS ; *Update SC.VAL.POSITIONS for online valuation
    END
    MAT ASSET.MAT = ''
    ASSET.KEYS = ''
    RECORD.NO = 0
*
    RETURN
*
*-----
FATAL:
*-----
*
    TEXT = E
    CALL FATAL.ERROR('SC.OL.VAL.MG')
    RETURN

*----------------
READ.MG.BALANCES:
*-----------------
    R.MG.BALANCES = ''
    Y.ERR = ''
    CALL F.READ(FN.MG.BALANCES,CONTRACT.NO,R.MG.BALANCES,F.MG.BALANCES,Y.ERR)
    IF NOT(Y.ERR) THEN
        INTEREST.DATE = R.MG.BALANCES<MG.BAL.START.INT.PERIOD>
        INTEREST.AMT = R.MG.BALANCES<MG.BAL.OTS.INTEREST> * -1
        PRIN.BALANCE = R.MG.BALANCES<MG.BAL.PRIN.BALANCE,1>
    END
    RETURN
*
*-------------
ADD.TO.OLD.ARR:
*-------------
* Add the deleted contract details to a save array
    IF OLD.MG.IDS = '' THEN
        OLD.MG.IDS = K.SECURITY.NO
        OLD.COST.REF = K.COST.REF.CCY
        OLD.ESTIMATION = K.OLD.ESTMATION
    END ELSE
        OLD.MG.IDS := FM:K.SECURITY.NO
        OLD.COST.REF := FM:K.COST.REF.CCY
        OLD.ESTIMATION := FM:K.OLD.ESTMATION
    END
    RETURN
*
*-------------
DELETE.COLUMN:
*-------------
* Delete column of data from R.SC.POS.ASSET
    LOCATE K.SECURITY.NO IN R.SC.POS.ASSET(SC.PAS.SECURITY.NO)<1,1> SETTING CNT THEN
        FOR COWNT = 1 TO NO.FLDS
            DEL R.SC.POS.ASSET(COWNT)<1,CNT>
        NEXT COWNT
        DONE.A.DELETE = @TRUE
    END

    RETURN
*-----------
MG.MATURITY:
*-----------
    LOCATE CONTRACT.NO IN OLD.MG.IDS<1> SETTING POSN THEN
        COST.REF.CCY = OLD.COST.REF<POSN>
        *
        IF REF.CCY = DEPOSIT.CCY ELSE
            AMT1 = ESTIMATION.AMT
            CCY1 = DEPOSIT.CCY
            CCY2 = REF.CCY
            GOSUB EXCHANGE
            CUR.COST.REF = AMT2
        END
    END
*
    RETURN
*------------
EXCHANGE:
*------------
*
    XCHANGE = '' ; RET.CODE = ''
    AMT2 = ''
    CALL EXCHRATE("1",CCY1,AMT1,CCY2,AMT2,'',XCHANGE,'','',RET.CODE)
    IF RET.CODE<2> THEN
        E = 'SC.RTN.RATE.OUT.TOL.3'
        GOSUB FATAL
    END
    IF ETEXT THEN
        E = ETEXT
        GOSUB FATAL
    END
*
    RETURN

**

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

    IF REV.FLAG OR DO.TXN.DELETE THEN
        R.SEC.ACC.MASTER = ''
        YERR = ''
        CALL F.READ(FN.SEC.ACC.MASTER,SEC.ACC.NO,R.SEC.ACC.MASTER,F.SEC.ACC.MASTER,YERR)
        REF.CCY = R.SEC.ACC.MASTER<SC.SAM.REFERENCE.CURRENCY>
        ESTIMATEAMT = ESTIMATION.LIST + OLD.INT.AMT
        MARGINVAL = OLD.MARGIN.VAL
        IF OLD.SEC.CCY NE REF.CCY THEN
            CCY1 = OLD.SEC.CCY
            GOSUB GET.VAL.AMT.AND.MARG.AMT.REF.CCY  ; *Get Valuation Amt and Margin Value in referency ccy set in SAM
            R.SEC.ACC.MASTER<SC.SAM.VALUATION.AMT> -= ESTIMATEAMT
            R.SEC.ACC.MASTER<SC.SAM.MARGIN.VALUE> -= MARGINVAL
        END ELSE
            R.SEC.ACC.MASTER<SC.SAM.VALUATION.AMT> -= ESTIMATEAMT
            R.SEC.ACC.MASTER<SC.SAM.MARGIN.VALUE> -= MARGINVAL
        END
    END ELSE
        ESTIMATEAMT = ESTIMATION.AMT + INTEREST.AMT
        MARGINVAL = MARGIN.VALUE<1>
        IF DEPOSIT.CCY NE REF.CCY THEN
            CCY1 = DEPOSIT.CCY
            GOSUB GET.VAL.AMT.AND.MARG.AMT.REF.CCY ; *Get Valuation Amt and Margin Value in referency ccy set in SAM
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

*** <region name= GET.VAL.AMT.AND.MARG.AMT.REF.CCY >
GET.VAL.AMT.AND.MARG.AMT.REF.CCY:
*** <desc>Get Valuation Amt and Margin Value in referency ccy set in SAM </desc>


    AMT1 = ESTIMATEAMT
    IF AMT1 NE '' THEN
        GOSUB CALC.EXCHANGE ; *Calculate exchange rate
        ESTIMATEAMT = AMT2
    END
    AMT1 = ''
    AMT1 = MARGINVAL
    IF AMT1 NE '' THEN
        GOSUB CALC.EXCHANGE ; *Calculate exchange rate
        MARGINVAL = AMT2
    END
    RETURN
*** </region>


*-----------------------------------------------------------------------------

*** <region name= GOSUB CALC.EXCHANGE>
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
*** <desc>Write SC.POS.ASSET record </desc>

    MATBUILD DYN.R.SC.POS.ASSET FROM R.SC.POS.ASSET
    CALL F.WRITE(FN.SC.POS.ASSET,K.SC.VAL.POSITIONS,DYN.R.SC.POS.ASSET)

    RETURN
*** </region>

    END

