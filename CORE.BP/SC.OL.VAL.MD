* Version 13 31/05/01  GLOBUS Release No. G12.0.00 22/06/01
*-----------------------------------------------------------------------------
* <Rating>2734</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE SC.OL.VAL.MD(ID.SEC.ACC.NO)
******************************************************************************
* PIF GB9300508; This routine was written to include Miscellaneous Deals
* in the Portfolio Valuation System (pete 02.04.93).
*
* 30/09/98 - GB9801177
*            Change calculation for margin value with regard to assets and
*            liabilities (i.e. include assets and ignore liabilities - parameter
*            driven)
*
* GB0001159 - 08/05/2000
*             SC.POS.ASSET and I_F.SC.POS.ASSET had different field
*             names for four fields.Hence the field names are changed.
*             The new field names for the following old field names
*             SC.PAS.ACCRUED.INTEREST,SC.PAS.ESTIMATED.INCOME
*             SC.PAS.UNREAL.MKT.TDATE,SC.PAS.UNREAL.CCY.TDATE
*             are SC.PAS.ACCRUED.INT,SC.PAS.ESTIMTED.INCOME,
*             SC.PAS.UNREAL.MKT.YTD and SC.PAS.UNREAL.CCY.YTD,
*             respectively.
*
* 27/11/00 - GB0003001
*            Print statements has been removed so as to make batch
*            como more manageable
*
* 15/02/02 - GLOBUS_EN_10000433
*            To invoke the User Exits entered in SC.PARAMETER
*
* 01/10/02 - EN_10001344
*            MARGIN.VALUE is set to  zero if MARGIN.ALLOWED is 'NONE'
*            in SEC.ACC.MASTER.
*
* 15/02/03 - CI_10006851
*            The enquires SC.VAL.COST,SC.VAL.MARGIN,SC.VAL.MARKET not
*            showing proper results for MD.
*
* 17/03/03 - GLOBUS_CI_10007913
*            Re-write to make it faster
*
* 21/04/03 - CI_10008431
*            Calculation of ESTIMATION field for MD Deals with
*            Category type - CA should be changed.
*
* 14/07/03 - BG_100004794
*            Bug fix for SC.CUSTOMER.MARGIN. Added two more arguments while
*            calling SC.CALCULATE.MARGIN, to get the MARGIN.RATE if any set
*            in SC.CUSTOMER.MARGIN Application.
*
* 18/12/03 - CI_10014084
*            Changes done for broken period management fees calculation
*
* 17/02/04 - CI_10017438
*            SC.POS.ASSET whole record should be passed for
*            creating SC.POS.ASSET.ZERO.POS.
*
* 02/04/04 - CI_10018689
*            Reversal of  CI_10014084/7524
*
* 29/07/04 - BG_100007017
*            Replacing F.READs with CACHE.READ.
*
* 12/11/04 - CI_10024680
*            Extracted for compilation purposes.
*
* 05/01/05 - EN_10002382
*            SC Phase I non stop processing.
*
* 27/01/05 - BG_100007968
*            Bug fixes for non stop processing phase I.

* 12/05/05 - CI_10030136
*            Performance changes.
*
* 16/07/05 - CI_10032380
*            Problem with REMOVE.
* 10/08/05 - CI_10033291
*             Nonnumeric data when numeric required.  Zero used
* 29/11/05 - CI_10036556
*            Do not call journal update when SC.OL.VAL.SEC gets called from
*            application SEC.TRADE and SECURITY.TRANSFER.
*
* 08/01/07 - GLOBUS_CI_10046518
*            replace internal code to get sam from SEC.ACC.CUST with a new
*            external subroutine so that it can be called from all the other
*            sc.ol.val... routines. This is so that closed portfolios can be
*            excluded from valuations.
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
* 07/06/10 - TASK 51774
*            Routine compiled due to the changes in Common.
*
* 01/07/10 - TASK 18655
*            Online Portfolio valuation and Buying Power
*
* 15/09/10 - TASK 86931
*            When MD deal is liquidated (i.e., the Maturity date is crossed),
*            system still shows the MD related information in the SC.VAL.COST enquiry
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
    $INSERT I_F.MD.DEAL
    $INSERT I_F.MD.PARAMETER
    $INSERT I_F.SC.POS.ASSET
    $INSERT I_F.SUB.ASSET.TYPE
    $INSERT I_F.SEC.ACC.MASTER          ;* EN_10001344 S/E
    $INSERT I_SC.OL.VAL.SEC.COMMON      ;* CI_10007913
    $INSERT I_CustomerService_Language
    $INSERT I_BATCH.FILES

    OLD.K.SC.POS.ASSET = ''
    OLD.SEC.ACC = ''
    WRITE.ASSET = @FALSE
    ASSET.KEYS = ''
    MAT R.SC.POS.ASSET = ''   ;* CI_10007913
    DIM ASSET.MAT(ASSET.MAT.SIZE)       ;* CI_10007913
    SC.VAL.POSITIONS.ASSET.KEYS = ''
    RECORD.NO = 0
    DO.TXN.DELETE = @FALSE
    REV.FLAG = ''
    OLD.EST.VAL = ''; OLD.MARG.VAL = '' ; OLD.SEC.CCY = ''
    IF RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL' THEN
        GOSUB SPLIT.ONLINE.VAL.ID ; *Split the incoming online valuation id in to portfolio id and transaction ids for processing
    END ELSE
        SEC.ACC.NO = ID.SEC.ACC.NO
    END
    USER.LNGG = LNGG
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
* READ MD.CUSTOMER.CONCAT.FILE TO EXTRACT MD.DEAL RECORDS
*-------------------------------------------------------------
*
    IF SEC.ACC.NO = '' THEN   ;* End of Day
        SEC.ACC.MASTER.LIST = SEC.ACC.MASTER.ALL.LIST       ;* CI_10007913 s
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
        IF RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL' ELSE
            GOSUB DELETE.OLD.ASSET
        END
        GOSUB PROCESS.DEPOSITS
    END
    IF COMMIT.TXN THEN        ;* CI_10036556 S
        CALL JOURNAL.UPDATE(ID.SEC.ACC.NO)        ;* CI_10007913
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
        *
        GOSUB RESET.POINTER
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
                    ACC.LIST = R.SC.POS.ASSET(SC.PAS.SECURITY.NO)<1,POSN>
                    OLD.EST.VAL = R.SC.POS.ASSET(SC.PAS.ESTIMATION)<1,POSN>
                    OLD.MARG.VAL =  R.SC.POS.ASSET(SC.PAS.MARGIN.VALUE)<1,POSN>
                    OLD.SEC.CCY = R.SC.POS.ASSET(SC.PAS.SECURITY.CCY)<1,POSN>
                END ELSE
                    ACC.LIST = R.SC.POS.ASSET(SC.PAS.SECURITY.NO)
                END
                LOOP
                    REMOVE K.SECURITY.NO FROM ACC.LIST SETTING MORE.SEC.NOS
                WHILE K.SECURITY.NO:MORE.SEC.NOS
                    IF K.SECURITY.NO[1,2] = 'MD' THEN
                        LOCATE K.SECURITY.NO IN R.SC.POS.ASSET(SC.PAS.SECURITY.NO)<1,1> SETTING CNT THEN
                            * CI_10018689 S
                            FOR COWNT = 1 TO NO.FLDS
                                DEL R.SC.POS.ASSET(COWNT)<1,CNT>
                            NEXT COWNT
                            * CI_10018689 E
                            DONE.A.DELETE = @TRUE
                            IF (RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL') AND R.SC.POS.ASSET(SC.PAS.SECURITY.NO)<1,1> NE '' THEN
                                GOSUB WRITE.SC.POS.ASSET ; *Write SC.POS.ASSET record
                            END
                        END
                    END
                REPEAT
                IF DO.TXN.DELETE AND REV.FLAG AND R.SC.POS.ASSET(SC.PAS.SECURITY.NO)<1,1> EQ '' THEN
                    CALL F.DELETE(FN.SC.POS.ASSET,K.SC.VAL.POSITIONS)
                    VAL.ERR = ''
                    R.SC.VAL.POS = ''
                    RETRY = '' ; VAL.KEY = ''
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
                IF RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL' ELSE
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
                MSG = 'SC.POS.ASSET RECORD MISSING &':@FM:K.SC.VAL.POSITIONS
                CALL TXT(MSG)
                CRT MSG
                ETEXT = ''
            END
        REPEAT
        *
        IF RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL' ELSE
            LOOP
                REMOVE K.SC.VAL.POSITIONS FROM DEL.ARRAY SETTING MORE.DELS
            WHILE K.SC.VAL.POSITIONS:MORE.DELS
                * CI_10030136 S
                LOCATE K.SC.VAL.POSITIONS IN R.SC.VAL.POSITIONS<1> SETTING KEY.FOUND THEN
                    DEL R.SC.VAL.POSITIONS<KEY.FOUND>
                END
                * CI_10030136 E
            REPEAT      ;* CI_10007913 e
        END
        *
    END

    RETURN
*
*----------------
PROCESS.DEPOSITS:
*----------------
*
    CUST.NO = FIELD(SEC.ACC.NO,'-',1)

    USER.DEF.SEL.LIST = 'N'
    OUT.ID.LIST = ''
    IF RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL' THEN
        R.MD.CUSTOMER = OVF.DATA
    END ELSE
        IF MD.USR.PORT.RTN1 THEN
            PORT.SUBR = MD.USR.PORT.RTN1    ;* Don't corrupt the original Common variable with an object pointer
            CALL @PORT.SUBR(SEC.ACC.NO,OUT.ID.LIST,'','')
        END
        IF OUT.ID.LIST THEN
            R.MD.CUSTOMER = OUT.ID.LIST
            USER.DEF.SEL.LIST = 'Y'
        END ELSE
            YERR = ''
            R.MD.CUSTOMER = ''
            CALL F.READ(FN.MD.CUSTOMER,CUST.NO,R.MD.CUSTOMER,F.MD.CUSTOMER,YERR)
            IF YERR NE '' THEN
                SECURITY.CUST = @FALSE
            END
        END
    END

    LOOP  ;* CI_10007913 s
        REMOVE CONTRACT.NO FROM R.MD.CUSTOMER SETTING MORE.CONS
        REV.FLAG = ''
        REV.FLAG = FIELD(CONTRACT.NO,'.',2)
        CONTRACT.NO = FIELD(CONTRACT.NO,'.',1)
        IF RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL' AND CONTRACT.NO AND REV.FLAG THEN
            DO.TXN.DELETE = @TRUE
            R.SC.VAL.POSITIONS = SC.POS.ASSET.KEY
            GOSUB DELETE.OLD.ASSET
            GOSUB UPDATE.SAM.VAL.AMT.AND.MARG.AMT ; *To update Valuation amt and Margin Amt of the transaction to the portfolio in SEC.ACC.MASTER file
            CONTINUE
        END
    WHILE CONTRACT.NO:MORE.CONS         ;* CI_10007913 e

        IF COB.IS.ON AND NS.INSTALLED THEN
            IF NOT(ONLINE.SESSION) THEN
                AFTER.COB.TXN = 0
                TXN.ID = CONTRACT.NO
                CALL NS.CONTRACT.CHECK(TXN.ID,AFTER.COB.TXN)
                IF AFTER.COB.TXN THEN
                    CONTINUE
                END
            END
        END

        SECURITY.CUST = @TRUE
        *
        YERR = ''
        R.MD.DEAL = ''
        CALL F.READ(FN.MD.DEAL,CONTRACT.NO,R.MD.DEAL,F.MD.DEAL,YERR)
        IF YERR NE '' THEN
            IF (RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL')  THEN
                SECURITY.CUST = @FALSE
            END ELSE
                E = 'MD.RTN.REC.NOT.FOUND.ON.FILE.F.MD.DEAL':FM:CONTRACT.NO:VM:FN.MD.DEAL
                GOSUB FATAL
            END
        END
        *
        IF R.MD.DEAL<MD.DEA.STATUS> = 'LIQ' THEN
            CONTINUE
        END
        IF USER.DEF.SEL.LIST = 'N' THEN ;* GLOBUS_EN_10000433
            MD.SEC.ACC.SUFF = R.MD.DEAL<MD.DEA.PORTFOLIO.NO>
            DEP.CUST = R.MD.DEAL<MD.DEA.CUSTOMER>
            IF MD.SEC.ACC.SUFF EQ '' & DEFAULT.MD THEN
                CUST.ID = R.MD.DEAL<MD.DEA.CUSTOMER>        ;* CI_10046518
                CALL SC.OL.VAL.PORT.SFX(CUST.ID,MD.SEC.ACC.SUFF)      ;* Get portfolio suffix from SEC.ACC.CUST list ; * CI_10046518
            END
        END ELSE
            DEP.CUST = FIELD(SEC.ACC.NO,'-',1)
            MD.SEC.ACC.SUFF = FIELD(SEC.ACC.NO,'-',2)
        END

        IF SEC.ACC.NO NE DEP.CUST:'-':MD.SEC.ACC.SUFF THEN
            SECURITY.CUST = @FALSE
        END

        OLD.ETEXT = ETEXT
        customerKey = DEP.CUST
        customerLanguage = ''
        CALL CustomerService.getLanguage(customerKey,customerLanguage)
        LNGG = customerLanguage<Language.language>
        ETEXT = OLD.ETEXT

        DEPOSIT.CCY = R.MD.DEAL<MD.DEA.CURRENCY>
        INTEREST.RATE = 0     ;* CI_10007913
        MATURITY.DATE = R.MD.DEAL<MD.DEA.MATURITY.DATE>
        VALUE.DATE = R.MD.DEAL<MD.DEA.VALUE.DATE>
        PRINCIPAL.AMT = R.MD.DEAL<MD.DEA.PRINCIPAL.AMOUNT>
        ESTIMATION.AMT = R.MD.DEAL<MD.DEA.PRINCIPAL.AMOUNT>
        INTEREST.DATE = ''
        CATEGORY = R.MD.DEAL<MD.DEA.CATEGORY>
        ASSET.LIAB = R.MD.DEAL<MD.DEA.CONTRACT.TYPE>[2,1]
        IF ASSET.LIAB = 'A' THEN        ;* CI_10006851
            REVERSE.SIGN = '-1'
        END ELSE
            REVERSE.SIGN = '1'
        END
        PRINCIPAL.AMT = PRINCIPAL.AMT * REVERSE.SIGN
        ESTIMATION.AMT = PRINCIPAL.AMT  ;* CI_10008431
        ASSET.TYPE.CODE = MD.ASSET.TYPE.CODE
        *
        ASSET.BY.CATEG.REC = ""
        ETEXT = ""
        CALL CACHE.READ(FN.ASSET.BY.CATEG,CATEGORY,ASSET.BY.CATEG.REC,ETEXT)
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
            CALL CACHE.READ(FN.ASSET.TYPE,ASSET.TYPE.CODE,R.ASSET.TYPE,YERR)
            MARGIN.RATE = R.ASSET.TYPE<SC.ASS.MARGIN.RATE>
        END
        *
        IF SECURITY.CUST THEN
            *
            SEC.ACC.NO = DEP.CUST:'-':MD.SEC.ACC.SUFF
            R.SEC.ACC.MASTER = ''       ;* CI_10007913 s
            YERR = ''
            CALL F.READ(FN.SEC.ACC.MASTER,SEC.ACC.NO,R.SEC.ACC.MASTER,F.SEC.ACC.MASTER,YERR)
            MARGIN.ALLOWED = R.SEC.ACC.MASTER<SC.SAM.MARGIN.ALLOWED>  ;* CI_10007913 e
            *
            IF CATEG.ASSET.TYPE = '' OR CATEG.SUB.ASSET = '' THEN
                K.ASSET.TYPE = ASSET.TYPE.CODE
                K.SC.POS.ASSET = SEC.ACC.NO:'.':MD.SUB.ASSET.TYPE.CODE:'.':MD.ASSET.TYPE.CODE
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
                    DYN.R.SC.POS.ASSET = ''       ;* CI_10007913 s
                    CALL F.READ(FN.SC.POS.ASSET,K.SC.POS.ASSET,DYN.R.SC.POS.ASSET,F.SC.POS.ASSET,ETEXT)
                    IF ETEXT THEN
                        DYN.R.SC.POS.ASSET = '' ; ER = '' ; RETRY = ''
                    END
                    MATPARSE R.SC.POS.ASSET FROM DYN.R.SC.POS.ASSET
                END ELSE
                    MATPARSE R.SC.POS.ASSET FROM ASSET.MAT(ASSET.NO)  ;* CI_10007913 e
                END
            END
            GOSUB CALC.VALUATIONS
            GOSUB STORE.ASSETS
            OLD.K.SC.POS.ASSET = K.SC.POS.ASSET
            IF RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL' THEN
                GOSUB UPDATE.SAM.VAL.AMT.AND.MARG.AMT ; *To update Valuation amt and Margin Amt of the transaction to the portfolio in SEC.ACC.MASTER file
            END
        END
        *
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
        R.SUB.ASSET.TYPE = '' ;* CI_10007913 s
        YERR = ''
        CALL CACHE.READ(FN.SUB.ASSET.TYPE,CATEG.SUB.ASSET,R.SUB.ASSET.TYPE,YERR)
        CATEG.ASSET.TYPE = R.SUB.ASSET.TYPE<SC.CSG.ASSET.TYPE.CODE>   ;* CI_10007913 e
    END
*
    RETURN
*
*---------------
CALC.VALUATIONS:
*---------------
*
    SHORT.NAME = ''
    CONT.TYPE = ''  ;* CI_10006851 +
    IF R.MD.DEAL<MD.DEA.CONTRACT.TYPE>[2,1] EQ 'L' THEN
        CONT.TYPE = R.MD.DEAL<MD.DEA.CONTRACT.TYPE>[1,1]:'A'
    END ELSE
        CONT.TYPE = R.MD.DEAL<MD.DEA.CONTRACT.TYPE>[1,1]:'L'
    END
    LOCATE CONT.TYPE IN R.MD.PARAMETER<MD.PAR.CONTRACT.TYPE,1> SETTING POSN THEN          ;* CI_10006851 -
        SHORT.NAME = R.MD.PARAMETER<MD.PAR.DESCRIPT,POSN>
    END
    IF LEN(MATURITY.DATE) = 8 THEN
        MAT.DATE = ''
        CALL DIETER.DATE(MATURITY.DATE,MAT.DATE,'D2/E')
        MATURING = 'MATURING'
        CALL TXT(MATURING)
        SHORT.NAME := ' - ':MATURING:' ':MAT.DATE
    END ELSE
        DAYN = 'DAYS NOTICE'
        CALL TXT(DAYN)
        SHORT.NAME := ' - ':FMT(MATURITY.DATE:' ':DAYN,'20L')
    END
*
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
        INS PRINCIPAL.AMT BEFORE R.SC.POS.ASSET(SC.PAS.NO.NOMINAL)<1,POSN>
        INS ESTIMATION.AMT BEFORE R.SC.POS.ASSET(SC.PAS.ESTIMATION)<1,POSN>
        INS PRINCIPAL.AMT BEFORE R.SC.POS.ASSET(SC.PAS.V.DATE.NOMINAL)<1,POSN>
        INS ESTIMATION.AMT BEFORE R.SC.POS.ASSET(SC.PAS.V.DT.ESTIMATION)<1,POSN>
        IF ESTIMATION.AMT THEN
            * GB9801177 +
            MARGIN.VALUE = 'MD':FM:CATEGORY:FM:ESTIMATION.AMT
            * BG_100004794 S
            * SPA.ID is the SC.POS.ASSET ID, SEC.ID is passed as '' because
            * SECURITY.NUMBER is required only for SC module.
            SPA.ID = K.SC.POS.ASSET ; SEC.ID = ''
            MARGIN.VALUE:= FM:SPA.ID:FM:SEC.ID:FM:DEPOSIT.CCY
            * BG_100004794 - E
            CALL SC.CALCULATE.MARGIN(MARGIN.VALUE)
            MARGIN.AMT = MARGIN.VALUE<1>
            TOP.UP.AMT = MARGIN.VALUE<2>
            SELL.OUT.AMT = MARGIN.VALUE<3>
            * GB9801177 -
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
        * EN_10001344 S
        IF MARGIN.ALLOWED = 'NONE' THEN
            INS 0 BEFORE R.SC.POS.ASSET(SC.PAS.MARGIN.VALUE)<1,POSN>
            INS 0 BEFORE R.SC.POS.ASSET(SC.PAS.TOP.UP.MARGIN.AMT)<1,POSN>
            INS 0 BEFORE R.SC.POS.ASSET(SC.PAS.SELL.OUT.MARGN.AMT)<1,POSN>
        END ELSE    ;* EN_10001344 E
            INS MARGIN.VALUE<1> BEFORE R.SC.POS.ASSET(SC.PAS.MARGIN.VALUE)<1,POSN>
            INS MARGIN.VALUE<2> BEFORE R.SC.POS.ASSET(SC.PAS.TOP.UP.MARGIN.AMT)<1,POSN>
            INS MARGIN.VALUE<3> BEFORE R.SC.POS.ASSET(SC.PAS.SELL.OUT.MARGN.AMT)<1,POSN>
        END         ;* EN_10001344 S/E
        INS MARGIN.VALUE<1> BEFORE R.SC.POS.ASSET(SC.PAS.V.DATE.MARGIN)<1,POSN>
        INS '' BEFORE R.SC.POS.ASSET(SC.PAS.V.DATE.COST)<1,POSN>
        INTEREST.AMT = ''
        INS INTEREST.AMT BEFORE R.SC.POS.ASSET(SC.PAS.ACCRUED.INT)<1,POSN>
        INS INTEREST.RATE BEFORE R.SC.POS.ASSET(SC.PAS.YIELD)<1,POSN>
        CALL SC.FORMAT.CCY.AMT(DEPOSIT.CCY,EST.INCOME)
        INS EST.INCOME BEFORE R.SC.POS.ASSET(SC.PAS.ESTIMTED.INCOME)<1,POSN>
        INS INTEREST.DATE BEFORE R.SC.POS.ASSET(SC.PAS.INTEREST.DATE)<1,POSN>
        INS MATURITY.DATE BEFORE R.SC.POS.ASSET(SC.PAS.NAME.DATE)<1,POSN>
        INS "MD" BEFORE R.SC.POS.ASSET(SC.PAS.APPLICATION)<1,POSN>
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
    MATBUILD DYN.R.SC.POS.ASSET FROM R.SC.POS.ASSET         ;* CI_10007913 s
    IF NEW.KEY THEN
        RECORD.NO += 1
        ASSET.MAT(RECORD.NO) = DYN.R.SC.POS.ASSET
        ASSET.KEYS<1,RECORD.NO> = K.SC.POS.ASSET
    END ELSE
        ASSET.MAT(KEY.POS) = DYN.R.SC.POS.ASSET   ;* CI_10007913 e
    END

    RETURN
*
*------------
WRITE.ASSETS:
*------------
*
    WRITE.ASSET = @TRUE
    FOR X = 1 TO RECORD.NO
        DYN.R.SC.POS.ASSET = ASSET.MAT(X)         ;* CI_10007913 s
        K.ASSET = ASSET.KEYS<1,X>
        SEC.ACC.NO = FIELD(K.ASSET,'.',1)

        IF DYN.R.SC.POS.ASSET<SC.PAS.SECURITY.NO> NE '' THEN          ;* CONTRACT.NO
            IF MD.USR.PORT.RTN2 NE '' THEN        ;* CI_10033291 S/E
                PORT.SUBR = MD.USR.PORT.RTN2      ;* Don't corrupt the original Common variable with an object pointer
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

**************
RESET.POINTER:
**************
    R.SC.VAL.POSITIONS = R.SC.VAL.POSITIONS

    RETURN

*
*-----
FATAL:
*-----
*
    TEXT = E
    CALL FATAL.ERROR('SC.OL.VAL.MD')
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

    R.SEC.ACC.MASTER = ''
    YERR = ''
    CALL F.READ(FN.SEC.ACC.MASTER,SEC.ACC.NO,R.SEC.ACC.MASTER,F.SEC.ACC.MASTER,YERR)
    REF.CCY = R.SEC.ACC.MASTER<SC.SAM.REFERENCE.CURRENCY>
    IF DO.TXN.DELETE OR REV.FLAG THEN
        R.SEC.ACC.MASTER = ''
        YERR = ''
        CALL F.READ(FN.SEC.ACC.MASTER,SEC.ACC.NO,R.SEC.ACC.MASTER,F.SEC.ACC.MASTER,YERR)
        REF.CCY = R.SEC.ACC.MASTER<SC.SAM.REFERENCE.CURRENCY>
        ESTIMATEAMT = OLD.EST.VAL
        MARGINVAL = OLD.MARG.VAL
        IF OLD.SEC.CCY NE REF.CCY THEN
            CCY1 = OLD.SEC.CCY
            GOSUB GET.VAL.AMT.AND.MARG.AMT.REF.CCY ; *Get Valuation Amt and Margin Value in referency ccy set in SAM
            R.SEC.ACC.MASTER<SC.SAM.VALUATION.AMT> -= ESTIMATEAMT
            R.SEC.ACC.MASTER<SC.SAM.MARGIN.VALUE> -= MARGINVAL
        END ELSE
            R.SEC.ACC.MASTER<SC.SAM.VALUATION.AMT> -= ESTIMATEAMT
            R.SEC.ACC.MASTER<SC.SAM.MARGIN.VALUE> -= MARGINVAL
        END
    END ELSE
        ESTIMATEAMT = ESTIMATION.AMT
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

*** <region name= GET.VAL.AMT.AND.MARG.AMT.REF.CCY>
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
*** <desc>Write SC.POS.ASSET record </desc>

    MATBUILD DYN.R.SC.POS.ASSET FROM R.SC.POS.ASSET
    CALL F.WRITE(FN.SC.POS.ASSET,K.SC.VAL.POSITIONS,DYN.R.SC.POS.ASSET)

    RETURN
*** </region>

    END

