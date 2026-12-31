* Version 49 07/06/01  GLOBUS Release No. G12.0.00 29/06/01
*-----------------------------------------------------------------------------
* <Rating>4059</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE SC.OL.VAL.FX(ID.SEC.ACC.NO)
*** <region name= Modification History>
*** <desc>Modification History </desc>
*-----------------------------------------------------------------------------
* PIF GB9300545; Multiply COUNT.RECS by four in dimensioning of ASSET.MAT.
*                (Pete 13.04.93).
*
* PIF GB9300420; Fixed problem where forward ALL.CCYS.DIFFER transactions
*                were using the wrong BASE.CURR (pete 23.03.93).
*
* PIF GB9300180; Now produces narrative in CUSTOMER language.
*                Also fixed bug of BASE CURRENCY being set to a currency
*                other than the two currencies involved in the call to
*                EXCHRATE (pete 02.02.93).
*
* PIF GB9200765; Test for Account Category on ASSET.BY.CATEG and change
*                SC.POS.ASSET key to use corresponding ASSET.TYPE and
*                SUB.ASSET type if present. (pete 18.08.92)
*
* PIF GB9401001; If a Forex deal falls within the spot period report
*                it as spot.
* 26/02/97 - GB9700237
*            Ignore deals which have already posted entries *
*
* 25/09/97 - GB9500180
*            Some fields from FX.PARAMETERS have been shifted to a
*            new file FX.TRANSACTION.TYPE. Any reference to these
*            fields now needs to be updated to this new file.
*
* 30/09/98 - GB9801177
*            Change calculation for margin value with regard to assets and
*            liabilities (i.e. include assets and ignore liabilities - parameter
*            driven)
*
* 25/01/99 - GB9900087
*            Retain the pre conv cost price for info.
*
* 08/11/99 - GB9900877
*            Changes has been done to release file record lock.
*
* GB0001158 - 08/05/2000
*             SC.POS.ASSET and I_F.SC.POS.ASSET had different field
*             names for four fields.Hence the field names are changed.
*             The new field names for the following old field names
*             SC.PAS.ACCRUED.INTEREST,SC.PAS.ESTIMATED.INCOME
*             SC.PAS.UNREAL.MKT.TDATE,SC.PAS.UNREAL.CCY.TDATE
*             are SC.PAS.ACCRUED.INT,SC.PAS.ESTIMTED.INCOME,
*             SC.PAS.UNREAL.MKT.YTD and SC.PAS.UNREAL.CCY.YTD,
*             respectively.
*
* 30/11/00 - GB0002260
*            Fields COST and MARKET are truncated to 4 decimals. Here
*            formated these to 6 or 9 decimals to hold depending upon
*            whether extended precision is enbled or not in SPF
*
* 18/12/00 - GB0003001
*            Print statements has been removed so as to make batch
*            como more manageable.

* 15/02/02 - GLOBUS_EN_10000433
*            To invoke the User Exits entered in SC.PARAMETER
*
* 01/10/02 - EN_10001344
*            MARGIN.VALUE is set to  zero if MARGIN.ALLOWED is 'NONE'
*            in SEC.ACC.MASTER.
*
* 14/03/03 - GLOBUS_CI_10007913
*            Rewrite to make it faster
*
* 14/07/03 - BG_100004794
*            Bug fix for SC.CUSTOMER.MARGIN. Added two more arguments while
*            calling SC.CALCULATE.MARGIN, to get the MARGIN.RATE if any set
*            in SC.CUSTOMER.MARGIN Application.
*
* 18/12/03 - CI_10014084
*            Changes done for broken period management fees calculation
*
* 17/02/04 - CI_10017524
*            SC.POS.ASSET whole record should be passed for
*            creating SC.POS.ASSET.ZERO.POS.
*
* 17/03/04 - CI_10018158
*            Wrong variable name used in CI_10017438
*
* 02/04/04 - CI_10018689
*            Reversal of  CI_10014084/7524
*
* 29/07/04 - BG_100007017
*            Replacing F.READs with CACHE.READ.
*
* 27/01/05 - BG_100007968
*            Non stop bug fixes.
*
* 12/05/05 - CI_10030136
*            Performance changes.
*
* 16/07/05 - CI_10032380
*            Problem with REMOVE.
*
* 02/11/05 - CI_10036556
*            Do not call journal update when SC.OL.VAL.SEC gets called from
*            application SEC.TRADE and SECURITY.TRANSFER.
*
* 08/01/07 - GLOBUS_CI_10046518
*            replace internal code to get sam from SEC.ACC.CUST with a new
*            external subroutine so that it can be called from all the other
*            sc.ol.val... routines. This is so that closed portfolios can be
*            excluded from valuations.
*
* 18/10/07 - CI_10052010
*            Forex spot on value date
*
* 18/12/07 - CI_10053010
*            Market price on SC.VALUATION.EXTRACT incorrect for Forex Spot
*            contracts when base currency has been changed
*
* 11/07/08 - CI_10056662
*            Locking problem when user runs the enquiry SC.VAL.COST
*            for the same portfolio in 2 diff session
*
* 14/08/08 - GLOBUS_CI_10057328
*            A Forex Spot contract has been input with Buy and Sell currency
*            which is different from the portfolio reference currency. After
*            running valuations, the MARKET.PRICE field is not updated in
*            SC.POS.ASSET record for the buy currency.
*
* 07/11/08 - GLOBUS_CI_10058751 - dgearing@temenos.com
*            Fatal error from exchange rate call, both buy & sell ccy are the
*            same and it's a ccy fixed to the euro which was set as base curr.
*            Don't call in this case and set exchange rate to 1.
*            Correct use of cache.read.
*            Remove READ of customer.forex as it is already f.read.
*
* 03/12/08 - BG_100021138 - dadkinson@temenos.com
*            TTS0804706
*            Replace direct READs with F.READ calls
*
* 05/12/08 - GLOBUS_CI_10059319
*            Market price not updated in SC.POS.ASSET for one leg of FX
*            Cost price and Market price are inverse for other leg of FX.
*
* 15/12/08 - CI_10059465 - dadkinson@temenos.com
*            Subroutine call failure when valuation routines run via service
*
* 21/01/09 - GLOBUS_CI_10060166
*            Routine compiled due to the changes in Common.
*
* 20/10/09 - 5872: Code RELEASE statements to address locking issues - dgearing@temenos.com
*            lock on sc.pos.asset not required.
*
* 07/06/10 - TASK 51774
*            Routine compiled due to the changes in Common.
*
* 20/07/10 - 68871: Amend SC routines to use the Customer Service API's
*
* 01/07/10 - TASK 18655
*            Online Valution for Portfolio and Buying Power
*
* 21/09/10 - TASK 90140
*            System is not updating the forward rate in SHORT.NAME field of SC.POS.ASSET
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
*** </region>
*****************************************************************************
*** <region name= Inserts>
*** <desc>Inserts </desc>
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.FOREX
    $INSERT I_F.SC.POS.ASSET
    $INSERT I_F.ASSET.TYPE
    $INSERT I_F.SEC.ACC.MASTER
    $INSERT I_F.COMPANY
    $INSERT I_F.CATEGORY
    $INSERT I_F.CURRENCY
    $INSERT I_F.CUSTOMER
    $INSERT I_F.USER
    $INSERT I_F.SUB.ASSET.TYPE
    $INSERT I_F.DATES
    $INSERT I_F.ASSET.BY.CATEG
    $INSERT I_F.FX.PARAMETERS
    $INSERT I_F.SPF ;* GB0002260 S/E
    $INSERT I_SC.OL.VAL.SEC.COMMON      ;* CI_10007913
    $INSERT I_F.SC.CUSTOMER.MARGIN      ;* BG_100004794 S/E
    $INSERT I_CustomerService_Language
    $INSERT I_BATCH.FILES
    $INSERT I_F.SC.PARAMETER

*** </region>

    OLD.K.SC.POS.ASSET = ''
    ASSET.KEYS = ''
    MAT R.SC.POS.ASSET = ''   ;* CI_10007913 s
    DIM ASSET.MAT(ASSET.MAT.SIZE)
    DIM DEAL.TYPES.MAT(ASSET.MAT.SIZE)
    MAT DEAL.TYPES.MAT = ''   ;* CI_10007913 e
    SC.VAL.POSITIONS.ASSET.KEYS = ''
    ERR = ''
    RECORD.NO = 0
    DO.TXN.DELETE  = @FALSE
    REV.FLAG = ''
    OLD.EST.VAL = ''; OLD.MARG.VAL = '' ; OLD.SEC.CCY = ''
    IF RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL' THEN
        GOSUB SPLIT.ONLINE.VAL.ID ; *Split the incoming online valuation id in to portfolio id and transaction ids for processing
    END ELSE
        SEC.ACC.NO = ID.SEC.ACC.NO
    END
    USER.LNGG = LNGG
    COMMIT.TXN = 0
    IF NOT(RUNNING.UNDER.BATCH) AND ( APPLICATION EQ '' OR APPLICATION EQ 'ENQUIRY.SELECT' )  THEN
        COMMIT.TXN = 1
    END
******************
* OPEN FILES
    DATE.TODAY = R.DATES(EB.DAT.TODAY)
**NWD Now Period.End.Date
    NEXT.WORKING.DAY = R.DATES(EB.DAT.PERIOD.END)
*
* PARAMETERS FOR EXCEPTION.LOG ROUTINE
*
    ERR.TYPE = 'U'
    APP = 'SC'
    ROUTINE = 'SC.OL.VAL.FX'
    MODULE = 'PORTFOLIO VALUATIONS'
    ERR.CODE = '970'
    ERR.VALUE = ''
    CURR.NUMBER = 0
    USER.DEPT = R.USER<EB.USE.DEPARTMENT.CODE>

    COB.IS.ON = ''
    NS.INSTALLED = 0
    ONLINE.SESSION = ''

    CALL SC.GET.SYSTEM.STATUS(ONLINE.SESSION,COB.IS.ON,NS.INSTALLED,'','','')

    IF SEC.ACC.NO = '' THEN
        *
        *   select all records of the security account master
        *
        SEC.ACC.LIST = SEC.ACC.MASTER.ALL.LIST    ;* CI_10007913
        *
        MAT ASSET.MAT = ''
        LOOP
            REMOVE SEC.ACC.NO FROM SEC.ACC.LIST SETTING MORE
        WHILE SEC.ACC.NO:MORE DO
            GOSUB PROCESS.FX
        REPEAT
    END ELSE
        *
        MAT ASSET.MAT = ''
        GOSUB PROCESS.FX
    END
    IF COMMIT.TXN THEN        ;* CI_10036556 S
        CALL JOURNAL.UPDATE(ID.SEC.ACC.NO)        ;* CI_10007913
    END   ;* CI_10036556 E
    LNGG = USER.LNGG
*
    RETURN

*-----------------------------------------------------------------------------
PROCESS.FX:
*
*************************************************************************
** REMOVE FX KEYS FROM F.SC.VAL.POSITIONS AND DELETE SC.POS.ASSET RECORDS
*************************************************************************
    DEALS.TYPES.FOR.SEC.ACC = ''
    K.ASSET = SEC.ACC.NO:'.':FX.SUB.ASSET.TYPE.CODE:'.':FX.ASSET.TYPE.CODE
    CUST.NO = FIELD(SEC.ACC.NO,'-',1)
    R.CUSTOMER.FOREX = ''
    IF RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL' THEN
        R.CUSTOMER.FOREX = OVF.DATA
    END ELSE
        CALL F.READ(FN.CUSTOMER.FOREX,CUST.NO,R.CUSTOMER.FOREX,F.CUSTOMER.FOREX,'')
    END
*
    IF RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL' ELSE
        GOSUB DELETE.OLD.ASSET
    END
*
    R.SEC.ACC.MASTER = ''     ;* CI_10007913 s
    YERR = ''
    CALL F.READ(FN.SEC.ACC.MASTER,SEC.ACC.NO,R.SEC.ACC.MASTER,F.SEC.ACC.MASTER,YERR)
    REF.CCY = R.SEC.ACC.MASTER<SC.SAM.REFERENCE.CURRENCY>
    MARGIN.ALLOWED = R.SEC.ACC.MASTER<SC.SAM.MARGIN.ALLOWED>          ;* CI_10007913 s
    IF REF.CCY = 'LUF' THEN
        REF.CCY = 'BEF'
    END
*
    SECURITY.CUST = @FALSE
    USER.DEF.SEL.LIST = 'N'
    OUT.ID.LIST = ''
    IF RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL' ELSE
        IF FX.USR.PORT.RTN1 THEN  ;* CI_10007913
            PORT.SUBR = FX.USR.PORT.RTN1    ;* Don't corrupt the original Common variable with an object pointer
            CALL @PORT.SUBR(SEC.ACC.NO,OUT.ID.LIST,'','')       ;* CI_10007913
        END
        IF OUT.ID.LIST THEN
            R.CUSTOMER.FOREX = OUT.ID.LIST
            USER.DEF.SEL.LIST = 'Y'
        END
    END
    LOOP
        REMOVE K.FOREX FROM R.CUSTOMER.FOREX SETTING MORE.FX
    WHILE K.FOREX:MORE.FX

        IF (RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL') AND K.FOREX THEN
            REV.FLAG = ''
            DO.TXN.DELETE = @TRUE
            R.SC.VAL.POSITIONS = SC.POS.ASSET.KEY
            REV.FLAG = FIELD(K.FOREX,'.',2)
            K.FOREX = FIELD(K.FOREX,'.',1)
            GOSUB DELETE.OLD.ASSET
            DO.TXN.DELETE = @FALSE
            IF REV.FLAG THEN
                CONTINUE
            END
        END
        IF COB.IS.ON AND NS.INSTALLED THEN
            IF NOT(ONLINE.SESSION) THEN
                AFTER.COB.TXN = 0
                TXN.ID =  K.FOREX
                CALL NS.CONTRACT.CHECK(TXN.ID,AFTER.COB.TXN)
                IF AFTER.COB.TXN THEN
                    CONTINUE  ;* After cob LD's and MM's should not get included in COB valuation.
                END
            END
        END

        SECURITY.CUST = @TRUE
        YERR = ''
        R.FOREX = ''
        CALL F.READ(FN.FOREX,K.FOREX,R.FOREX,F.FOREX,YERR)
        IF YERR NE '' THEN
            SECURITY.CUST = @FALSE
        END
        *
        IF R.FOREX<FX.CURRENCY.SOLD> = 'LUF' THEN
            R.FOREX<FX.CURRENCY.SOLD> = 'BEF'
        END
        IF R.FOREX<FX.CURRENCY.BOUGHT> = 'LUF' THEN
            R.FOREX<FX.CURRENCY.BOUGHT> = 'BEF'
        END
        *
        FX.MATURED = @FALSE
        *
        ** If the acounts have been posted to treat the deal as mature
        ** This will only work for single delivery deals, however this is
        ** true of the whole program
        *
        NO.DELIVERIES = DCOUNT(R.FOREX<FX.OUR.ACCOUNT.PAY>,VM)
        IF R.FOREX<FX.PAY.ACC.POSTED,NO.DELIVERIES> THEN
            FX.MATURED = @TRUE
        END
        IF R.FOREX<FX.VALUE.DATE.BUY> LT DATE.TODAY THEN
            SECURITY.CUST = @FALSE
        END
        *
        IF SECURITY.CUST THEN
            GOSUB CHECK.FX.PORTFOLIO    ;*Check the portfolio on the FX
        END
        IF SECURITY.CUST THEN

            customerKey = FX.CUST
            customerLanguage = ''
            CALL CustomerService.getLanguage(customerKey,customerLanguage)
            IF ETEXT = '' THEN
                LNGG = customerLanguage<Language.language>
            END ELSE ;* Don't fatal on language retrieval
                LNGG = ''
                ETEXT = ''
            END

            SEC.ACC.NO = FX.CUST:'-':PORTFOLIO.NO
            K.SC.POS.ASSET = SEC.ACC.NO:'.':FX.SUB.ASSET.TYPE.CODE:'.':FX.ASSET.TYPE.CODE ;* CI_10007913
            *
            CATEGORY = R.FOREX<FX.CATEGORY.CODE>
            VALUE.DAYS = R.FOREX<FX.VALUE.DATE.BUY> - TODAY
            IF VALUE.DAYS GE 0 AND VALUE.DAYS LT SPOT.MARKET THEN
                CATEGORY = FX.SP.CATEGORY         ;* CI_10007913
            END
            ASSET.BY.CATEG.REC = ""
            YERR = ""
            CALL CACHE.READ('F.ASSET.BY.CATEG',CATEGORY,ASSET.BY.CATEG.REC,YERR)          ;* CI_10058751
            MARGIN.RATE = ''
            GOSUB GET.MARGIN.RATE       ;*Get margain rate
            *
            PRE.CONV.COST.SOLD = ''
            PRE.CONV.COST.BOUGHT = ''
            *
            OLD.PRICES = @FALSE
            OLD.SOLD.PRICE = ''
            OLD.BOUGHT.PRICE = ''
            LOCATE K.FOREX IN OLD.SECURITY.NOS<1> SETTING POS ELSE
                POS = 0
            END
            IF POS THEN
                OLD.PRICES = @TRUE
                OLD.SOLD.PRICE = OLD.COST.PRICES<POS>
                OLD.BOUGHT.PRICE = OLD.COST.PRICES<POS+1>
                *
                PRE.CONV.COST.SOLD = PRE.CONV.COST.PRICES<POS>
                PRE.CONV.COST.BOUGHT = PRE.CONV.COST.PRICES<POS+1>
                *
            END
            *========
            ALL.CCYS.DIFFER = @FALSE
            IF R.FOREX<FX.CURRENCY.SOLD> # REF.CCY AND R.FOREX<FX.CURRENCY.BOUGHT> # REF.CCY THEN
                ALL.CCYS.DIFFER = @TRUE
            END
            DEAL.TYP = R.FOREX<FX.DEAL.TYPE>
            BEGIN CASE        ;* CI_10058751 s
                CASE DEAL.TYP = 'FW'
                    YDEAL.TYPE = 'FWD'
                CASE DEAL.TYP = 'SP'
                    YDEAL.TYPE = 'SPT'
                CASE 1
                    YDEAL.TYPE = 'SWP'
            END CASE          ;* CI_10058751 e
            *==========
            IF K.SC.POS.ASSET NE OLD.K.SC.POS.ASSET THEN
                DEALS.TYPES.FOR.SEC.ACC = ''      ;* CI_10007913
                NEW.ASSET = @FALSE
                LOCATE K.SC.POS.ASSET IN ASSET.KEYS<1,1> SETTING ASSET.NO ELSE
                    NEW.ASSET = @TRUE
                END
                IF NEW.ASSET THEN
                    DYN.R.SC.POS.ASSET = '' ; ER = '' ;* CI_10007913 s
                    CALL F.READ(FN.SC.POS.ASSET,K.SC.POS.ASSET,DYN.R.SC.POS.ASSET,F.SC.POS.ASSET,ER)
                    MATPARSE R.SC.POS.ASSET FROM DYN.R.SC.POS.ASSET
                END ELSE
                    MATPARSE R.SC.POS.ASSET FROM ASSET.MAT(ASSET.NO)
                    DEALS.TYPES.FOR.SEC.ACC = DEAL.TYPES.MAT(ASSET.NO)          ;* CI_10007913 e
                END
            END
            GOSUB CALC.VALUATIONS
            GOSUB STORE.ASSETS
            OLD.K.SC.POS.ASSET = K.SC.POS.ASSET
        END
    REPEAT

    GOSUB WRITE.ASSETS

    RETURN
*

PRE.MARGIN.CALCULATION:
**********************

    SAT.CODE = 'S-':FX.SUB.ASSET.TYPE.CODE
    LOCATE SAT.CODE IN R.SCM<SC.CUS.MAR.ASSET.CODE,1> SETTING SAT.POS THEN
        MARGIN.RATE = R.SCM<SC.CUS.MAR.MARGIN.RATE,SAT.POS>
    END ELSE
        AST.TYP.CODE = 'A-':FX.ASSET.TYPE.CODE
        LOCATE AST.TYP.CODE IN R.SCM<SC.CUS.MAR.ASSET.CODE,1> SETTING AST.POS THEN
            MARGIN.RATE = R.SCM<SC.CUS.MAR.MARGIN.RATE,AST.POS>
        END ELSE
            ALL.POS = ''
            LOCATE 'ALL' IN R.SCM<SC.CUS.MAR.ASSET.CODE,1> SETTING ALL.POS THEN
                MARGIN.RATE = R.SCM<SC.CUS.MAR.MARGIN.RATE,ALL.POS>
            END
        END
    END

    RETURN

*================
DELETE.OLD.ASSET:
*================
*
    IF NS.INSTALLED AND COB.IS.ON AND ONLINE.SESSION ELSE
        DEALS.TYPES.FOR.SEC.ACC = ''
        OLD.COST.PRICES = ''
        OLD.SECURITY.NOS = ''
        DEL.ARRAY = ''
        *
        GOSUB RESET.POINTER
        PRE.CONV.COST.PRICES = ''
        LOOP        ;* CI_10007913 s
            REMOVE K.SC.VAL.POSITIONS FROM R.SC.VAL.POSITIONS SETTING MORE.KEYS
        WHILE K.SC.VAL.POSITIONS:MORE.KEYS
            DYN.R.SC.POS.ASSET = ''
            CALL F.READ(FN.SC.POS.ASSET,K.SC.VAL.POSITIONS,DYN.R.SC.POS.ASSET,F.SC.POS.ASSET,ETEXT)
            NO.FLDS = DCOUNT(DYN.R.SC.POS.ASSET,FM)
            IF ETEXT = '' THEN
                MATPARSE R.SC.POS.ASSET FROM DYN.R.SC.POS.ASSET
                DONE.A.DELETE = @FALSE
                IF DO.TXN.DELETE THEN
                    LOCATE K.FOREX IN R.SC.POS.ASSET(SC.PAS.SECURITY.NO)<1,1> SETTING DEAL.POSITION ELSE
                    END
                    ACC.LIST = R.SC.POS.ASSET(SC.PAS.SECURITY.NO)<1,DEAL.POSITION>
                    COST.PRICE.LIST = R.SC.POS.ASSET(SC.PAS.COST.PRICE)<1,DEAL.POSITION>
                    OLD.COST.PRICE.LIST = R.SC.POS.ASSET(SC.PAS.OLD.COST.PRICE)<1,DEAL.POSITION>
                    OLD.EST.VAL = R.SC.POS.ASSET(SC.PAS.ESTIMATION)<1,DEAL.POSITION>
                    OLD.MARG.VAL =  R.SC.POS.ASSET(SC.PAS.MARGIN.VALUE)<1,DEAL.POSITION>
                    OLD.SEC.CCY = R.SC.POS.ASSET(SC.PAS.SECURITY.CCY)<1,DEAL.POSITION>
                    GOSUB UPDATE.SAM.VAL.AMT.AND.MARG.AMT ; *To update Valuation amt and Margin Amt of the transaction to the portfolio in SEC.ACC.MASTER file
                    DEAL.POSITION += 1
                    ACC.LIST<-1> = R.SC.POS.ASSET(SC.PAS.SECURITY.NO)<1,DEAL.POSITION>
                    COST.PRICE.LIST<-1> = R.SC.POS.ASSET(SC.PAS.COST.PRICE)<1,DEAL.POSITION>
                    OLD.COST.PRICE.LIST<-1> = R.SC.POS.ASSET(SC.PAS.OLD.COST.PRICE)<1,DEAL.POSITION>
                    OLD.EST.VAL = R.SC.POS.ASSET(SC.PAS.ESTIMATION)<1,DEAL.POSITION>
                    OLD.MARG.VAL =  R.SC.POS.ASSET(SC.PAS.MARGIN.VALUE)<1,DEAL.POSITION>
                    OLD.SEC.CCY = R.SC.POS.ASSET(SC.PAS.SECURITY.CCY)<1,DEAL.POSITION>
                    GOSUB UPDATE.SAM.VAL.AMT.AND.MARG.AMT ; *To update Valuation amt and Margin Amt of the transaction to the portfolio in SEC.ACC.MASTER file
                END ELSE
                    ACC.LIST = R.SC.POS.ASSET(SC.PAS.SECURITY.NO)
                    COST.PRICE.LIST = R.SC.POS.ASSET(SC.PAS.COST.PRICE)
                    OLD.COST.PRICE.LIST = R.SC.POS.ASSET(SC.PAS.OLD.COST.PRICE)
                END
                GOSUB DELETE.FX.FROM.SCPAS.       ;*Delete FX contracts from SC.POS.ASSET
                IF RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL' ELSE
                    IF DONE.A.DELETE THEN
                        GOSUB PROCESS.AFTER.DELETE    ;*Process SC.POS.ASSET after deletes
                    END
                END
            END ELSE
                ETEXT = ''
            END
        REPEAT
        *
        IF RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL' ELSE
            GOSUB UPDATE.SC.VAL.POSITIONS   ;*Update sc.val.positions after delete
        END
        *
    END
    RETURN
*
*=====================
TEST.SC.POS.ASSET.KEY:
*=====================
*
    CATEG.SUB.ASSET = ASSET.BY.CATEG.REC<SC.ABC.SUB.ASSET.TYPE>
    IF CATEG.SUB.ASSET THEN
        R.SUB.ASSET.TYPE = '' ;* CI_10007913 s
        YERR = ''
        CALL CACHE.READ('F.SUB.ASSET.TYPE',CATEG.SUB.ASSET,R.SUB.ASSET.TYPE,YERR)         ;* CI_10058751
        CATEG.ASSET.TYPE = R.SUB.ASSET.TYPE<SC.CSG.ASSET.TYPE.CODE>   ;* CI_10007913 e
        IF CATEG.ASSET.TYPE THEN
            K.SC.POS.ASSET = SEC.ACC.NO:'.':CATEG.SUB.ASSET:'.':CATEG.ASSET.TYPE
        END
    END
*
    RETURN
*
*============================================================
CALC.VALUATIONS:
*============================================================
*
    GOSUB UPDATE.SOLD
    GOSUB UPDATE.BOUGHT
*
    RETURN
*
*==================
UPDATE.BOUGHT:
*==================
*
    SELL.AMT.SET = @FALSE
    CCY = R.FOREX<FX.CURRENCY.SOLD>
    IF ERR THEN
        E = ERR ; GOSUB FATAL
    END
    SAVE.CONVERTED.COST = ''
*
    QTY = R.FOREX<FX.AMOUNT.SOLD>
    NOM.QTY = QTY
    CALL SC.FORMAT.CCY.AMT(CCY,NOM.QTY)
    VALUE.DATE = R.FOREX<FX.VALUE.DATE.SELL>
    VAL.DATE = ''
    VAL.MONTH = FIELD(MONTH.LIST,' ',VALUE.DATE[5,2])
    VAL.DATE = VALUE.DATE[7,2]:' ':VAL.MONTH:' ':VALUE.DATE[1,4]
    R.CATEGORY = '' ;* CI_10007913 s
    YERR = ''
    CALL CACHE.READ('F.CATEGORY',CATEGORY,R.CATEGORY,YERR)  ;* CI_10058751
    SHORT.NAME = R.CATEGORY<EB.CAT.SHORT.NAME,LNGG>
    IF SHORT.NAME = '' THEN
        SHORT.NAME = R.CATEGORY<EB.CAT.SHORT.NAME,1>
    END   ;* CI_10007913 e
    SLD = 'SOLD'
    CALL TXT(SLD)
    SHORT.NAME := ' ':SLD:' ':R.FOREX<FX.CURRENCY.BOUGHT>:' ':VAL.DATE:SPACE(7)

*While arriving at exchange rate between sold currency of FX and reference
*currency, base currency should be considered only if reference
*currency is same as bought currency of FX.

    BASE.CURR = ''
    IF R.FOREX<FX.BASE.CCY> AND REF.CCY EQ R.FOREX<FX.CURRENCY.BOUGHT> THEN
        BASE.CURR = R.FOREX<FX.BASE.CCY>
    END
    IF R.FOREX<FX.FORWARD.RATE> NE '' THEN
        GOSUB MARKET.RTE
        MARKET = MARKET.RATE
        RTE = 'AT RATE'
        CALL TXT(RTE)
        IF ALL.CCYS.DIFFER OR R.SC.PARAMETER<SC.PARAM.SETTLE.METHOD> EQ "US" THEN
            SHORT.NAME := ' ':RTE:' ':R.FOREX<FX.FORWARD.RATE>
        END
        IF OLD.PRICES AND OLD.BOUGHT.PRICE # '' THEN
            COST = OLD.BOUGHT.PRICE
        END ELSE
            IF ALL.CCYS.DIFFER THEN
                CCY1 = REF.CCY
                CCY2 = CCY
                SELL.AMT = QTY
                EXCHANGE = ''
                BUY.AMT = CONVERTED.COST
                SAVE.CONVERTED.COST = CONVERTED.COST
                SELL.AMT.SET = @TRUE
                GOSUB CONVERT.AMTS
                SELL.AMT.SET = @FALSE
                COST = EXCHANGE
            END ELSE
                COST = R.FOREX<FX.FORWARD.RATE>
            END
        END
    END ELSE
        GOSUB EXCH.RATE
        MARKET = MARKET.RATE
        IF OLD.PRICES AND OLD.BOUGHT.PRICE # '' THEN
            COST = OLD.BOUGHT.PRICE
        END ELSE
            IF ALL.CCYS.DIFFER THEN
                CCY1 = REF.CCY
                CCY2 = CCY
                SELL.AMT = QTY
                EXCHANGE = ''
                BUY.AMT = CONVERTED.COST
                SELL.AMT.SET = @TRUE
                GOSUB CONVERT.AMTS
                SELL.AMT.SET = @FALSE
                COST = EXCHANGE
            END ELSE
                COST = R.FOREX<FX.SPOT.RATE>
            END
        END
    END
    IF R.SPF.SYSTEM<SPF.EXTENDED.PREC> = "Y" THEN ;* GB0002260 S
        COST = OCONV(ICONV(COST,'MD9'),'MD9')
        MARKET = OCONV(ICONV(MARKET,'MD9'),'MD9')
    END ELSE
        COST = OCONV(ICONV(COST,'MD6'),'MD6')
        MARKET = OCONV(ICONV(MARKET,'MD6'),'MD6')
    END   ;* GB0002260 E
    IF CCY = REF.CCY THEN
        ESTIMATION = 0
        REF.ESTIMATION = 0
        COST = 1
    END ELSE
        CCY1 = CCY
        CCY2 = REF.CCY
        BUY.AMT = ABS(NOM.QTY)
        EXCHANGE = MARKET
        GOSUB CONVERT.AMTS
        CONVERTED.MARKET = SELL.AMT
        IF SAVE.CONVERTED.COST THEN
            CONVERTED.COST = SAVE.CONVERTED.COST
        END ELSE
            EXCHANGE = COST
            GOSUB CONVERT.AMTS
            CONVERTED.COST = SELL.AMT
        END
        ESTIMATION = CONVERTED.MARKET - CONVERTED.COST
        CCY1 = REF.CCY
        CCY2 = CCY
        BUY.AMT = ESTIMATION
        REF.ESTIMATION = ESTIMATION
        EXCHANGE = MARKET
        GOSUB CONVERT.AMTS
        ESTIMATION = SELL.AMT
    END
    DEAL.NO = K.FOREX
    IF FX.MATURED ELSE
        *
        PRE.CONV.COST = PRE.CONV.COST.BOUGHT
        *
        GOSUB UPDATE.POS.ASSET
    END

    RETURN
*
*==================
UPDATE.SOLD:
*==================
*
    SELL.AMT.SET = @FALSE
    CCY = R.FOREX<FX.CURRENCY.BOUGHT>
    IF ETEXT THEN
        E = ETEXT ; GOSUB FATAL
    END
    QTY = R.FOREX<FX.AMOUNT.BOUGHT>
    NOM.QTY = QTY
    NOM.QTY = QTY * (-1)
    CALL SC.FORMAT.CCY.AMT(CCY,NOM.QTY)
    VALUE.DATE = R.FOREX<FX.VALUE.DATE.BUY>
    VAL.DATE = ''
    VAL.MONTH = FIELD(MONTH.LIST,' ',VALUE.DATE[5,2])
    VAL.DATE = VALUE.DATE[7,2]:' ':VAL.MONTH:' ':VALUE.DATE[1,4]
    COST = R.FOREX<FX.FORWARD.RATE>
    R.CATEGORY = '' ;* CI_10007913 s
    YERR = ''
    CALL CACHE.READ('F.CATEGORY',CATEGORY,R.CATEGORY,YERR)  ;* CI_10058751
    SHORT.NAME = R.CATEGORY<EB.CAT.SHORT.NAME,LNGG>
    IF SHORT.NAME = '' THEN
        SHORT.NAME = R.CATEGORY<EB.CAT.SHORT.NAME,1>
    END   ;* CI_10007913 e
    BGHT = 'BOUGHT'
    CALL TXT(BGHT)
    SHORT.NAME := ' ':BGHT:' ':R.FOREX<FX.CURRENCY.SOLD>:' ':VAL.DATE:SPACE(7)

*While arriving at exchange rate between bought currency of FX and
*reference currency, base currency should be considered
*only if reference currency is same as sold currency of FX.

    BASE.CURR = ''
    IF R.FOREX<FX.BASE.CCY> AND REF.CCY EQ R.FOREX<FX.CURRENCY.SOLD> THEN
        BASE.CURR = R.FOREX<FX.BASE.CCY>
    END
    IF R.FOREX<FX.FORWARD.RATE> NE '' THEN
        GOSUB MARKET.RTE
        MARKET = MARKET.RATE
        RTE = 'AT RATE'
        CALL TXT(RTE)
        IF ALL.CCYS.DIFFER OR R.SC.PARAMETER<SC.PARAM.SETTLE.METHOD> EQ "US" THEN
            SHORT.NAME := ' ':RTE:' ':R.FOREX<FX.FORWARD.RATE>
        END
        IF OLD.PRICES AND OLD.SOLD.PRICE # '' THEN
            COST = OLD.SOLD.PRICE
        END ELSE
            IF ALL.CCYS.DIFFER THEN
                COST = MARKET
            END ELSE
                COST = R.FOREX<FX.FORWARD.RATE>
            END
        END
    END ELSE
        GOSUB EXCH.RATE
        MARKET = MARKET.RATE
        IF OLD.PRICES AND OLD.SOLD.PRICE # '' THEN
            COST = OLD.SOLD.PRICE
        END ELSE
            IF ALL.CCYS.DIFFER THEN
                COST = MARKET
            END ELSE
                COST = R.FOREX<FX.SPOT.RATE>
            END
        END
    END
    IF R.SPF.SYSTEM<SPF.EXTENDED.PREC> = "Y" THEN ;* GB0002260 S
        COST = OCONV(ICONV(COST,'MD9'),'MD9')
        MARKET = OCONV(ICONV(MARKET,'MD9'),'MD9')
    END ELSE
        COST = OCONV(ICONV(COST,'MD6'),'MD6')
        MARKET = OCONV(ICONV(MARKET,'MD6'),'MD6')
    END   ;* GB0002260 E
    IF CCY = REF.CCY THEN
        ESTIMATION = 0
        REF.ESTIMATION = 0
        COST = 1
    END ELSE
        CCY1 = CCY
        CCY2 = REF.CCY
        BUY.AMT = ABS(NOM.QTY)
        EXCHANGE = MARKET
        GOSUB CONVERT.AMTS
        CONVERTED.MARKET = SELL.AMT
        BUY.AMT = ABS(NOM.QTY)
        EXCHANGE = COST
        GOSUB CONVERT.AMTS
        CONVERTED.COST = SELL.AMT
        ESTIMATION = CONVERTED.MARKET - CONVERTED.COST
        IF ESTIMATION # 0 THEN
            ESTIMATION = -ESTIMATION
        END
        CCY1 = REF.CCY
        CCY2 = CCY
        BUY.AMT = ESTIMATION
        REF.ESTIMATION = ESTIMATION
        EXCHANGE = MARKET
        GOSUB CONVERT.AMTS
        ESTIMATION = SELL.AMT
    END
    DEAL.NO = K.FOREX
    IF FX.MATURED THEN
    END ELSE
        *
        PRE.CONV.COST = PRE.CONV.COST.SOLD
        *
        GOSUB UPDATE.POS.ASSET
    END

    RETURN
*
*==============================
UPDATE.POS.ASSET:
*==============================
* STORE ASSETS IN THE ORDER OF THE DEAL TYPE
* THE TWO SIDES OF THE DEAL MUST BE TOGETHER
*
    LOCATE DEAL.NO IN R.SC.POS.ASSET(SC.PAS.SECURITY.NO)<1,1> SETTING DEAL.POS ELSE
        DEAL.POS = 0
    END
    IF NOT(DEAL.POS) THEN
        LOCATE YDEAL.TYPE IN DEALS.TYPES.FOR.SEC.ACC<1> BY 'DR' SETTING DEAL.POS ELSE
            NULL
        END
    END ELSE
        DEAL.POS += 1
    END
    INS YDEAL.TYPE BEFORE DEALS.TYPES.FOR.SEC.ACC<DEAL.POS>
    INS DEAL.NO BEFORE R.SC.POS.ASSET(SC.PAS.SECURITY.NO)<1,DEAL.POS>
    INS SHORT.NAME BEFORE R.SC.POS.ASSET(SC.PAS.SHORT.NAME)<1,DEAL.POS>
    INS CCY BEFORE R.SC.POS.ASSET(SC.PAS.SECURITY.CCY)<1,DEAL.POS>
    INS NOM.QTY BEFORE R.SC.POS.ASSET(SC.PAS.NO.NOMINAL)<1,DEAL.POS>
    INS COST BEFORE R.SC.POS.ASSET(SC.PAS.COST.PRICE)<1,DEAL.POS>
    INS NOM.QTY BEFORE R.SC.POS.ASSET(SC.PAS.V.DATE.NOMINAL)<1,DEAL.POS>
    INS COST BEFORE R.SC.POS.ASSET(SC.PAS.V.DATE.COST)<1,DEAL.POS>
    INS MARKET BEFORE R.SC.POS.ASSET(SC.PAS.MARKET.PRICE)<1,DEAL.POS>
    CALL SC.FORMAT.CCY.AMT(CCY,ESTIMATION)
    INS ESTIMATION BEFORE R.SC.POS.ASSET(SC.PAS.ESTIMATION)<1,DEAL.POS>
    MARGIN.VAL = 'FX':FM:CATEGORY:FM:ESTIMATION
* SPA.ID is the SC.POS.ASSET ID, SEC.ID is passed as '' because
* SECURITY.NUMBER is required only for SC module.
    SPA.ID = K.SC.POS.ASSET ; SEC.ID = ''
    MARGIN.VAL:= FM:SPA.ID:FM:SEC.ID:FM:CCY
    CALL SC.CALCULATE.MARGIN(MARGIN.VAL)
    MARGIN.AMT = MARGIN.VAL<1>
    TOP.UP.AMT = MARGIN.VAL<2>
    SELL.OUT.AMT = MARGIN.VAL<3>
    CALL SC.FORMAT.CCY.AMT(CCY,MARGIN.AMT)
    CALL SC.FORMAT.CCY.AMT(CCY,TOP.UP.AMT)
    CALL SC.FORMAT.CCY.AMT(CCY,SELL.OUT.AMT)
    MARGIN.VAL = MARGIN.AMT :FM: TOP.UP.AMT:FM: SELL.OUT.AMT
    IF MARGIN.ALLOWED = 'NONE' THEN
        INS 0 BEFORE R.SC.POS.ASSET(SC.PAS.MARGIN.VALUE)<1,DEAL.POS>
        INS 0 BEFORE R.SC.POS.ASSET(SC.PAS.TOP.UP.MARGIN.AMT)<1,DEAL.POS>
        INS 0 BEFORE R.SC.POS.ASSET(SC.PAS.SELL.OUT.MARGN.AMT)<1,DEAL.POS>
    END ELSE        ;* EN_10001344 E
        INS MARGIN.VAL<1> BEFORE R.SC.POS.ASSET(SC.PAS.MARGIN.VALUE)<1,DEAL.POS>
        INS MARGIN.VAL<2> BEFORE R.SC.POS.ASSET(SC.PAS.TOP.UP.MARGIN.AMT)<1,DEAL.POS>
        INS MARGIN.VAL<3> BEFORE R.SC.POS.ASSET(SC.PAS.SELL.OUT.MARGN.AMT)<1,DEAL.POS>
    END   ;* EN_10001344 S/E
    INS 0 BEFORE R.SC.POS.ASSET(SC.PAS.ACCRUED.INT)<1,DEAL.POS>
*
    INS ESTIMATION BEFORE R.SC.POS.ASSET(SC.PAS.V.DT.ESTIMATION)<1,DEAL.POS>
    INS MARGIN.VAL<1> BEFORE R.SC.POS.ASSET(SC.PAS.V.DATE.MARGIN)<1,DEAL.POS>
    INS REF.ESTIMATION BEFORE R.SC.POS.ASSET(SC.PAS.TOT.UNRL.CCY)<1,DEAL.POS>
    INS "FX" BEFORE R.SC.POS.ASSET(SC.PAS.APPLICATION)<1,DEAL.POS>
    INS PRE.CONV.COST BEFORE R.SC.POS.ASSET(SC.PAS.OLD.COST.PRICE)<1,DEAL.POS>
*
    IF RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL' THEN
        GOSUB UPDATE.SAM.VAL.AMT.AND.MARG.AMT ; *To update Valuation amt and Margin Amt of the transaction to the portfolio in SEC.ACC.MASTER file
    END
    RETURN
*
*===========================================
*
STORE.ASSETS:
*
*===========================================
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
        DEAL.TYPES.MAT(RECORD.NO) = DEALS.TYPES.FOR.SEC.ACC
    END ELSE
        ASSET.MAT(KEY.POS) = DYN.R.SC.POS.ASSET
        DEAL.TYPES.MAT(KEY.POS) = DEALS.TYPES.FOR.SEC.ACC   ;* CI_10007913 e
    END

    RETURN
*
*==========================================
*
WRITE.ASSETS:
*
*=========================================
*
    WRITE.ASSET = @TRUE
    FOR X = 1 TO RECORD.NO
        MATPARSE R.SC.POS.ASSET FROM ASSET.MAT(X)
        NO.FLDS = DCOUNT(ASSET.MAT(X),FM)
        K.ASSET = ASSET.KEYS<1,X>
        SEC.ACC.NO = FIELD(K.ASSET,'.',1)
        GOSUB WRITE.SC.POS.ASSET
    NEXT X
    IF NOT(REV.FLAG) THEN
        GOSUB UPDATE.OV.SC.VAL.POSITIONS ; *Update SC.VAL.POSITIONS for online valuation
    END
**
** RB FIX TO STOP STORING THE ASSET
    MAT ASSET.MAT = ''
    MAT DEAL.TYPES.MAT = ''   ;* CI_10007913
    ASSET.KEYS = ''
    RECORD.NO = 0
*
    RETURN
*
*===================================================
MARKET.RTE:
*===================================================
*
    IF ALL.CCYS.DIFFER THEN
        CCY1 = CCY
        CCY2 = REF.CCY
        BUY.AMT = ''
        EXCHANGE = ''
        GOSUB CONVERT.AMTS
        IF BASE.CURR = REF.CCY THEN
            AGAINST.CCY = REF.CCY
            FOR.CCY = CCY
        END ELSE
            AGAINST.CCY = CCY
            FOR.CCY = REF.CCY
        END
    END ELSE
        AGAINST.CCY = R.FOREX<FX.BASE.CCY>
        IF R.FOREX<FX.CURRENCY.SOLD> = AGAINST.CCY THEN
            FOR.CCY = R.FOREX<FX.CURRENCY.BOUGHT>
        END ELSE
            FOR.CCY = R.FOREX<FX.CURRENCY.SOLD>
        END
    END
    INTERPOLATION.MKR = ''
    DATE.OR.REST = VALUE.DATE
    REST.TEXT = ''
    INTERPOLATE = ''
    FORWARD.RATE = ''
    FOR.LCY.RATE = ''
    AGAINST.LCY.RATE = ''
    DAYS.SINCE.SPOT = ''
    RETURN.CODE = ''
    CALL FWDRATES('1',FOR.CCY,AGAINST.CCY,INTERPOLATION.MKR,DATE.OR.REST,REST.TEXT,INTERPOLATE,FORWARD.RATE,FOR.LCY.RATE,AGAINST.LCY.RATE,DAYS.SINCE.SPOT,RETURN.CODE)
*
    IF RETURN.CODE AND RUNNING.UNDER.BATCH THEN   ;* USE FOREX FX.FORWARD.RATE INSTEAD  ; * CI_10007913
        FORWARD.RATE = R.FOREX<FX.FORWARD.RATE>
        ERR.TEXT = RETURN.CODE:' ':ETEXT:' '
        ERR.TEXT := 'USED FX.FORWARD.RATE ON DEAL NO. '
        ERR.TEXT := K.FOREX
        CALL EXCEPTION.LOG(ERR.TYPE,APP,ROUTINE,MODULE,ERR.CODE,ERR.VALUE,'','', CURR.NUMBER,ERR.TEXT,USER.DEPT)
    END
*
    IF CCY = REF.CCY THEN
        MARKET.RATE = 1
    END ELSE
        MARKET.RATE = FORWARD.RATE
    END

    RETURN
*
*==================================================
*
*  CALL EXCHRATE TO OBTAIN MID.RATE FOR SPOT MARKET RATE
*
*==================================================
*****************
EXCH.RATE:
*****************
    CCY.MKT = 1
    SELL.CCY = REF.CCY
    BUY.CCY = CCY
    BUY.AMT = ''
    SELL.AMT = ''
    EXCHANGE.RATE = ''
    DIFFERENCE = ''
    LCY.AMT = ''
    RETURN.CODE = ''

    IF BUY.CCY NE SELL.CCY THEN         ;* CI_10058751 s
        CALL EXCHRATE(CCY.MKT,BUY.CCY,BUY.AMT,SELL.CCY,SELL.AMT,BASE.CURR,EXCHANGE.RATE,DIFFERENCE,LCY.AMT,RETURN.CODE)
    END ELSE
        EXCHANGE.RATE = 1
    END   ;* CI_10058751 e
    MARKET.RATE = EXCHANGE.RATE
    IF ETEXT THEN
        ERR = ETEXT
    END
    RETURN

*****************
CONVERT.AMTS:
*****************
    CCY.MKT = 1
    BUY.CCY = CCY1
    SELL.CCY = CCY2
    IF NOT(SELL.AMT.SET) THEN
        SELL.AMT = ''
    END
    DIFFERENCE = ''
    LCY.AMT = ''
    RETURN.CODE = ''
    CALL EXCHRATE(CCY.MKT,BUY.CCY,BUY.AMT,SELL.CCY,SELL.AMT,BASE.CURR,EXCHANGE,DIFFERENCE,LCY.AMT,RETURN.CODE)
    IF ETEXT THEN
        ERR = ETEXT
    END
    RETURN

**************
RESET.POINTER:
**************
    R.SC.VAL.POSITIONS = R.SC.VAL.POSITIONS

    RETURN

*-------------------
WRITE.SC.POS.ASSET:
*-------------------
* Write SC.POS.ASSET here
    IF R.SC.POS.ASSET(SC.PAS.SECURITY.NO) NE '' THEN
        MATBUILD DYN.R.SC.POS.ASSET FROM R.SC.POS.ASSET     ;* CI_10007913
        IF FX.USR.PORT.RTN2 THEN        ;* CI_10007913
            PORT.SUBR = FX.USR.PORT.RTN2          ;* Don't corrupt the original Common variable with an object pointer
            CALL @PORT.SUBR(DYN.R.SC.POS.ASSET)   ;* CI_10007913
        END
        CALL F.WRITE(FN.SC.POS.ASSET,K.ASSET,DYN.R.SC.POS.ASSET)
        IF NS.INSTALLED AND COB.IS.ON AND ONLINE.SESSION ELSE
            IF SOFT.PORTFOLIO THEN
                CALL SC.CASH.FLOW.UPD(K.ASSET,DYN.R.SC.POS.ASSET,'UPD')
            END
            LOCATE K.ASSET IN R.SC.VAL.POSITIONS<1> SETTING KEY.FOUND ELSE
                INS K.ASSET BEFORE R.SC.VAL.POSITIONS<KEY.FOUND>
            END
        END
    END

    RETURN

*
*=======================================
FATAL:
*=======================================
*
    BATCH.DETAILS<1> = 0
    BATCH.DETAILS<2> = E
    TEXT = E
    CALL FATAL.ERROR('SC.OL.VAL.FX')

    RETURN

*-----------------------------------------------------------------------------
*** <region name= CHECK.FX.PORTFOLIO>
CHECK.FX.PORTFOLIO:
*** <desc>Check the portfolio on the FX </desc>

    IF USER.DEF.SEL.LIST EQ 'N' THEN
        FX.CUST = R.FOREX<FX.COUNTERPARTY>
        PORTFOLIO.NO = R.FOREX<FX.PORTFOLIO.NUMBER>
        IF PORTFOLIO.NO = '' AND DEFAULT.FX THEN
            CALL SC.OL.VAL.PORT.SFX(FX.CUST,PORTFOLIO.NO)   ;* Get portfolio suffix from SEC.ACC.CUST list ; * CI_10046518
        END
    END ELSE
        FX.CUST = FIELD(SEC.ACC.NO,'-',1)
        PORTFOLIO.NO = FIELD(SEC.ACC.NO,'-',2)
    END
    IF SEC.ACC.NO # FX.CUST:'-':PORTFOLIO.NO THEN
        SECURITY.CUST = @FALSE
    END

    RETURN

*** </region>

*-----------------------------------------------------------------------------
*** <region name= GET.MARGIN.RATE>
GET.MARGIN.RATE:
*** <desc>Get margain rate </desc>

    IF YERR ELSE
        GOSUB TEST.SC.POS.ASSET.KEY
        MARGIN.RATE = ASSET.BY.CATEG.REC<SC.ABC.MARGIN.RATE>
    END

    IF MARGIN.RATE = '' THEN
        SCM.ERR = '' ; R.SC.CUST.MARGIN = ''
        CALL CACHE.READ('F.SC.CUSTOMER.MARGIN',SEC.ACC.NO,R.SCM,SCM.ERR)        ;* CI_10058751
        IF NOT(SCM.ERR) THEN
            GOSUB PRE.MARGIN.CALCULATION
        END
        IF MARGIN.RATE EQ '' THEN
            CALL CACHE.READ('F.SC.CUSTOMER.MARGIN',FX.CUST,R.SCM,SCM.ERR)       ;* CI_10058751
            GOSUB PRE.MARGIN.CALCULATION
        END
    END

    IF MARGIN.RATE EQ '' THEN
        R.ASSET.TYPE = ''     ;* CI_10007913 s
        YERR = ''
        CALL CACHE.READ('F.ASSET.TYPE',FX.ASSET.TYPE.CODE,R.ASSET.TYPE,YERR)    ;* CI_10058751
        MARGIN.RATE = R.ASSET.TYPE<SC.ASS.MARGIN.RATE>      ;* CI_10007913 e
    END

    RETURN

*** </region>

*-----------------------------------------------------------------------------
*** <region name= DELETE.FX.FROM.SCPAS.>
DELETE.FX.FROM.SCPAS.:
*** <desc>Delete FX contracts from SC.POS.ASSET </desc>

    LOOP
        REMOVE K.SECURITY.NO FROM ACC.LIST SETTING MORE.ACCS
        REMOVE COST.PRICE FROM COST.PRICE.LIST SETTING DUMMY
        REMOVE OLD.COST.PRICE FROM OLD.COST.PRICE.LIST SETTING DUMMY
    WHILE K.SECURITY.NO:MORE.ACCS
        IF K.SECURITY.NO[1,2] EQ 'FX' THEN
            IF OLD.SECURITY.NOS = '' THEN
                OLD.SECURITY.NOS = K.SECURITY.NO
                OLD.COST.PRICES = COST.PRICE
                PRE.CONV.COST.PRICES = OLD.COST.PRICE
            END ELSE
                OLD.SECURITY.NOS := FM:K.SECURITY.NO
                OLD.COST.PRICES := FM:COST.PRICE
                PRE.CONV.COST.PRICES := FM:OLD.COST.PRICE
            END
            *
            LOCATE K.SECURITY.NO IN R.SC.POS.ASSET(SC.PAS.SECURITY.NO)<1,1> SETTING CNT THEN
                FOR COWNT = 1 TO NO.FLDS
                    DEL R.SC.POS.ASSET(COWNT)<1,CNT>
                NEXT COWNT
                DONE.A.DELETE = @TRUE
            END
        END
    REPEAT          ;* CI_10007913 e
    IF (RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL') AND R.SC.POS.ASSET(SC.PAS.SECURITY.NO)<1,1> NE '' THEN
        GOSUB WRITE.SC.POS.ASSET.RECORD ; *Write SC.POS.ASSET record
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

    RETURN
*** </region>

*-----------------------------------------------------------------------------
*** <region name= PROCESS.AFTER.DELETE>
PROCESS.AFTER.DELETE:
*** <desc>Process SC.POS.ASSET after deletes </desc>

    K.SC.POS.ASSET = K.SC.VAL.POSITIONS
    GOSUB STORE.ASSETS
    IF R.SC.POS.ASSET(SC.PAS.SECURITY.NO) = '' THEN
        CALL F.DELETE(FN.SC.POS.ASSET,K.SC.VAL.POSITIONS)
        IF SOFT.PORTFOLIO THEN
            CALL SC.CASH.FLOW.UPD(K.SC.VAL.POSITIONS,DYN.R.SC.POS.ASSET,'DEL')
        END
        IF DEL.ARRAY = '' THEN
            DEL.ARRAY = K.SC.VAL.POSITIONS
        END ELSE
            DEL.ARRAY := FM:K.SC.VAL.POSITIONS
        END
    END

    RETURN
*** </region>

*-----------------------------------------------------------------------------
*** <region name= UPDATE.SC.VAL.POSITIONS>
UPDATE.SC.VAL.POSITIONS:
*** <desc>Update sc.val.positions after delete </desc>

    LOOP
        REMOVE DEL.KEY FROM DEL.ARRAY SETTING MORE.DELS
    WHILE DEL.KEY:MORE.DELS
        LOCATE DEL.KEY IN R.SC.VAL.POSITIONS<1> SETTING KEY.FOUND THEN
            DEL R.SC.VAL.POSITIONS<KEY.FOUND>
        END
    REPEAT          ;* CI_10007913 e

    RETURN
*** </region>
*-----------------------------------------------------------------------------

*** <region name= SPLIT.ONLINE.VAL.ID>
SPLIT.ONLINE.VAL.ID:
*** <desc>Split the incoming online valuation id in to portfolio id and transaction ids for processing </desc>

    SEC.ACC.NO = FIELD(ID.SEC.ACC.NO,'.',1)
    SC.POS.ASSET.KEY = FIELD(ID.SEC.ACC.NO,'*',1)
    OVF.LEN = LEN(ID.SEC.ACC.NO)
    OVF.DATA = FIELD(ID.SEC.ACC.NO,'*',2,OVF.LEN)

    RETURN
*** </region>


*-----------------------------------------------------------------------------

*** <region name= UPDATE.SAM.VAL.AMT.AND.MARG.AMT>
UPDATE.SAM.VAL.AMT.AND.MARG.AMT:
*** <desc>To update Valuation amt and Margin Amt of the transaction to the portfolio in SEC.ACC.MASTER file </desc>

    IF DO.TXN.DELETE THEN
        IF OLD.SEC.CCY NE REF.CCY THEN
            CCY1 = OLD.SEC.CCY
            CCY2 = REF.CCY
            BASE.CURR = ''; EXCHANGE = '' ; SELL.AMT.SET = ''
            BUY.AMT = OLD.EST.VAL
            IF BUY.AMT THEN
                GOSUB CONVERT.AMTS
            END
            OLD.EST.VAL = SELL.AMT
            BUY.AMT = '' ; BASE.CURR = ''; EXCHANGE = ''
            BUY.AMT = OLD.MARG.VAL
            IF BUY.AMT THEN
                GOSUB CONVERT.AMTS
                OLD.MARG.VAL =  SELL.AMT
            END
            R.SEC.ACC.MASTER<SC.SAM.VALUATION.AMT> -= OLD.EST.VAL
            R.SEC.ACC.MASTER<SC.SAM.MARGIN.VALUE> -= OLD.MARG.VAL
        END ELSE
            R.SEC.ACC.MASTER<SC.SAM.VALUATION.AMT> -= OLD.EST.VAL
            R.SEC.ACC.MASTER<SC.SAM.MARGIN.VALUE> -= OLD.MARG.VAL
        END
    END ELSE
        IF CCY NE REF.CCY THEN
            CCY1 = CCY
            CCY2 = REF.CCY
            BASE.CURR = ''; EXCHANGE = ''; SELL.AMT.SET = ''
            BUY.AMT = ESTIMATION
            IF BUY.AMT THEN
                GOSUB CONVERT.AMTS
                ESTIMATION = SELL.AMT
            END
            BUY.AMT = ''; BASE.CURR = ''; EXCHANGE = ''
            BUY.AMT = MARGIN.VAL<1>
            IF BUY.AMT THEN
                GOSUB CONVERT.AMTS
                MARGIN.VAL<1> =  SELL.AMT
            END
            R.SEC.ACC.MASTER<SC.SAM.VALUATION.AMT> += ESTIMATION
            R.SEC.ACC.MASTER<SC.SAM.MARGIN.VALUE> += MARGIN.VAL<1>
        END ELSE
            R.SEC.ACC.MASTER<SC.SAM.VALUATION.AMT> += ESTIMATION
            R.SEC.ACC.MASTER<SC.SAM.MARGIN.VALUE> += MARGIN.VAL<1>
        END
    END

    CALL F.WRITE(FN.SEC.ACC.MASTER,SEC.ACC.NO,R.SEC.ACC.MASTER)

    RETURN
*** </region>
*-----------------------------------------------------------------------------

*** <region name= UPDATE.OV.SC.VAL.POSITIONS>
UPDATE.OV.SC.VAL.POSITIONS:
*** <desc>Update SC.VAL.POSITIONS for online valuation </desc>

    IF (RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'OV.ONLINE.VAL.FINAL') THEN
        IF R.SC.POS.ASSET(SC.PAS.SECURITY.NO)<1,1> NE '' THEN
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
WRITE.SC.POS.ASSET.RECORD:
*** <desc>Write SC.POS.ASSET record </desc>

    MATBUILD DYN.R.SC.POS.ASSET FROM R.SC.POS.ASSET
    CALL F.WRITE(FN.SC.POS.ASSET,K.SC.VAL.POSITIONS,DYN.R.SC.POS.ASSET)

    RETURN
*** </region>

    END

