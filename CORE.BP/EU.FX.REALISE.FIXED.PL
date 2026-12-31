* Version 5 15/05/01  GLOBUS Release No. G12.0.00 29/06/01
*-----------------------------------------------------------------------------
* <Rating>766</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE EU.FX.REALISE.FIXED.PL
*
** This subroutine will realise Profit and Loss for Fixed Currency
** Forex deals. Realisation will take place only:
** - If the field REALISE.FIX.PL is set to Y in the FX record
** - If the 2 currencies are fixed and the fixed date is <= NWD
** - The deal is not mature
** The effect of realisign the P&L is to post to a different
** category in the case of RB and SP, and to complete the
** accruals for current deals
** No further accrual will be performed.
******************************************************************************************
* Modification details
******************************************************************************************
*
* 06/12/03 - EN_10002090
*            Company level parameters in a MB environment.
*            Used EB.READ.PARAMETER routine to read the REVALUATION.PARAMETER file
*
* 07/03/07 - EN_10003234
*            Modified to call DAS to select data.
*
* 14/06/07 - BG_100014209
*            Changes to called routines with incorrect number of arguments / non-existent routine.
*
*******************************************************************************************

    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.FOREX
    $INSERT I_F.REVALUATION.PARAMETER
    $INSERT I_F.STMT.ENTRY
    $INSERT I_F.POS.TRANSACTION
    $INSERT I_F.CURRENCY
    $INSERT I_F.DATES
    $INSERT I_F.DEALER.DESK
    $INSERT I_F.COMPANY
    $INSERT I_F.ACCOUNT.CLASS
    $INSERT I_DAS.COMMON
    $INSERT I_DAS.FOREX
*
    GOSUB INITIALISE
    GOSUB SELECT.FX.CONTRACTS
    GOSUB REALISE.PL
*
    RETURN
*
*---------------------------------------------------------------------
INITIALISE:
*==========
*
    LOCATE "FX" IN R.COMPANY(EB.COM.APPLICATIONS)<1,1> SETTING FX.POS ELSE
        GOTO PROGRAM.ABORT    ;* FX no installed
    END
*
    F.FOREX = ''
    YF.FOREX = 'F.FOREX'
    CALL OPF(YF.FOREX, F.FOREX)
*
    F.FOREX$HIS = ''
    CALL OPF("F.FOREX$HIS", F.FOREX$HIS)
*
    F.POS.TRANSACTION = ''
    CALL OPF("F.POS.TRANSACTION", F.POS.TRANSACTION)
*
    F.REVALUATION.PARAMETER = ''
    CALL OPF("F.REVALUATION.PARAMETER", F.REVALUATION.PARAMETER)
*
    REVAL.PARAMS = '' ; YERR = ''
*
    V = FX.AUDIT.DATE.TIME    ;* Used for accounting call
*
    CHECKFILE1 = "ACCOUNT.CLASS":FM:AC.CLS.CATEGORY
    RESSWAPCR = ''
    CALL DBR(CHECKFILE1, "RESSWAPCR", RESSWAPCR)
    RESSWAPDR = ''
    CALL DBR(CHECKFILE1, "RESSWAPDR", RESSWAPDR)
    RESFWDCR = ''
    CALL DBR(CHECKFILE1, "RESFWDCR", RESFWDCR)
    RESFWDDR = ''
    CALL DBR(CHECKFILE1, "RESFWDDR", RESFWDDR)
*
    ACCRUAL.LIST = ''         ;* Accrual information
    NO.OF.ACCRUALS = ''       ;* Number of ACCRUALS
*
    RETURN
*
*---------------------------------------------------------------------
SELECT.FX.CONTRACTS:
*==================
*
    ID.LIST = dasForexRealiseFixPlAndFixPlRealisedConditionSortedByCoCode
    THE.ARGS = ''
    TABLE.SUFFIX = ''
    CALL DAS ('FOREX', ID.LIST, THE.ARGS, TABLE.SUFFIX)
*
    RETURN
*
*--------------------------------------------------------------------
REALISE.PL:
*==========
*
* EN_10002090 /S
    CURR.COMP = ''
    PREV.COMP = ''
* EN_10002090 /E
    LOOP
        REMOVE FX.ID FROM ID.LIST SETTING YD
    WHILE FX.ID:YD
*
** Read the deal, check to see if each delivery is not mature
** if the 2 currencies are both fixed, and if PL has already
** been realised
*
        FX.REC = ''
        CALL F.READU("F.FOREX", FX.ID, FX.REC, F.FOREX, '', '')
        IF FX.REC THEN
*
* EN_10002090 /S
            CURR.COMP = FX.REC<FX.CO.CODE>
            IF PREV.COMP NE CURR.COMP THEN
                GOSUB READ.REVAL.PARAM
            END
* EN_10002090 /E
            FIXING.DATE = ''
            CCY1.FIX.DATE = '' ; CCY1 = FX.REC<FX.CURRENCY.BOUGHT>
            CALL DBR("CURRENCY":FM:EB.CUR.FIXED.START.DATE, CCY1, CCY1.FIX.DATE)
*
            CCY2.FIX.DATE = '' ; CCY2 = FX.REC<FX.CURRENCY.SOLD>
            CALL DBR("CURRENCY":FM:EB.CUR.FIXED.START.DATE, CCY2, CCY2.FIX.DATE)
*
            BEGIN CASE
            CASE FX.REC<FX.VALUE.DATE.BUY> < R.DATES(EB.DAT.NEXT.WORKING.DAY)   ;* Matures or maturing before tomorrow
*
            CASE FX.REC<FX.VALUE.DATE.SELL> < R.DATES(EB.DAT.NEXT.WORKING.DAY)  ;* Matures or maturing before tomorrow
*
            CASE CCY1.FIX.DATE = ''     ;* Currency is not fixed, ignore
*
            CASE CCY2.FIX.DATE = ''     ;* Currency is not fixed, ignore
*
            CASE CCY1.FIX.DATE > R.DATES(EB.DAT.NEXT.WORKING.DAY)     ;* Forward fixing date, ignore
*
            CASE CCY2.FIX.DATE > R.DATES(EB.DAT.NEXT.WORKING.DAY)     ;* Forward fixing date, ignore
*
            CASE 1  ;* We can do some fixing
                FIXING.DATE = CCY1.FIX.DATE
                IF CCY2.FIX.DATE GT FIXING.DATE THEN
                    FIXING.DATE = CCY2.FIX.DATE
                END
*
            END CASE
*
            IF FIXING.DATE THEN
*
** Change REVAL category for each POS.TRANSACTION related to each delivery which is
** still current
*
                GOSUB DETERMINE.REVAL.PARAMS
                IF NOT(MISSING.FIX.PARAMS) THEN   ;* We have parameters defined
                    GOSUB FX.CONTRACT.INIT
*
** Perform the accruals up to the maturity date for deals
*
                    IF FX.REC<FX.REVALUATION.TYPE> MATCHES 'IN':VM:'SL':VM:'IH':VM:'SF' THEN
                        GOSUB COMPLETE.ACCRUALS
                    END
*
                    DEL.CNT = DCOUNT(FX.REC<FX.DEL.DATE.BUY>,VM)
                    FOR IND = 1 TO DEL.CNT
*
                        BEGIN CASE
                        CASE FX.REC<FX.DEL.DATE.BUY, IND> < R.DATES(EB.DAT.NEXT.WORKING.DAY)        ;* Ignore
*
                        CASE FX.REC<FX.DEL.DATE.SELL, IND> < R.DATES(EB.DAT.NEXT.WORKING.DAY)
*
                        CASE 1          ;* Look at pos transaction
*
                            POS.TXN.ID = FX.ID:DEL.CNT
                            POS.TXN.REC = ''
                            CALL F.READU("F.POS.TRANSACTION", POS.TXN.ID, POS.TXN.REC, F.POS.TRANSACTION, '', '')
                            IF POS.TXN.REC THEN
*
                                GOSUB CALCULATE.PROFIT.LOSS
                                GOSUB BACKOUT.OLD.REVAL
                                GOSUB POST.REALISED.REVAL
                                GOSUB UPDATE.POS.TRANSACTION
*
                            END ELSE
                                CALL F.RELEASE("F.POS.TRANSACTION", POS.TXN.ID, POS.TXN.REC)
                            END
*
                        END CASE
*
                    NEXT IND
*
** Call accounting and update the FX record
*
                    GOSUB FINAL.UPDATES
*
                END ELSE
*
                    EXCEP.MESS = 'FIXED P&L NOT DEFINED IN REVALUATION PARAMETER FOR ':REV.TYPE
                    GOSUB RAISE.EXCEPTION
                    GOSUB RELEASE.FX.RECORD
*
                END
*
            END ELSE
                GOSUB RELEASE.FX.RECORD
            END
        END
*
        PREV.COMP = CURR.COMP ;* EN_10002090 S/E
    REPEAT
*
** If there have been accruals produce an additional accrual report
*
    IF NO.OF.ACCRUALS THEN
* EOD.ACCRUALS.PRINT is a reporting routine. This can be directly called here or be attached
* in the Batch process to run as a EB.PRINT job.
        CALL EOD.ACCRUALS.PRINT
    END
*
    RETURN
*
*--------------------------------------------------------------------------------------
DETERMINE.REVAL.PARAMS:
*======================
** Determine the category codes etc for the type of contract being
** revalued
*
    IF FX.REC<FX.REVALUATION.TYPE> = "RB" THEN
        REV.TYPE = 'FX.RB'
    END ELSE
        REV.TYPE = 'FX.SP'
    END
*
    MISSING.FIX.PARAMS = ''   ;* Set if we are missing P&L codes etc
    LOCATE REV.TYPE IN REVAL.PARAMS<REVAL.P.APPLIC.ID,1> SETTING REV.POS THEN
        PROFIT.CAT = REVAL.PARAMS<REVAL.P.PRFT.CATEG, REV.POS>
        PROFIT.INT.CAT = REVAL.PARAMS<REVAL.P.PRFT.INT.CATEG, REV.POS>
        FIX.PROFIT.CAT = REVAL.PARAMS<REVAL.P.PRFT.FIX.CAT, REV.POS>
        FIX.PROFIT.INT.CAT = REVAL.PARAMS<REVAL.P.PRFT.FIX.INT.CT, REV.POS>
        LOSS.CAT = REVAL.PARAMS<REVAL.P.LOSS.CATEG, REV.POS>
        LOSS.INT.CAT = REVAL.PARAMS<REVAL.P.LOSS.INT.CATEG, REV.POS>
        FIX.LOSS.CAT = REVAL.PARAMS<REVAL.P.LOSS.FIX.CAT, REV.POS>
        FIX.LOSS.INT.CAT = REVAL.PARAMS<REVAL.P.LOSS.FIX.INT.CT, REV.POS>
        PROFIT.CR.TXN = REVAL.PARAMS<REVAL.P.PRFT.CR.TXN.CD, REV.POS>
        PROFIT.DB.TXN = REVAL.PARAMS<REVAL.P.PRFT.DB.TXN.CD, REV.POS>
        LOSS.CR.TXN = REVAL.PARAMS<REVAL.P.LOSS.CR.TXN.CD, REV.POS>
        LOSS.DB.TXN = REVAL.PARAMS<REVAL.P.LOSS.DB.TXN.CD, REV.POS>
        BOOK.PROFITS = REVAL.PARAMS<REVAL.P.BOOK.PROFITS, REV.POS>
        SYS.CODE = REVAL.PARAMS<REVAL.P.REVAL.SYS.ID, REV.POS>
*
** Check all the fixing parameters are defined, if not we can't progress
** so we'll just record an execption
*
        BEGIN CASE
        CASE FIX.PROFIT.CAT = ''
            MISSING.FIX.PARAMS = 1
        CASE FIX.PROFIT.INT.CAT = ''
            MISSING.FIX.PARAMS = 1
        CASE FIX.LOSS.CAT = ''
            MISSING.FIX.PARAMS = 1
        CASE FIX.LOSS.INT.CAT = ''
            MISSING.FIX.PARAMS = 1
        END CASE
*
    END ELSE
        TEXT = "Application & MISSING from REVALUATION.PARAMETER":FM:REV.TYPE
        GOTO FATAL.ERROR
    END
*
    RETURN
*
*----------------------------------------------------------------------------------------
FX.CONTRACT.INIT:
*================
** Initialise totals and basic entry details for the contract
*
    MATPARSE R.NEW FROM FX.REC          ;* Put into R.new so thath accrual details are updated
    ID.NEW = FX.ID
*
    ENTRIES = ''
    ACCR.ENTRIES = ''
*
    STD.ENTRY = ''
    STD.ENTRY<AC.STE.OUR.REFERENCE> = FX.ID
    STD.ENTRY<AC.STE.TRANS.REFERENCE> = FX.ID
    STD.ENTRY<AC.STE.SYSTEM.ID> = SYS.CODE
    STD.ENTRY<AC.STE.COMPANY.CODE> = ID.COMPANY
    STD.ENTRY<AC.STE.CUSTOMER.ID> = FX.REC<FX.COUNTERPARTY>
    STD.ENTRY<AC.STE.CURRENCY.MARKET> = FX.REC<FX.CURRENCY.MARKET>
*
    DEPT = ''       ;* Department for reval
    DESK = FX.REC<FX.DEALER.DESK>
    CALL DBR("DEALER.DESK":FM:FX.DD.DEPT, DESK, DEPT)
    IF ETEXT THEN
        TEXT = 'UNABLE TO READ DEALER DESK &':FM:DESK
        GOTO FATAL.ERROR
    END
*
    RETURN
*
*-------------------------------------------------------------------------------
CALCULATE.PROFIT.LOSS:
*=====================
** Determine the difference between original amounts and the latest
** Builds the following figure for side 1 and 2
**  CCY n  - The currency
**  REVAL.AMTn - Local amount
**  CCY.AMTn - Amount in CCYn
**  REV.AMTn - Amount converted to revaluation currency
*
    CCY1 = POS.TXN.REC<POS.TXN.CURRENCY.1>
    CCY2 = POS.TXN.REC<POS.TXN.CURRENCY.2>
    REVAL.AMT1 = POS.TXN.REC<POS.TXN.LCY.AMOUNT.1> - POS.TXN.REC<POS.TXN.OLD.LCY.AMOUNT.1>          ;* Local equiv
    REVAL.AMT2 = POS.TXN.REC<POS.TXN.LCY.AMOUNT.2> - POS.TXN.REC<POS.TXN.OLD.LCY.AMOUNT.2>          ;* Local equiv
    CCY.AMT1 = POS.TXN.REC<POS.TXN.AMOUNT.1> - POS.TXN.REC<POS.TXN.OLD.AMOUNT.1>          ;* Foreign amt revalued
    CCY.AMT2 = POS.TXN.REC<POS.TXN.AMOUNT.2> - POS.TXN.REC<POS.TXN.OLD.AMOUNT.2>          ;* Foreign amt revalued
    REV.AMT1 = POS.TXN.REC<POS.TXN.RVL.AMOUNT.1> - POS.TXN.REC<POS.TXN.OLD.RVL.AMOUNT.1>  ;* Reval ccy equiv
    REV.AMT2 = POS.TXN.REC<POS.TXN.RVL.AMOUNT.1> - POS.TXN.REC<POS.TXN.OLD.RVL.AMOUNT.1>  ;* Reval ccy equiv
*
    RETURN
*
*----------------------------------------------------------------------------------------
BACKOUT.OLD.REVAL:
*=================
** Reverse out the old revaluation figures. We need to check to see if the deal type
** books reval at all (Set at SPOT / FWD level on REVAL PARAMS) or if there is a profit
** if we book unrealised profits, obviously if we don't then don't reverse it
*
    BACKOUT = 1     ;* Flag to denote we are reversing
*
** Look at Side 1 first
*
    BEGIN CASE
    CASE FX.REC<FX.REVALUATION.TYPE> = "RB" AND REVAL.PARAMS<REVAL.P.FWD.REVAL.BOOKING> = 'NO'      ;* No backout
*
    CASE FX.REC<FX.REVALUATION.TYPE> NE "RB" AND REVAL.PARAMS<REVAL.P.SPOT.REVAL.BOOKING> = "NO"    ;* No backout
*
    CASE REVAL.AMT1 GT 0 AND BOOK.PROFITS NE 'YES'          ;* We made a profit but don't book it
*
    CASE NOT(REVAL.AMT1)      ;* No profit or loss
*
    CASE 1          ;* Something to reverse
        LCY.AMT = REVAL.AMT1
        FCY.AMT = CCY.AMT1
        RVL.AMT = REV.AMT1
        CCY = CCY1
        GOSUB BUILD.ENTRY
*
    END CASE
*
** Look at Side 2
*
    BEGIN CASE
    CASE FX.REC<FX.REVALUATION.TYPE> = "RB" AND REVAL.PARAMS<REVAL.P.FWD.REVAL.BOOKING> = 'NO'      ;* No backout
*
    CASE FX.REC<FX.REVALUATION.TYPE> NE "RB" AND REVAL.PARAMS<REVAL.P.SPOT.REVAL.BOOKING> = "NO"    ;* No backout
*
    CASE REVAL.AMT2 GT 0 AND BOOK.PROFITS NE 'YES'          ;* We made a profit but don't book it
*
    CASE NOT(REVAL.AMT2)      ;* No profit or loss
*
    CASE 1          ;* Something to reverse
*
        LCY.AMT = REVAL.AMT2
        FCY.AMT = CCY.AMT2
        RVL.AMT = REV.AMT2
        CCY = CCY2
        GOSUB BUILD.ENTRY
*
    END CASE
*
    RETURN
*
*----------------------------------------------------------------------------------------
POST.REALISED.REVAL:
*=================
** Post the realised profit and loss figure
*
    BACKOUT = ''    ;* Flag to denote we are reversing
*
** Look at Side 1 first
*
    BEGIN CASE
    CASE NOT(REVAL.AMT1)      ;* No profit or loss
*
    CASE 1          ;* Something to post
        LCY.AMT = REVAL.AMT1
        FCY.AMT = CCY.AMT1
        RVL.AMT = REV.AMT1
        CCY = CCY1
        GOSUB BUILD.ENTRY
*
    END CASE
*
** Look at Side 2
*
    BEGIN CASE
    CASE NOT(REVAL.AMT2)      ;* No profit or loss
*
    CASE 1          ;* Something to post
*
        LCY.AMT = REVAL.AMT2
        FCY.AMT = CCY.AMT2
        RVL.AMT = REV.AMT2
        CCY = CCY2
        GOSUB BUILD.ENTRY
*
    END CASE
*
    RETURN
*
*----------------------------------------------------------------------------------------
BUILD.ENTRY:
*===========
** Raise P&L for profit/loss, Exchadj for other side
*
    BEGIN CASE
    CASE LCY.AMT GT 0 AND BACKOUT
        PL.CAT = PROFIT.CAT
        INT.CAT = PROFIT.INT.CAT
        PL.TXN = PROFIT.DB.TXN
        AC.TXN = PROFIT.CR.TXN
    CASE LCY.AMT GT 0         ;* Realised posting
        PL.CAT = FIX.PROFIT.CAT
        INT.CAT = FIX.PROFIT.INT.CAT
        PL.TXN = PROFIT.CR.TXN
        AC.TXN = PROFIT.DB.TXN
    CASE LCY.AMT LT 0 AND BACKOUT
        PL.CAT = LOSS.CAT
        INT.CAT = LOSS.INT.CAT
        PL.TXN = PROFIT.CR.TXN
        AC.TXN = PROFIT.DB.TXN
    CASE 1          ;* Realised loss
        PL.CAT = FIX.LOSS.CAT
        INT.CAT = FIX.LOSS.INT.CAT
        PL.TXN = PROFIT.DB.TXN
        AC.TXN = PROFIT.CR.TXN
    END CASE
*
** if we're backing out we should reverse the sign of the amounts
*
    IF BACKOUT THEN
        LCY.AMT = LCY.AMT * -1
        FCY.AMT = FCY.AMT * -1
        RVL.AMT = RVL.AMT * -1
    END
*
    ENTRY = STD.ENTRY         ;* Add basic details
    ENTRY<AC.STE.PL.CATEGORY> = PL.CAT
    ENTRY<AC.STE.TRANSACTION.CODE> = PL.TXN
    ENTRY<AC.STE.AMOUNT.LCY> = LCY.AMT
    IF REVAL.PARAMS<REVAL.P.REVAL.CCY> THEN
        ENTRY<AC.STE.CURRENCY> = REVAL.PARAMS<REVAL.P.REVAL.CCY>
        IF REVAL.PARAMS<REVAL.P.REVAL.CCY> NE LCCY THEN
            ENTRY<AC.STE.AMOUNT.FCY> = RVL.AMT
        END
    END ELSE
        ENTRY<AC.STE.CURRENCY> = LCCY
***!         IF CCY NE LCCY THEN
***!            ENTRY<AC.STE.AMOUNT.FCY> = FCY.AMT
***!         END
    END
*
    IF ENTRY<AC.STE.AMOUNT.FCY> THEN
        EXCH.RATE = '' ; FCY = ENTRY<AC.STE.CURRENCY>
        AMT.IN.FCY = ENTRY<AC.STE.AMOUNT.FCY>
        CALL CALC.ERATE.LOCAL(LCY.AMT, FCY, AMT.IN.FCY, EXCH.RATE)
        ENTRY<AC.STE.EXCHANGE.RATE> = EXCH.RATE
    END
*
    ENTRY<AC.STE.ACCOUNT.OFFICER> = DEPT
    ENTRY<AC.STE.PRODUCT.CATEGORY> = FX.REC<FX.CATEGORY.CODE>
*
    ENTRIES<-1> = LOWER(ENTRY)
*
** Build the Internal account entry
*
    ENTRY = STD.ENTRY
    ENTRY<AC.STE.ACCOUNT.NUMBER> = LCCY:INT.CAT:FMT(DEPT,"4'0'R")
    ENTRY<AC.STE.TRANSACTION.CODE> = AC.TXN
    ENTRY<AC.STE.AMOUNT.LCY> = LCY.AMT * -1       ;* Reverse the sign
***!      IF REVAL.PARAMS<REVAL.P.REVAL.CCY> THEN
***!         ENTRY<AC.STE.CURRENCY> = REVAL.PARAMS<REVAL.P.REVAL.CCY>
***!      END ELSE
***!         ENTRY<AC.STE.CURRENCY> = CCY
***!      END
*
    ENTRIES<-1> = LOWER(ENTRY)
*
    RETURN
*
*--------------------------------------------------------------------------------------
UPDATE.POS.TRANSACTION:
*======================
** Add the PL realisation date
*
    POS.TXN.REC<POS.TXN.PL.REALISE.DATE> = TODAY
    CALL F.WRITE("F.POS.TRANSACTION", POS.TXN.ID, POS.TXN.REC)
*
    RETURN
*
*----------------------------------------------------------------------------------------
FINAL.UPDATES:
*=============
** Call EB.ACCOUNTING
** and update the FX record with the information
*
    CALL EB.ACCOUNTING("PL.REALISE", "SAO", ENTRIES, '')
*
    CALL F.WRITE("F.FOREX$HIS", FX.ID:";":FX.REC<FX.CURR.NO>, FX.REC) ;* Old record
    MATBUILD FX.REC FROM R.NEW
    FX.REC<FX.FIX.PL.REALISED> = TODAY  ;* Stamp with Today's date
    CALL F.WRITE("F.FOREX", FX.ID, FX.REC)
*
    RETURN
*
*-----------------------------------------------------------------------------------------
COMPLETE.ACCRUALS:
*=================
** Call the FX.EOD.ACCRUAL.PROCESS routine to accrue up to maturity
*
    V$DATE = FX.REC<FX.VALUE.DATE.BUY>
    IF FX.REC<FX.VALUE.DATE.SELL> LT FX.REC<FX.VALUE.DATE.BUY> THEN
        V$DATE = FX.REC<FX.VALUE.DATE.SELL>
    END
*
    CALL FX.EOD.ACCRUAL.PROCESS(V$DATE, RESSWAPCR, RESSWAPDR, RESFWDCR, RESFWDDR, ACCR.ENTRIES, ACCRUAL.LIST, NO.OF.ACCRUALS, '', ER)
    ENTRIES = ACCR.ENTRIES    ;* Raise accounting later
*
    RETURN
*
*-------------------------------------------------------------------------------
RELEASE.FX.RECORD:
*=================
*
    CALL F.RELEASE("F.FOREX", FX.ID, F.FOREX)
*
    RETURN
*
*--------------------------------------------------------------------------------
RAISE.EXCEPTION:
*===============
*
    CALL EXCEPTION.LOG("S",
    "EU",
    "EU.FX.REALISE.FIXED.PL",
    "FOREX",
    "900",
    "",
    YF.FOREX,
    FX.ID,
    "",
    EXCEP.MESS,
    R.NEW(FX.ACCOUNT.OFFICER))
*
    RETURN
*
* EN_10002090 /S
READ.REVAL.PARAM:
*================
    Y.REVAL.PARAM.ID = ''
    CALL EB.READ.PARAMETER("F.REVALUATION.PARAMETER",'N','',REVAL.PARAMS,Y.REVAL.PARAM.ID,F.REVALUATION.PARAMETER,YERR)
    IF YERR THEN
        TEXT = 'MISSING REVALUATION PARAMETER FILE'
        GOSUB FATAL.ERROR
    END
    RETURN
* EN_10002090 /E
*----------------------------------------------------------------------------------------
PROGRAM.ABORT:
*=============
*
    RETURN TO PROGRAM.ABORT
*
*-------------------------------------------------------------------------------

FATAL.ERROR:
*===========
*
    CALL FATAL.ERROR("EU.FX.REALISE.FIXED.PL")
    RETURN
*
END

