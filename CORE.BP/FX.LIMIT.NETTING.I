* Version n dd/mm/yy  GLOBUS Release No. 200508 30/06/05
*-----------------------------------------------------------------------------
* <Rating>5203</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE FX.LIMIT.NETTING.I(PREF.NO,PLIM.CCY,PTXN.DATE,PTXN.REF,PTXN.CCY,TXN.AMT,POTHER.CCY,OTHER.AMT,MAT MLIM.REC,MAT MLIM.DAILY.OS,PCALL.ID,YEXIT.PROGRAM,YLIM.KEY,PRETURN.CODE,YREVAL.IND,YOS.CCY,YOS.AMT)
*
********************************************************************
* MODIFICATION.LOG:
*******************
* 28/08/03 - EN_10001975.
*             New routine for calculating netting in FX transactions.
*             This routine will be invoked when it is attached in LIMIT.PARAMETER
*             for the product refernces specified in it and LIMIT.NETTING.PARAM record
*             is set up.
*
* 06/0CT/03 - BG_100005312
*             Changes done for reverse/deleting the transaction.
*             Called  EB.ROUND.AMOUNT for all the amount fields
*
* 10/10/03 - EF_83
*            Reality type LOCATE warining in Universe. Also changed ERR to
*            ETEXT in READV stmt.
*
* 28/10/03 - BG_100005517
*            1) Changes done to pick up the default LIMIT.REFERENCE "ALL"
*            2) Changes done for RECALC.ONLINE EQ 'Y'.
*
* 18/11/03 - BG_100005679
*            Changes done to avoid the wrong updation while delete/reverse
*            the transaction.
*
* 09/01/04 - CI_10016439
*            The PREF.NO is not assigned properly, due to which the Locate
*            statement fails to get the proper Netting type etc.
*
* 11/02/04 - CI_10017523
*             For Paired Netting - Value date is accounted.
*
* 19/03/04 - CI_10018254
*          - To allow FX netting even at product level.(Products without
*          - reference child)
*
* 10/06/04 - CI_10020506
*            Limit Percentage specified in limit.reference is not considered by the
*            product and sub-product limit, which has a global limit as its parent.
*            This happens only when routine "FX.Limit.Netting.I" is attached in limit
*            parameter.The problem is because, in FX.LIMIT.NETTING.I Limit reference is
*            read with the ID without trimming the global component.So changes
*            done to solve the issue.
*
* 12/07/04 - CI_10021253
*            Total Os amount is not updating properly for the netting types
*            'MULTI' and 'PAIRED'
*
* 06/08/04 - CI_10021881
*            On maturity of FX contract the Total Os amount doesn't
*            get update properly.
*
* 15/03/06 - CI_10039726
*            Locate correct Limit reference in LIMIT.NETTING.PARAM
*            in case of global limits to process correctly.
*
* 14/12/06 - CI_10046086
*            Code review changes done.
*
* 28/02/07 - BG_10003212
*            All select statements are replaced with DAS to ensure that all applications
*            go through a single framework for the querys being raised against the database
*
* 13/03/07 - CI_10047787
*            Product Limit record(eg 1000) does not updated correctly if it has more than
*            one sub product(1010 and 1020).
*            OS amount for the product line is obtained from READ.LIMIT.FX.PROFIT.LOSS if the
*            product has sub products (Child refs). In this case consider the other sub products
*            PL OS amount if any exist.
*********************************************************************************************
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.DATES
    $INSERT I_F.LIMIT
    $INSERT I_F.CUSTOMER
    $INSERT I_F.CURRENCY
    $INSERT I_F.COMPANY
    $INSERT I_F.LIMIT.REFERENCE
    $INSERT I_F.LIMIT.PARAMETER
    $INSERT I_F.LIMIT.DAILY.OS
    $INSERT I_F.LIMIT.FX.PROFIT.LOSS
    $INSERT I_F.LIMIT.NETTING.PARAM
    $INSERT I_F.FOREX
    $INSERT I_DAS.COMMON
    $INSERT I_DAS.LIMIT.DAILY.OS
***********************************************************************

    IF NOT(RUNNING.UNDER.BATCH) AND APPLICATION <> 'FOREX' THEN
        RETURN      ;* Proceed only if application is Forex.
    END

    GOSUB INITIALISE          ;* initialise & open all relevant files.
*
    IF NOT(RUNNING.UNDER.BATCH) THEN    ;* during ONLINE
        GOSUB PROCESS.ONLINE
    END ELSE        ;* during BATCH
        GOSUB PROCESS.BATCH
    END
*
    IF UPDATE.PL THEN         ;* write live file
        IF YLIM.KEY = FX.LIMIT.ID THEN  ;* write it only for sub product limits
            MLIM.FX.PL(LI.FX.REVAL.DATE) = R.DATES(EB.DAT.TODAY)
            CALL F.MATWRITE("F.LIMIT.FX.PROFIT.LOSS",FX.LIMIT.ID,MAT MLIM.FX.PL,LI.FX.LIMIT.OS.AMT)
        END
        YOS.CCY = PLIM.CCY
        OLD.OS.AMT = MLIM.REC(LI.TOTAL.OS)
        YOS.AMT = OS.AMT - OLD.OS.AMT
    END

* This para is used the entire LIMIT.FX.PROFIT.LOSS record is getting deleted.
* ie Whenever the both SELL and BUY positions have the values zero.

    IF PCALL.ID ='DEL' THEN
        GOSUB DEL.RECORD
    END

    RETURN

*----------
INITIALISE:
*----------
*
    GOSUB OPEN.FILES

    YLIM.REF = FIELD(YLIM.KEY,'.',2) +0
    IF LEN(YLIM.REF) > 4 THEN
        YLIM.REF = YLIM.REF[4]
    END

*  Check if YLIM.REF has REFERENCE.CHILD defined in LIMIT.REFERENCE.
* If NO, set SUBPDT.FLAG = 1, in order to allow FX netting for SUB.PRODUCT(1010)
* and PRODUCTS(1400- without reference.child)
*
    YREF.CHILD = '' ; SUBPDT.FLAG = '' ; YREAD.ERR = ''
    CALL F.READ(FN.LIMIT.REFERENCE,YLIM.REF,R.LIMIT.REFERENCE,F.LIMIT.REFERENCE,YREAD.ERR)
    YREF.CHILD = R.LIMIT.REFERENCE<LI.REF.REFERENCE.CHILD>
*
    IF NOT(YREF.CHILD) THEN
        SUBPDT.FLAG = 1
    END

    DIM MLIM.FX.PL(LI.FX.LIMIT.OS.AMT)
    MAT MLIM.FX.PL = ''

    DIM MLIM.DAILY.OS(LI.DAILY.OS.CLEAN.RISK.AVAIL)

    DIM LIM.DAILY.OS(LI.DAILY.OS.CLEAN.RISK.AVAIL)
    MAT LIM.DAILY.OS = ''
*
    BUY.AMT = '' ; SEL.AMT = ''
    TEMP.TOT.NET.CCY = '' ; TEMP.TOT.BUY.CCY = ''
    TOT.VAL.DATES = ''
    CNT.BUY.POS = '' ; LIM.PL.AMT = ''

    VALUE.DATE = PTXN.DATE
    BUY.CCY = POTHER.CCY
    SEL.CCY = PTXN.CCY
*
    LOSS.AMT = ''  ;  CUS.PROFIT = ''
    UPDATE.PL = ''  ; CUS.LOSS.PERC = ''
    CUS.PROFIT.PERC = ''
    LIM.DAILY.KEY = '' ; NO.OF.NETS = ''

    IF PCALL.ID = 'DEL' THEN  ;* reversal & deletion of txn
        DEL.SET = 1
        OTHER.AMT = OTHER.AMT * -1
    END ELSE
        DEL.SET = 0
    END
    BUY.AMT = OTHER.AMT * -1  ;  SEL.AMT = TXN.AMT * -1

*--- GET LOCAY CCY FOR THE COMPANY
    LOCAL.CCY = R.COMPANY(EB.COM.LOCAL.CURRENCY)
    GOSUB GET.CCY.MKT
*
    IF YLIM.REF[2] = "00" THEN
        YLIM.REF = PREF.NO[4] +0
    END

    CALL F.READ(FN.LIMIT.REFERENCE,YLIM.REF,R.LIMIT.REFERENCE,F.LIMIT.REFERENCE,YREAD.ERR)
    YPERC = R.LIMIT.REFERENCE<LI.REF.LIMIT.PERCENTAGE>
*
* form id for reading the live file LIMIT.FX.PROFIT.LOSS
*
    READ.ERR = ''
    FX.LIMIT.ID = FIELD(YLIM.KEY,'.',1):'.':FMT(PREF.NO,"7'0'R"):'.':FIELD(YLIM.KEY,'.',3)
    IF FIELD(YLIM.KEY,'.',4) THEN
        FX.LIMIT.ID = FX.LIMIT.ID:'.':FIELD(YLIM.KEY,'.',4) ;* for customer limits.
    END
*
* Read the live file , if present set a flag.
*
    FILE.FOUND = '' ;* flag to set if read satisfy.
    CALL F.MATREAD("F.LIMIT.FX.PROFIT.LOSS",FX.LIMIT.ID,MAT MLIM.FX.PL,LI.FX.LIMIT.OS.AMT,F.LIMIT.FX.PROFIT.LOSS,READ.ERR)
    IF NOT(READ.ERR) THEN
        FILE.FOUND = 1        ;* set FILE.FOUND to 1 , if found.
    END
*
    SAVE.PREF.NO = PREF.NO  ; PREF.NO = PREF.NO[4]
    GOSUB READ.LIMIT.NETTING.PARAM
    PREF.NO = SAVE.PREF.NO

    IF NOT(RUNNING.UNDER.BATCH) THEN
        IF RECALC.ONLINE = 'YES' AND SUBPDT.FLAG THEN
            MAT MLIM.FX.PL = ''
        END
    END
    RETURN

*----------
PROCESS.ONLINE:
*--------------
    IF SUBPDT.FLAG THEN       ;* for sub product limit
        GOSUB MAIN.PROCESS    ;* Main processing para
    END ELSE
        GOSUB READ.LIMIT.FX.PROFIT.LOSS ;* product limit
    END

    RETURN

*-------------
PROCESS.BATCH:
*-------------

* During Batch the Main process should get invoked only for the subproduct limit
* to avoid the wrong updation of Os amount in Product limit. eg (1035.0001000.01)
    IF SUBPDT.FLAG THEN
        GOSUB MAIN.PROCESS
    END
    IF FILE.FOUND THEN
        GOSUB READ.LIMIT.FX.PROFIT.LOSS
    END

    RETURN

*----------
OPEN.FILES:
*----------
* INITILAISE AND OPEN ALL RELEVANT FILES
*
    FN.LIMIT.REFERENCE = 'F.LIMIT.REFERENCE'
    F.LIMIT.REFERENCE = ''
    CALL OPF(FN.LIMIT.REFERENCE,F.LIMIT.REFERENCE)

    FN.LIMIT.NETTING.PARAM = 'F.LIMIT.NETTING.PARAM'
    F.LIMIT.NETTING.PARAM = ''
    CALL OPF(FN.LIMIT.NETTING.PARAM,F.LIMIT.NETTING.PARAM)
*
    FN.LIMIT.FX.PROFIT.LOSS = 'F.LIMIT.FX.PROFIT.LOSS'
    F.LIMIT.FX.PROFIT.LOSS = ''
    CALL OPF(FN.LIMIT.FX.PROFIT.LOSS,F.LIMIT.FX.PROFIT.LOSS)
*
    FN.LIMIT.TXNS = 'F.LIMIT.TXNS'
    F.LIMIT.TXNS = ''
    CALL OPF(FN.LIMIT.TXNS,F.LIMIT.TXNS)
*
    FN.LIMIT.DAILY.OS = 'F.LIMIT.DAILY.OS'
    F.LIMIT.DAILY.OS = ''
    CALL OPF(FN.LIMIT.DAILY.OS,F.LIMIT.DAILY.OS)
*
    FN.FORWARD.RATES = 'F.FORWARD.RATES'
    F.FORWARD.RATES = ''
    CALL OPF(FN.FORWARD.RATES,F.FORWARD.RATES)
*
    FN.CURRENCY = 'F.CURRENCY'
    F.CURRENCY = ''
    CALL OPF(FN.CURRENCY,F.CURRENCY)
*
    FN.FOREX = 'F.FOREX'
    F.FOREX = ''
    CALL OPF(FN.FOREX,F.FOREX)
*
    FN.FOREX$NAU = 'F.FOREX$NAU'
    F.FOREX$NAU = ''
    CALL OPF(FN.FOREX$NAU,F.FOREX$NAU)
*
    FN.LIMIT.LINES = 'F.LIMIT.LINES'
    FV.LIMIT.LINES = ''
    CALL OPF(FN.LIMIT.LINES,FV.LIMIT.LINES)
*
    RETURN

*------------------------
READ.LIMIT.NETTING.PARAM:
*------------------------
* Read the LIMIT.NETTING.PARAM , get all the details( type of netting , percentage to be applied,
* Revaluation to be done for all the contracts etc....)
*
* try to get customer specific details if a LIMIT.NETTING.PARAM rec exists for the customer.
*
    R.LIMIT.NETING.PARAM = '' ; READ.ERR = ''
    CALL F.READ(FN.LIMIT.NETTING.PARAM,FIELD(YLIM.KEY,'.',1),R.LIMIT.NETTING.PARAM,F.LIMIT.NETTING.PARAM,READ.ERR)
    IF NOT(READ.ERR) THEN
        LIMIT.PRODUCT = R.LIMIT.NETTING.PARAM<LI.NP.LIMIT.REFERENCE>
        FOUND = ''
        GOSUB POPULATE.PARAMS
    END ELSE
*
*else get the SYSTEM record.
*
        CALL F.READ(FN.LIMIT.NETTING.PARAM,'SYSTEM',R.LIMIT.NETTING.PARAM,F.LIMIT.NETTING.PARAM,READ.ERR)
*
        LIMIT.PRODUCT = R.LIMIT.NETTING.PARAM<LI.NP.LIMIT.REFERENCE>
        FOUND = ''
        GOSUB POPULATE.PARAMS
    END
*
* This values are used when RECALC.ONLINE set to N, while
* reversing or deleting the existing contract
    OLD.TOT.CUS.PROFIT = MLIM.FX.PL(LI.FX.TOTAL.CUS.PROFIT)
    OLD.TOT.CUS.LOSS = MLIM.FX.PL(LI.FX.TOTAL.CUS.LOSS)
    OLD.TOT.CUS.PL = MLIM.FX.PL(LI.FX.TOTAL.CUS.PL)
    OLD.TOT.OS.AMT = MLIM.FX.PL(LI.FX.LIMIT.OS.AMT)
*
    RETURN

*---------------
POPULATE.PARAMS:
*---------------

* check  values are defined for the limit reference.
    LOCATE PREF.NO IN LIMIT.PRODUCT<1,1> SETTING FOUND THEN
        NETTING.TYPE = R.LIMIT.NETTING.PARAM<LI.NP.NETTING.TYPE,FOUND>          ;*can be NONE/PAIRED/MULTI
        REPL.PERC = R.LIMIT.NETTING.PARAM<LI.NP.REPL.PERC,FOUND>
        PROFIT.PERC = R.LIMIT.NETTING.PARAM<LI.NP.PROFIT.PERC,FOUND>
        RECALC.ONLINE = R.LIMIT.NETTING.PARAM<LI.NP.RECALC.ONLINE,FOUND>
        RATE.USED = R.LIMIT.NETTING.PARAM<LI.NP.RATE.USED,FOUND>
    END ELSE
* if it is not specified for the , then take the default values.
        NO.OF.NET.TYPE = DCOUNT(R.LIMIT.NETTING.PARAM<LI.NP.NETTING.TYPE>,VM)
        FOR TYP = 1 TO NO.OF.NET.TYPE   ;* Variable changed.
            IF R.LIMIT.NETTING.PARAM<LI.NP.LIMIT.REFERENCE,TYP> = "ALL" OR R.LIMIT.NETTING.PARAM<LI.NP.LIMIT.REFERENCE,TYP> = '' THEN
                NETTING.TYPE = R.LIMIT.NETTING.PARAM<LI.NP.NETTING.TYPE,TYP>
                REPL.PERC = R.LIMIT.NETTING.PARAM<LI.NP.REPL.PERC,TYP>
                PROFIT.PERC = R.LIMIT.NETTING.PARAM<LI.NP.PROFIT.PERC,TYP>
                RECALC.ONLINE = R.LIMIT.NETTING.PARAM<LI.NP.RECALC.ONLINE,TYP>
                RATE.USED = R.LIMIT.NETTING.PARAM<LI.NP.RATE.USED,TYP>
            END
        NEXT TYP
    END
    RETURN
*-----------
GET.CCY.MKT:
*-----------
* GET THE CURRENCY MARKET

    R.FORWARD.RATES = ''  ;      READ.ERR = ''
    CCY.ID = BUY.CCY
    CALL F.READ(FN.CURRENCY,CCY.ID,R.CURRENCY,F.CURRENCY,READ.ERR)
    MKT.ID = R.CURRENCY<EB.CUR.CURRENCY.MARKET,1>
    RETURN
*
*------------
MAIN.PROCESS:
*------------
* if NETTING.TYPE is 'PAIRED' then  form the currency pair
*
    CCY.PAIR = ''
    IF NETTING.TYPE = 'PAIRED' THEN
        CCY.PAIR = BUY.CCY:'.':SEL.CCY
    END

    NETTED.CCY.ARRAY = ''  ;   DIFF.AMT = ''
    IF PCALL.ID <> 'DEL' OR RECALC.ONLINE EQ 'NO' THEN
        GOSUB ADD.NEW.TRANS   ;* update the transaction details in the live file.
    END
*
    GOSUB FIND.CONVERT.RATE
    TOTAL.PL.AMT = ''
    IF PCALL.ID <> 'DEL' THEN
        GOSUB CALCULATE.PL.AMT
    END
*
    PR.LS.AMT = -1 * LIM.PL.AMT
    CALL EB.ROUND.AMOUNT(PLIM.CCY,PR.LS.AMT,1,'')
    IF NOT(DEL.SET) THEN
        MLIM.DAILY.OS(LI.DAILY.OS.REPL.VALUE)<1,-1> = PR.LS.AMT
    END ELSE
        FX.IDS = MLIM.DAILY.OS(LI.DAILY.OS.TXN.REFERENCE)
        LOCATE PTXN.REF IN FX.IDS<1,1> SETTING FOUND.POS THEN
            MLIM.DAILY.OS(LI.DAILY.OS.REPL.VALUE)<1,FOUND.POS> = ''
        END
    END

    TOT.MARGIN.AMT = ''
    IF RECALC.ONLINE = 'YES' AND NOT(RUNNING.UNDER.BATCH) THEN
        GOSUB PROCESS.ONLINE.RECALC
    END ELSE
        GOSUB PROCESS.BATCH.RECALC
    END
*
    UPDATE.PL = ''
    IF MLIM.FX.PL(LI.FX.NET.CURRENCY) OR MLIM.FX.PL(LI.FX.CUS.BUY.CCY) THEN
        UPDATE.PL = 1
    END
* This DEL.TRANS para is removing all the related curreny and margin amt
* values are having the value '0' when RECALC.ONLINE set to NO.
    IF PCALL.ID = 'DEL' THEN
        GOSUB DEL.TRANS
    END

    RETURN

*---------------------
PROCESS.ONLINE.RECALC:
*---------------------
*
    PROFIT.AMT = 0 ; LOSS.AMT = 0
    IF NOT(DEL.SET) THEN
        IF LIM.PL.AMT > 0 THEN
            PROFIT.AMT += LIM.PL.AMT
        END ELSE
            LOSS.AMT += LIM.PL.AMT
        END
    END

    GOSUB RECALCULATE.PL.AMT  ;* Recalculate PL amt for all transactions.
    GOSUB RECALCULATE.MARGIN.AMT        ;* Recalculate Margin amt for all Customer Sel amts
    GOSUB RECALCULATE.OS.AMT  ;* Apply the profit/loss % for the total profit/loss amt & calculate OS.
    RETURN

*--------------------
PROCESS.BATCH.RECALC:
*--------------------
* calculation of Pl amt:
*
    PROFIT.AMT = OLD.TOT.CUS.PROFIT
    LOSS.AMT = OLD.TOT.CUS.LOSS
*
* CALCULATE.PL.AMT
    IF (DEL.SET) THEN
        GOSUB CALCULATE.PL.AMT
        IF LIM.PL.AMT > 0 THEN
            PROFIT.AMT -= LIM.PL.AMT
        END ELSE
            LOSS.AMT -= LIM.PL.AMT
        END
    END
    IF NOT(DEL.SET) THEN
        PROFIT.AMT = MLIM.FX.PL(LI.FX.TOTAL.CUS.PROFIT)
        LOSS.AMT = MLIM.FX.PL(LI.FX.TOTAL.CUS.LOSS)
        TOTAL.CUS.PL = MLIM.FX.PL(LI.FX.TOTAL.CUS.PL)
    END
*
    IF LIM.PL.AMT > 0 THEN
        IF NOT(DEL.SET) THEN
            PROFIT.AMT += LIM.PL.AMT
        END
        IF PROFIT.PERC NE '' THEN
            CUS.PROFIT.PERC = LIM.PL.AMT * PROFIT.PERC / 100
        END ELSE
            CUS.PROFIT.PERC = LIM.PL.AMT
        END
    END ELSE
        IF NOT(DEL.SET) THEN
            LOSS.AMT += LIM.PL.AMT
        END
        IF REPL.PERC NE '' THEN
            CUS.LOSS.PERC = LIM.PL.AMT * REPL.PERC / 100
        END ELSE
            CUS.LOSS.PERC = LIM.PL.AMT
        END
    END
*
    CUS.PL = CUS.PROFIT.PERC -ABS(CUS.LOSS.PERC)
    IF NOT(DEL.SET) THEN
        TOTAL.CUS.PL += CUS.PL
    END ELSE
        TOTAL.CUS.PL = OLD.TOT.CUS.PL
        TOTAL.CUS.PL -= CUS.PL
    END
*
    CALL EB.ROUND.AMOUNT(PLIM.CCY,PROFIT.AMT,1,'')
    MLIM.FX.PL(LI.FX.TOTAL.CUS.PROFIT) = PROFIT.AMT

    CALL EB.ROUND.AMOUNT(PLIM.CCY,LOSS.AMT,1,'')
    MLIM.FX.PL(LI.FX.TOTAL.CUS.LOSS) = LOSS.AMT

    CALL EB.ROUND.AMOUNT(PLIM.CCY,TOTAL.CUS.PL,1,'')
    MLIM.FX.PL(LI.FX.TOTAL.CUS.PL) = TOTAL.CUS.PL
*
* calculation of Margin amt:
*
    BEGIN CASE
    CASE NETTING.TYPE = "NONE"
        GOSUB PROCESS.NONE
    CASE NETTING.TYPE = "PAIRED"
        GOSUB PROCESS.PAIRED
    CASE NETTING.TYPE = "MULTI"
        GOSUB PROCESS.MULTI
    END CASE

    GOSUB CALCULATE.OS.AMT

    RETURN

*------------
PROCESS.NONE:
*------------

    MARGIN.SEL.AMT = '' ; MARGIN.BUY.AMT = ''
    LOCATE SEL.CCY IN MLIM.FX.PL(LI.FX.NET.CURRENCY)<1,1,1> SETTING POS THEN    ;*  VM to SM -
        IF RECALC.ONLINE = 'YES' THEN
            TOT.SEL.AMT = MLIM.FX.PL(LI.FX.TOT.SELL.POS)<1,1,POS>
            SEL.VALUE = ''
            DEAL.AMT = TOT.SEL.AMT
            CALL LIMIT.CURR.CONV(SEL.CCY,DEAL.AMT,LOCAL.CCY,SEL.VALUE,'')
            AMT.TO.CONVERT = SEL.VALUE
            GOSUB CALCULATE.MARGIN.AMT  ;* obtain margin amt for sel amt
            MLIM.FX.PL(LI.FX.MARGIN.AMT)<1,1,POS> = MARGIN.AMT
        END ELSE
            AMT.TO.CONVERT = -1 * SEL.MID.VALUE
            GOSUB CALCULATE.MARGIN.AMT
            OLD.MARGIN.AMT = MLIM.FX.PL(LI.FX.MARGIN.AMT)<1,1,POS>
            MLIM.FX.PL(LI.FX.MARGIN.AMT)<1,1,POS> = MARGIN.AMT + OLD.MARGIN.AMT
        END
    END
    NO.OF.NETS = DCOUNT(MLIM.FX.PL(LI.FX.NET.CURRENCY),VM)
    FOR NET1 = 1 TO NO.OF.NETS
        NO.OF.CCY = DCOUNT(MLIM.FX.PL(LI.FX.NET.CURRENCY)<1,NO.OF.NETS>,SM)
        FOR NET2 = 1 TO NO.OF.CCY
            MARGIN.AMT = MLIM.FX.PL(LI.FX.MARGIN.AMT)<1,NET1,NET2>
            TOT.MARGIN.AMT += MARGIN.AMT
        NEXT NET2
    NEXT NET1
    RETURN

*--------------
PROCESS.PAIRED:
*--------------
*
* calculate margin amoutn only for the ccy pair which is affected & not for other ccy pairs
* present in the live file.
*
    NO.NETS.MARGIN = DCOUNT(MLIM.FX.PL(LI.FX.CUS.SEL.CCY)<1,POS>,SM)  ;* get the correct ccy pair matching value date
    FOR MRG.VM = 1 TO NO.NETS.MARGIN
        CUS.BUY.CCY = MLIM.FX.PL(LI.FX.CUS.BUY.CCY)<1,POS,MRG.VM>
        CUS.SEL.CCY = MLIM.FX.PL(LI.FX.CUS.SEL.CCY)<1,POS,MRG.VM>
        CUS.SEL.AMT = MLIM.FX.PL(LI.FX.CUS.SEL.POS)<1,POS,MRG.VM>

        BEGIN CASE
        CASE CCY.PAIR = CUS.BUY.CCY:'.':CUS.SEL.CCY
            IF CUS.SEL.CCY <> PLIM.CCY THEN       ;* if sel.ccy is diff from limit ccy then convert
                CALL LIMIT.CURR.CONV(CUS.SEL.CCY,CUS.SEL.AMT,PLIM.CCY,CONVERTED.SEL.AMT,'')
                AMT.TO.CONVERT = CONVERTED.SEL.AMT ; CCY.TO.CONVERT = CUS.SEL.CCY
            END ELSE
                AMT.TO.CONVERT = CUS.SEL.AMT ; CCY.TO.CONVERT = CUS.SEL.CCY
            END

            GOSUB CALCULATE.MARGIN.AMT  ;* obtain margin amt for sel amt
            MLIM.FX.PL(LI.FX.MARGIN.AMT)<1,POS,MRG.VM> = MARGIN.AMT
            TOT.MARGIN.AMT += MARGIN.AMT

        CASE CCY.PAIR = CUS.SEL.CCY:'.':CUS.BUY.CCY
            IF CUS.SEL.CCY <> PLIM.CCY THEN       ;* if sel.ccy is diff from limit ccy then convert
                CALL LIMIT.CURR.CONV(CUS.SEL.CCY,CUS.SEL.AMT,PLIM.CCY,CONVERTED.SEL.AMT,'')
                AMT.TO.CONVERT = CONVERTED.SEL.AMT ; CCY.TO.CONVERT = CUS.SEL.CCY
            END ELSE
                AMT.TO.CONVERT = CUS.SEL.AMT ; CCY.TO.CONVERT = CUS.SEL.CCY
            END

            GOSUB CALCULATE.MARGIN.AMT  ;* obtain margin amt for sel amt
            MLIM.FX.PL(LI.FX.MARGIN.AMT)<1,POS,MRG.VM> = MARGIN.AMT
            TOT.MARGIN.AMT += MARGIN.AMT

        CASE OTHERWISE
            MARGIN.AMT = MLIM.FX.PL(LI.FX.MARGIN.AMT)<1,POS,MRG.VM>
            TOT.MARGIN.AMT += MARGIN.AMT
        END CASE
    NEXT MRG.VM
    GOSUB ADD.MARGIN.AMT

    RETURN

*-----------------
PROCESS.MULTI:
*-------------
* locate the buy ccy in live file & fine margin amt
*
    LOCATE BUY.CCY IN MLIM.FX.PL(LI.FX.NET.CURRENCY)<1,POS,1> SETTING FOUND THEN
*
        TOT.SEL.AMT = MLIM.FX.PL(LI.FX.TOT.SELL.POS)<1,POS,FOUND>
        TOT.BUY.AMT = MLIM.FX.PL(LI.FX.TOT.BUY.POS)<1,POS,FOUND>
*
* get the difference between the buy amt & sell amt
*
        DIFF.AMT = ABS(TOT.SEL.AMT) - ABS(TOT.BUY.AMT)
        IF NOT(DEL.SET) THEN
            CHECK.CCY = BUY.CCY
            GOSUB GET.MARGIN.AMT
            MLIM.FX.PL(LI.FX.MARGIN.AMT)<1,POS,FOUND> = MARGIN.AMT
        END ELSE
            CHECK.CCY = BUY.CCY
            GOSUB GET.MARGIN.AMT
            MLIM.FX.PL(LI.FX.MARGIN.AMT)<1,POS,FOUND> = MARGIN.AMT
            TOT.MARGIN.AMT += NEG(MARGIN.AMT)
        END
    END
*
* locate te sell ccy in libe file & find margin amt
*
    LOCATE SEL.CCY IN MLIM.FX.PL(LI.FX.NET.CURRENCY)<1,POS,1> SETTING FOUND THEN
        TOT.SEL.AMT = MLIM.FX.PL(LI.FX.TOT.SELL.POS)<1,POS,FOUND>
        TOT.BUY.AMT = MLIM.FX.PL(LI.FX.TOT.BUY.POS)<1,POS,FOUND>
        DIFF.AMT = ABS(TOT.SEL.AMT) - ABS(TOT.BUY.AMT)
        IF NOT(DEL.SET) THEN
            CHECK.CCY = SEL.CCY
            GOSUB GET.MARGIN.AMT
            MLIM.FX.PL(LI.FX.MARGIN.AMT)<1,POS,FOUND> = MARGIN.AMT
        END ELSE
            CHECK.CCY = SEL.CCY
            GOSUB GET.MARGIN.AMT
            MLIM.FX.PL(LI.FX.MARGIN.AMT)<1,POS,FOUND> = MARGIN.AMT
            TOT.MARGIN.AMT += NEG(MARGIN.AMT)
        END
    END
    GOSUB ADD.MARGIN.AMT      ;* get the total margin amt

    RETURN

*--------------------
CALCULATE.MARGIN.AMT:
*--------------------
    MARGIN.AMT = ''
    IF AMT.TO.CONVERT <> 0 THEN
        IF YPERC THEN
            CONV.AMT = AMT.TO.CONVERT * YPERC / 100
        END ELSE
            CONV.AMT = AMT.TO.CONVERT
        END
        MARGIN.AMT = CONV.AMT
        IF NETTING.TYPE = "NONE" THEN
            CCY.TO.CONVERT = LOCAL.CCY
            IF CCY.TO.CONVERT NE PLIM.CCY THEN
                CALL LIMIT.CURR.CONV(CCY.TO.CONVERT,CONV.AMT,PLIM.CCY,MARGIN.AMT,'')
            END
        END
    END
    CALL EB.ROUND.AMOUNT(PLIM.CCY,MARGIN.AMT,1,'')
*
    RETURN

*-------------
ADD.NEW.TRANS:
*-------------
* get equivalent local buy & sel amt
    BUY.MID.VALUE = ''
    CALL LIMIT.CURR.CONV(BUY.CCY,BUY.AMT,LOCAL.CCY,BUY.MID.VALUE,'')

    SEL.MID.VALUE = ''
    CALL LIMIT.CURR.CONV(SEL.CCY,SEL.AMT,LOCAL.CCY,SEL.MID.VALUE,'')
*
    SEL.AMT = -1 * SEL.AMT
    BEGIN CASE
    CASE NETTING.TYPE = "NONE"
        GOSUB ADD.FOR.NONE
    CASE NETTING.TYPE = "PAIRED"
        GOSUB ADD.FOR.PAIRED
    CASE NETTING.TYPE = "MULTI"
        GOSUB ADD.FOR.MULTI
    END CASE
    RETURN

*---------------
ADD.FOR.NONE:
*------------
    NO.OF.NETS = DCOUNT(MLIM.FX.PL(LI.FX.NET.CURRENCY),VM)
    MATCHED.BUY = '' ; MATCHED.SEL = ''
    FOR NET3 = 1 TO NO.OF.NETS
        NO.OF.CCY = DCOUNT(MLIM.FX.PL(LI.FX.NET.CURRENCY)<1,NO.OF.NETS>,SM)
        FOR NET4 = 1 TO NO.OF.CCY
            NET.CCY = MLIM.FX.PL(LI.FX.NET.CURRENCY)<1,NET3,NET4>
            BEGIN CASE
            CASE BUY.CCY EQ NET.CCY
                MATCHED.BUY = 1
                MLIM.FX.PL(LI.FX.TOT.BUY.POS)<1,NET3,NET4> += BUY.AMT
                AMT = ''
                AMT = MLIM.FX.PL(LI.FX.TOT.BUY.POS)<1,NET3,NET4>
                CALL EB.ROUND.AMOUNT(BUY.CCY,AMT,1,'')
                MLIM.FX.PL(LI.FX.TOT.BUY.POS)<1,NET3,NET4> = AMT

            CASE SEL.CCY EQ NET.CCY
                MATCHED.SEL = 1
                MLIM.FX.PL(LI.FX.TOT.SELL.POS)<1,NET3,NET4> += SEL.AMT
                AMT = ''
                AMT = MLIM.FX.PL(LI.FX.TOT.SELL.POS)<1,NET3,NET4>
                CALL EB.ROUND.AMOUNT(SEL.CCY,AMT,1,'')
                MLIM.FX.PL(LI.FX.TOT.SELL.POS)<1,NET3,NET4> = AMT
            END CASE

        NEXT NET4
    NEXT NET3

    IF NOT(MATCHED.BUY) AND NOT(MATCHED.SEL) THEN ;* if both deal ccy are not present in live file.
        NO.OF.CCY = DCOUNT(MLIM.FX.PL(LI.FX.NET.CURRENCY)<1,NO.OF.NETS>,SM)
        POS = 1
        MLIM.FX.PL(LI.FX.VALUE.DATE)<1,POS,-1> = ''
        MLIM.FX.PL(LI.FX.NET.CURRENCY)<1,POS,-1> = BUY.CCY
        CALL EB.ROUND.AMOUNT(BUY.CCY,BUY.AMT,1,'')
        MLIM.FX.PL(LI.FX.TOT.BUY.POS)<1,POS,-1> = BUY.AMT
        AMT = 0
        CALL EB.ROUND.AMOUNT(SEL.CCY,AMT,1,'')
        MLIM.FX.PL(LI.FX.TOT.SELL.POS)<1,POS,-1> = AMT
        MLIM.FX.PL(LI.FX.VALUE.DATE)<1,POS,-1> = ''
        MLIM.FX.PL(LI.FX.NET.CURRENCY)<1,POS,-1> = SEL.CCY
        AMT = 0
        CALL EB.ROUND.AMOUNT(BUY.CCY,AMT,1,'')
        MLIM.FX.PL(LI.FX.TOT.BUY.POS)<1,POS,-1> = AMT
        CALL EB.ROUND.AMOUNT(SEL.CCY,SEL.AMT,1,'')
        MLIM.FX.PL(LI.FX.TOT.SELL.POS)<1,POS,-1> = SEL.AMT

    END ELSE        ;* if either of deal ccy is not present.
        IF NOT(MATCHED.BUY) THEN
            POS = 1
            MLIM.FX.PL(LI.FX.VALUE.DATE)<1,POS,-1> = ''
            MLIM.FX.PL(LI.FX.NET.CURRENCY)<1,POS,-1> = BUY.CCY
            CALL EB.ROUND.AMOUNT(BUY.CCY,BUY.AMT,1,'')
            MLIM.FX.PL(LI.FX.TOT.BUY.POS)<1,POS,-1> = BUY.AMT
            AMT = 0
            CALL EB.ROUND.AMOUNT(SEL.CCY,AMT,1,'')
            MLIM.FX.PL(LI.FX.TOT.SELL.POS)<1,POS,-1> = AMT
        END

        IF NOT(MATCHED.SEL) THEN
            POS = 1
            MLIM.FX.PL(LI.FX.VALUE.DATE)<1,POS,-1> = ''
            MLIM.FX.PL(LI.FX.NET.CURRENCY)<1,POS,-1> = SEL.CCY
            AMT = 0
            CALL EB.ROUND.AMOUNT(BUY.CCY,AMT,1,'')
            MLIM.FX.PL(LI.FX.TOT.BUY.POS)<1,POS,-1> = AMT
            CALL EB.ROUND.AMOUNT(SEL.CCY,SEL.AMT,1,'')
            MLIM.FX.PL(LI.FX.TOT.SELL.POS)<1,POS,-1> = SEL.AMT
        END
    END

    RETURN

*---------------
ADD.FOR.PAIRED:
*--------------
* search for currency pair & then update.

    LOCATE VALUE.DATE IN MLIM.FX.PL(LI.FX.VALUE.DATE)<1,1> SETTING POS THEN     ;* locate for the value date & proceed.
        MATCHED = ''
        NO.OF.NETS = DCOUNT(MLIM.FX.PL(LI.FX.VALUE.DATE)<1,POS>,VM)
        FOR NET3 = 1 TO NO.OF.NETS
            NO.OF.CCY = DCOUNT(MLIM.FX.PL(LI.FX.CUS.BUY.CCY),SM)
            FOR NET4 = 1 TO NO.OF.CCY
                BUY.CCY.ARR = MLIM.FX.PL(LI.FX.CUS.BUY.CCY)<1,POS,NET4>
                SEL.CCY.ARR = MLIM.FX.PL(LI.FX.CUS.SEL.CCY)<1,POS,NET4>
                GOSUB ADD.FOR.PAIRED.CASE.CHECK
            NEXT NET4
        NEXT NET3
* if no matching ccy pair is found...
        IF NOT(MATCHED) THEN
            NO.OF.CCY = DCOUNT(MLIM.FX.PL(LI.FX.CUS.BUY.CCY),SM)
            POS1 = NO.OF.CCY +1
            MLIM.FX.PL(LI.FX.TOT.SELL.POS)<1,POS,POS1> = ''
            MLIM.FX.PL(LI.FX.TOT.BUY.POS)<1,POS,POS1> = ''
            MLIM.FX.PL(LI.FX.NET.CURRENCY)<1,POS,POS1> = ''
            MLIM.FX.PL(LI.FX.CUS.BUY.CCY)<1,POS,POS1> = BUY.CCY
            CALL EB.ROUND.AMOUNT(BUY.CCY,BUY.AMT,1,'')
            MLIM.FX.PL(LI.FX.CUS.BUY.POS)<1,POS,POS1> = BUY.AMT
            MLIM.FX.PL(LI.FX.CUS.SEL.CCY)<1,POS,POS1> = SEL.CCY
            CALL EB.ROUND.AMOUNT(SEL.CCY,SEL.AMT,1,'')
            MLIM.FX.PL(LI.FX.CUS.SEL.POS)<1,POS,POS1> = SEL.AMT
        END
    END ELSE        ;* for a new value date.
        DATE.COUNT = DCOUNT(MLIM.FX.PL(LI.FX.VALUE.DATE),VM)
        POS = DATE.COUNT +1
        MLIM.FX.PL(LI.FX.VALUE.DATE)<1,POS> = VALUE.DATE
        MLIM.FX.PL(LI.FX.CUS.BUY.CCY)<1,POS,1> = BUY.CCY
        CALL EB.ROUND.AMOUNT(BUY.CCY,BUY.AMT,1,'')
        MLIM.FX.PL(LI.FX.CUS.BUY.POS)<1,POS,1> = BUY.AMT
        MLIM.FX.PL(LI.FX.CUS.SEL.CCY)<1,POS,1> = SEL.CCY
        CALL EB.ROUND.AMOUNT(SEL.CCY,SEL.AMT,1,'')
        MLIM.FX.PL(LI.FX.CUS.SEL.POS)<1,POS,1> = SEL.AMT
    END

    RETURN
*-------------------------
ADD.FOR.PAIRED.CASE.CHECK:
*-------------------------
    BEGIN CASE
    CASE CCY.PAIR EQ BUY.CCY.ARR:'.':SEL.CCY.ARR
        MATCHED = 1
* FM, SM positions changes.
        MLIM.FX.PL(LI.FX.NET.CURRENCY)<1,POS,NET4> = ''
        MLIM.FX.PL(LI.FX.CUS.BUY.POS)<1,POS,NET4> += BUY.AMT
        AMT = ''
        AMT = MLIM.FX.PL(LI.FX.CUS.BUY.POS)<1,POS,NET4>
        CALL EB.ROUND.AMOUNT(BUY.CCY,AMT,1,'')
        MLIM.FX.PL(LI.FX.CUS.BUY.POS)<1,POS,NET4> = AMT

        MLIM.FX.PL(LI.FX.CUS.SEL.POS)<1,POS,NET4> += SEL.AMT
        AMT = ''
        AMT = MLIM.FX.PL(LI.FX.CUS.SEL.POS)<1,POS,NET4>
        CALL EB.ROUND.AMOUNT(BUY.CCY,AMT,1,'')
        MLIM.FX.PL(LI.FX.CUS.SEL.POS)<1,POS,NET4> = AMT

        GOSUB REPLACE.POSITION
*
    CASE CCY.PAIR EQ SEL.CCY.ARR:'.':BUY.CCY.ARR
        MATCHED = 1
        MLIM.FX.PL(LI.FX.NET.CURRENCY)<1,POS,NET4> = ''
        MLIM.FX.PL(LI.FX.CUS.BUY.CCY)<1,POS,NET4> = SEL.CCY
        MLIM.FX.PL(LI.FX.CUS.SEL.CCY)<1,POS,NET4> = BUY.CCY

        MLIM.FX.PL(LI.FX.CUS.BUY.POS)<1,POS,NET4> += SEL.AMT
        AMT = MLIM.FX.PL(LI.FX.CUS.BUY.POS)<1,POS,NET4>
        CALL EB.ROUND.AMOUNT(SEL.CCY,AMT,1,'')
        MLIM.FX.PL(LI.FX.CUS.BUY.POS)<1,POS,NET4> = AMT

        MLIM.FX.PL(LI.FX.CUS.SEL.POS)<1,POS,NET4> += BUY.AMT
        AMT = MLIM.FX.PL(LI.FX.CUS.SEL.POS)<1,POS,NET4>
        CALL EB.ROUND.AMOUNT(SEL.CCY,AMT,1,'')
        MLIM.FX.PL(LI.FX.CUS.SEL.POS)<1,POS,NET4> = AMT

        GOSUB REPLACE.POSITION
    END CASE
    RETURN
*-------------
ADD.FOR.MULTI:
*-------------

    LOCATE VALUE.DATE IN MLIM.FX.PL(LI.FX.VALUE.DATE)<1,1> SETTING POS THEN
        NO.OF.NETS = DCOUNT(MLIM.FX.PL(LI.FX.NET.CURRENCY)<1,POS>,SM)
        MATCHED.BUY = '' ; MATCHED.SEL = ''
        FOR NET3 = 1 TO NO.OF.NETS
            NET.CCY = MLIM.FX.PL(LI.FX.NET.CURRENCY)<1,POS,NET3>
            BEGIN CASE
            CASE BUY.CCY EQ NET.CCY
                MATCHED.BUY = 1
                MLIM.FX.PL(LI.FX.TOT.BUY.POS)<1,POS,NET3> += BUY.AMT
                AMT = ''
                AMT = MLIM.FX.PL(LI.FX.TOT.BUY.POS)<1,POS,NET3>
                CALL EB.ROUND.AMOUNT(BUY.CCY,AMT,1,'')
                MLIM.FX.PL(LI.FX.TOT.BUY.POS)<1,POS,NET3> = AMT

            CASE SEL.CCY EQ NET.CCY
                MATCHED.SEL = 1
                MLIM.FX.PL(LI.FX.TOT.SELL.POS)<1,POS,NET3> += SEL.AMT
                AMT = ''
                AMT = MLIM.FX.PL(LI.FX.TOT.SELL.POS)<1,POS,NET3>
                CALL EB.ROUND.AMOUNT(SEL.CCY,AMT,1,'')
                MLIM.FX.PL(LI.FX.TOT.SELL.POS)<1,POS,NET3> = AMT

            END CASE
*
        NEXT NET3
*
        IF NOT(MATCHED.BUY) AND NOT(MATCHED.SEL) THEN       ;* if both deal ccy are not present in live file.

            NO.OF.CCY = DCOUNT(MLIM.FX.PL(LI.FX.NET.CURRENCY)<1,NO.OF.NETS>,SM)

            MLIM.FX.PL(LI.FX.NET.CURRENCY)<1,POS,-1> = BUY.CCY
            CALL EB.ROUND.AMOUNT(BUY.CCY,BUY.AMT,1,'')
            MLIM.FX.PL(LI.FX.TOT.BUY.POS)<1,POS,-1> = BUY.AMT
            AMT = 0
            CALL EB.ROUND.AMOUNT(SEL.CCY,AMT,1,'')
            MLIM.FX.PL(LI.FX.TOT.SELL.POS)<1,POS,-1> = AMT
            MLIM.FX.PL(LI.FX.NET.CURRENCY)<1,POS,-1> = SEL.CCY
            AMT = 0
            CALL EB.ROUND.AMOUNT(BUY.CCY,AMT,1,'')
            MLIM.FX.PL(LI.FX.TOT.BUY.POS)<1,POS,-1> = AMT
            CALL EB.ROUND.AMOUNT(SEL.CCY,SEL.AMT,1,'')
            MLIM.FX.PL(LI.FX.TOT.SELL.POS)<1,POS,-1> = SEL.AMT

        END ELSE    ;* if either of deal ccy is not present.

            IF NOT(MATCHED.BUY) THEN
                MLIM.FX.PL(LI.FX.NET.CURRENCY)<1,POS,-1> = BUY.CCY
                CALL EB.ROUND.AMOUNT(BUY.CCY,BUY.AMT,1,'')
                MLIM.FX.PL(LI.FX.TOT.BUY.POS)<1,POS,-1> = BUY.AMT
                AMT = 0
                CALL EB.ROUND.AMOUNT(BUY.CCY,AMT,1,'')
                MLIM.FX.PL(LI.FX.TOT.SELL.POS)<1,POS,-1> = AMT
            END

            IF NOT(MATCHED.SEL) THEN
                MLIM.FX.PL(LI.FX.NET.CURRENCY)<1,POS,-1> = SEL.CCY
                MLIM.FX.PL(LI.FX.TOT.BUY.POS)<1,POS,-1> = 0
                CALL EB.ROUND.AMOUNT(SEL.CCY,SEL.AMT,1,'')
                MLIM.FX.PL(LI.FX.TOT.SELL.POS)<1,POS,-1> = SEL.AMT
            END
        END
    END ELSE        ;* for a new value date

        DATE.COUNT = DCOUNT(MLIM.FX.PL(LI.FX.VALUE.DATE),VM)
        POS = DATE.COUNT +1

        MLIM.FX.PL(LI.FX.VALUE.DATE)<1,POS> = VALUE.DATE
        NO.OF.CCY = DCOUNT(MLIM.FX.PL(LI.FX.NET.CURRENCY)<1,NO.OF.NETS>,SM)
        POS1 = NO.OF.CCY + 1
        MLIM.FX.PL(LI.FX.NET.CURRENCY)<1,POS,1> = BUY.CCY
        CALL EB.ROUND.AMOUNT(BUY.CCY,BUY.AMT,1,'')
        MLIM.FX.PL(LI.FX.TOT.BUY.POS)<1,POS,1> = BUY.AMT
        AMT = 0
        CALL EB.ROUND.AMOUNT(SEL.CCY,AMT,1,'')
        MLIM.FX.PL(LI.FX.TOT.SELL.POS)<1,POS,1> = AMT
        MLIM.FX.PL(LI.FX.NET.CURRENCY)<1,POS,2> = SEL.CCY
        AMT = 0
        CALL EB.ROUND.AMOUNT(BUY.CCY,AMT,1,'')
        MLIM.FX.PL(LI.FX.TOT.BUY.POS)<1,POS,2> = AMT
        CALL EB.ROUND.AMOUNT(SEL.CCY,SEL.AMT,1,'')
        MLIM.FX.PL(LI.FX.TOT.SELL.POS)<1,POS,2> = SEL.AMT
    END

    RETURN

*-----------------
FIND.CONVERT.RATE:
*-----------------
* THIS PARA WILL CALCULATE THE EQUIVALENT BUY AMT AND SEL AMT IN LOCAL CURRECNY
* USING FWD/MID RATE AS SPECIFIED IN LIMIT.NETTING.PARAM
*
    BEGIN CASE
    CASE RATE.USED = "FWD"
        IF SEL.CCY <> LOCAL.CCY THEN
            CALL FWDRATES(MKT.ID,SEL.CCY,LOCAL.CCY,'',VALUE.DATE,'','',FWD.RATE,'','','',RETURN.CODE)
            BASE.CCY = BUY.CCY ; FWD.RATE.SEL = '' ; REP.VAL = ''
            CALL EXCHRATE(MKT.ID,SEL.CCY,SEL.AMT,BUY.CCY,FWD.RATE.SEL,BASE.CCY,FWD.RATE,"",REP.VAL,RETURN.CODE)
            CONV.RATE.SEL = FWD.RATE.SEL
        END ELSE
            CONV.RATE.SEL = SEL.AMT
        END
*
        IF BUY.CCY <> LOCAL.CCY THEN
            CALL FWDRATES(MKT.ID,BUY.CCY,LOCAL.CCY,'',VALUE.DATE,'','',FWD.RATE,'','','',RETURN.CODE)
            BASE.CCY = SEL.CCY ; FWD.RATE.BUY = '' ; REP.VAL = ''
            CALL EXCHRATE(MKT.ID,BUY.CCY,BUY.AMT,SEL.CCY,FWD.RATE.BUY,BASE.CCY,FWD.RATE,"",REP.VAL,RETURN.CODE)
            CONV.RATE.BUY = FWD.RATE.BUY
        END ELSE
            CONV.RATE.BUY = BUY.AMT
        END
*

    CASE RATE.USED = "SPOT"
*
        IF BUY.CCY <> LOCAL.CCY THEN
            SPOT.RATE.BUY = ''
            CALL LIMIT.CURR.CONV(BUY.CCY,BUY.AMT,LOCAL.CCY,SPOT.RATE.BUY,'')
            CONV.RATE.BUY = SPOT.RATE.BUY
        END ELSE
            CONV.RATE.BUY = BUY.AMT
        END
*
        IF SEL.CCY <> LOCAL.CCY THEN
            SPOT.RATE.SEL = ''
            CALL LIMIT.CURR.CONV(SEL.CCY,SEL.AMT,LOCAL.CCY,SPOT.RATE.SEL,'')
            CONV.RATE.SEL = SPOT.RATE.SEL
        END ELSE
            CONV.RATE.SEL = SEL.AMT
        END
*
    END CASE
    RETURN

*----------------
CALCULATE.OS.AMT:
*----------------
* Limit outstanding amount is the addition of Margin amount + customer.loss(Banks profit)
*
    IF TOTAL.CUS.PL < 0 THEN  ;* Need to add to OS.AMT as its a profit to Bank(Loss to Customer)
        OS.AMT = TOT.MARGIN.AMT + TOTAL.CUS.PL
    END ELSE
        OS.AMT = TOT.MARGIN.AMT
    END

    IF TOTAL.CUS.PL = 0 THEN
        OS.AMT = TOT.MARGIN.AMT
    END

    CALL EB.ROUND.AMOUNT(PLIM.CCY,TOTAL.CUS.PL,1,'')
    MLIM.FX.PL(LI.FX.TOTAL.CUS.PL) = TOTAL.CUS.PL

*
    CALL EB.ROUND.AMOUNT(PLIM.CCY,OS.AMT,1,'')

    IF OS.AMT < 0 THEN
        MLIM.FX.PL(LI.FX.LIMIT.OS.AMT) = OS.AMT
    END ELSE
        MLIM.FX.PL(LI.FX.LIMIT.OS.AMT) = NEG(OS.AMT)
    END
    RETURN

*-------------------------
READ.LIMIT.FX.PROFIT.LOSS:
*-------------------------
* If the the product has more than one subproduct, consider the PL OS amount of the other subproduct
* linked with the product
    TOT.SUB.PRD.OS = 0
    LIM.LINE.REF = FMT(FIELD(YLIM.KEY,'.',2),"7'0'R")
    BEGIN CASE
    CASE LIM.LINE.REF[1,3]    ;* Global limit reference
        LIM.LINE.KEY = LIM.LINE.REF[1,3]:'0000'   ;* From global reference
    CASE LIM.LINE.REF[2]      ;* Sub products Product with child ref ( Multi level)
        LIM.LINE.KEY = LIM.LINE.REF[1,5]:'00'     ;* from the product ref
    CASE 1
        LIM.LINE.KEY = LIM.LINE.REF
    END CASE
    LIM.LINE.KEY = FIELD(YLIM.KEY,'.',1):'.':LIM.LINE.KEY:'.':FIELD(YLIM.KEY,'.',3)

    CALL F.READ(FN.LIMIT.LINES,LIM.LINE.KEY,R.LIM.LINE,FV.LIMIT.LINES,YERR)
    LOOP
        REMOVE FX.PL.ID FROM R.LIM.LINE SETTING LINE.POS    ;* get the list of products
    WHILE FX.PL.ID:LINE.POS
        IF LIM.LINE.REF[1,5] EQ FIELD(FX.PL.ID,'.',2)[1,5] THEN       ;* only for the same product
            IF NOT(FX.PL.ID MATCHES FX.LIMIT.ID:VM:YLIM.KEY) THEN     ;* ignore the product current line
                CALL F.READ(FN.LIMIT.FX.PROFIT.LOSS,FX.PL.ID, R.LIMIT.FX.PL,F.LIMIT.FX.PROFIT.LOSS,YERR)
                IF NOT(YERR) THEN
                    TOT.SUB.PRD.OS = TOT.SUB.PRD.OS + R.LIMIT.FX.PL<LI.FX.LIMIT.OS.AMT>
                END
            END
        END
    REPEAT
    OS.AMT = MLIM.FX.PL(LI.FX.LIMIT.OS.AMT)
    YOS.CCY = PLIM.CCY
    YOS.AMT = OS.AMT + TOT.SUB.PRD.OS - MLIM.REC(LI.TOTAL.OS)
    RETURN
*---------
DEL.TRANS:
*---------
    IF RECALC.ONLINE = 'NO' THEN
        BEGIN CASE
        CASE NETTING.TYPE = 'NONE'
            GOSUB DEL.NONE
        CASE NETTING.TYPE = 'PAIRED'
            GOSUB DEL.PAIRED
        CASE NETTING.TYPE = 'MULTI'
            GOSUB DEL.MULTI
        END CASE
    END
    RETURN

*--------
DEL.NONE:
*--------

    TOT.NET.CCY = MLIM.FX.PL(LI.FX.NET.CURRENCY)<1,1>
    TEMP.TOT.NET.CCY = TOT.NET.CCY
    LOOP
        REMOVE NET.CUR FROM TOT.NET.CCY SETTING NET.CCY1
    UNTIL NET.CUR = "" DO
        LOCATE NET.CUR IN TEMP.TOT.NET.CCY<1,1,1> SETTING NET.CUR.POS THEN
            BUY.POS = MLIM.FX.PL(LI.FX.TOT.BUY.POS)<1,NET.CUR.POS>
            SEL.POS = MLIM.FX.PL(LI.FX.TOT.SELL.POS)<1,NET.CUR.POS>
            IF BUY.POS = 0 AND SEL.POS = 0 THEN
                DEL MLIM.FX.PL(LI.FX.NET.CURRENCY)<1,NET.CUR.POS>
                DEL MLIM.FX.PL(LI.FX.TOT.BUY.POS)<1,NET.CUR.POS>
                DEL MLIM.FX.PL(LI.FX.TOT.SELL.POS)<1,NET.CUR.POS>
                DEL MLIM.FX.PL(LI.FX.MARGIN.AMT)<1,NET.CUR.POS>
                DEL TEMP.TOT.NET.CCY<1,NET.CUR.POS>
            END
        END
    REPEAT

    RETURN

*----------
DEL.PAIRED:
*----------

    TOT.VAL.DATES = MLIM.FX.PL(LI.FX.VALUE.DATE)
    LOOP
        REMOVE VAL.DAT FROM TOT.VAL.DATES SETTING VAL.DTS
    UNTIL VAL.DAT = '' DO
        LOCATE VAL.DAT IN MLIM.FX.PL(LI.FX.VALUE.DATE)<1,1> SETTING VAL.DT.POS THEN
            TOT.BUY.CCY = MLIM.FX.PL(LI.FX.CUS.BUY.CCY)<1,VAL.DT.POS>
            TEMP.TOT.BUY.CCY = TOT.BUY.CCY
            LOOP
                REMOVE CUS.CUR FROM TOT.BUY.CCY SETTING CUS.CCY1
            UNTIL CUS.CUR = "" DO
                GOSUB DEL.PAIRED.CHK.CONDITION
            REPEAT
        END
    REPEAT

    RETURN
*------------------------
DEL.PAIRED.CHK.CONDITION:
*------------------------
    LOCATE CUS.CUR IN TEMP.TOT.BUY.CCY<1,1,1> SETTING CUS.BUY.POS THEN
        BUY.POS = MLIM.FX.PL(LI.FX.CUS.BUY.POS)<1,VAL.DT.POS,CUS.BUY.POS>
        SEL.POS = MLIM.FX.PL(LI.FX.CUS.SEL.POS)<1,VAL.DT.POS,CUS.BUY.POS>
        CNT.BUY.POS = DCOUNT(MLIM.FX.PL(LI.FX.CUS.BUY.POS)<1,VAL.DT.POS>,SM)
        IF BUY.POS = 0 AND SEL.POS = 0 THEN
            IF CNT.BUY.POS > 1 THEN
                DEL MLIM.FX.PL(LI.FX.CUS.BUY.POS)<1,VAL.DT.POS,CUS.BUY.POS>
                DEL MLIM.FX.PL(LI.FX.CUS.SEL.POS)<1,VAL.DT.POS,CUS.BUY.POS>
                DEL MLIM.FX.PL(LI.FX.MARGIN.AMT)<1,VAL.DT.POS,CUS.BUY.POS>
                DEL MLIM.FX.PL(LI.FX.CUS.BUY.CCY)<1,VAL.DT.POS,CUS.BUY.POS>
                DEL MLIM.FX.PL(LI.FX.CUS.SEL.CCY)<1,VAL.DT.POS,CUS.BUY.POS>
            END ELSE
                DEL MLIM.FX.PL(LI.FX.CUS.BUY.POS)<1,VAL.DT.POS>
                DEL MLIM.FX.PL(LI.FX.CUS.SEL.POS)<1,VAL.DT.POS>
                DEL MLIM.FX.PL(LI.FX.MARGIN.AMT)<1,VAL.DT.POS>
                DEL MLIM.FX.PL(LI.FX.CUS.BUY.CCY)<1,VAL.DT.POS>
                DEL MLIM.FX.PL(LI.FX.CUS.SEL.CCY)<1,VAL.DT.POS>
                DEL MLIM.FX.PL(LI.FX.VALUE.DATE)<1,VAL.DT.POS>
            END
        END
    END
    RETURN

*----------
DEL.MULTI:
*---------

    TOT.VAL.DATES = MLIM.FX.PL(LI.FX.VALUE.DATE)
    LOOP
        REMOVE VAL.DAT FROM TOT.VAL.DATES SETTING VAL.DT
    UNTIL VAL.DAT = '' DO
        LOCATE VAL.DAT IN MLIM.FX.PL(LI.FX.VALUE.DATE)<1,1> SETTING VAL.DT.POS THEN
            TOT.NET.CCY = MLIM.FX.PL(LI.FX.NET.CURRENCY)<1,VAL.DT.POS>
            TEMP.TOT.NET.CCY = TOT.NET.CCY
            LOOP
                REMOVE NET.CUR FROM TOT.NET.CCY SETTING NET.CCY1
            UNTIL NET.CUR = "" DO
                GOSUB DEL.MULTI.CHK.CONDITION
            REPEAT
        END
    REPEAT
    RETURN
*-----------------------
DEL.MULTI.CHK.CONDITION:
*-----------------------
    LOCATE NET.CUR IN TEMP.TOT.NET.CCY<1,1,1> SETTING NET.CUR.POS THEN
        BUY.POS = MLIM.FX.PL(LI.FX.TOT.BUY.POS)<1,VAL.DT.POS,NET.CUR.POS>
        SEL.POS = MLIM.FX.PL(LI.FX.TOT.SELL.POS)<1,VAL.DT.POS,NET.CUR.POS>
        CNT.BUY.POS = DCOUNT(MLIM.FX.PL(LI.FX.TOT.BUY.POS)<1,VAL.DT.POS>,SM)
        IF BUY.POS = 0 AND SEL.POS = 0 THEN
            IF CNT.BUY.POS > 1 THEN
                DEL MLIM.FX.PL(LI.FX.NET.CURRENCY)<1,VAL.DT.POS,NET.CUR.POS>
                DEL MLIM.FX.PL(LI.FX.TOT.BUY.POS)<1,VAL.DT.POS,NET.CUR.POS>
                DEL MLIM.FX.PL(LI.FX.TOT.SELL.POS)<1,VAL.DT.POS,NET.CUR.POS>
                DEL MLIM.FX.PL(LI.FX.MARGIN.AMT)<1,VAL.DT.POS,NET.CUR.POS>
                DEL TEMP.TOT.NET.CCY<1,1,NET.CUR.POS>
            END ELSE
                DEL MLIM.FX.PL(LI.FX.NET.CURRENCY)<1,VAL.DT.POS>
                DEL MLIM.FX.PL(LI.FX.TOT.BUY.POS)<1,VAL.DT.POS>
                DEL MLIM.FX.PL(LI.FX.TOT.SELL.POS)<1,VAL.DT.POS>
                DEL MLIM.FX.PL(LI.FX.MARGIN.AMT)<1,VAL.DT.POS>
                DEL TEMP.TOT.NET.CCY<1,1,NET.CUR.POS>
                DEL MLIM.FX.PL(LI.FX.VALUE.DATE)<1,VAL.DT.POS>
            END
        END
    END
    RETURN

*------------------
RECALCULATE.PL.AMT:
*------------------
* This para recalculate PROFIT/LOSS  for all the FX transactions taken place for a customer
* by reading the LIMIT.DAILY.OS record.This calculation will be irrespective of Netting type
*
* FOR OTHER TRANSACTIONS INPUT TODAY:
*
    YNO.OF.NETS = DCOUNT(MLIM.DAILY.OS(LI.DAILY.OS.TXN.REFERENCE),VM)

    IF YNO.OF.NETS > 0 THEN
        GOSUB RECALCULATE.PL.AMT.TODAY
    END
*
* FOR TRANSACTIONS OTHER THAN TODAY:
*
    SEL.LIST = DAS.LIMIT.DAILY.OS$ID.LIKE
    SELECT.DATA = YLIM.KEY:'...'
    TABLE.SUFFIX = ''
    CALL DAS('LIMIT.DAILY.OS', SEL.LIST, SELECT.DATA, TABLE.SUFFIX)

    IF SEL.LIST THEN
    END ELSE
        RETURN
    END

    LOOP
        REMOVE LIM.DAILY.KEY FROM SEL.LIST SETTING POS
    WHILE LIM.DAILY.KEY:POS
*
        IF FIELD(LIM.DAILY.KEY,'.',5) <> VALUE.DATE THEN
            CALL F.MATREAD("F.LIMIT.DAILY.OS",LIM.DAILY.KEY,MAT LIM.DAILY.OS,LI.DAILY.OS.CLEAN.RISK.AVAIL,F.LIMIT.DAILY.OS,READ.ERR)

            YNO.OF.NETS = DCOUNT(LIM.DAILY.OS(LI.DAILY.OS.TXN.REFERENCE),VM)
            IF YNO.OF.NETS > 0 THEN
                GOSUB RECALCULATE.PL.AMT.OTHER
            END
        END
    REPEAT
*
    RETURN
*-----------------------
RECALCULATE.PL.AMT.TODAY:
*-----------------------
    FOR TXN1 = 1 TO YNO.OF.NETS
        IF ID.NEW <> MLIM.DAILY.OS(LI.DAILY.OS.TXN.REFERENCE)<1,TXN1> THEN      ;* SKIP THE CURRENT TRANSACTION AS PL AMT IS CALCULATED ALREADY.
            FX.ID = MLIM.DAILY.OS(LI.DAILY.OS.TXN.REFERENCE)<1,TXN1>
            READ.ERR = '' ; YRETURN = ''
            CALL F.READV(FN.FOREX,FX.ID,YRETURN,FX.LIMIT.REFERENCE.NO,F.FOREX,READ.ERR)   ;* EF_83 S/E - changed ERR to READ.ERR
            IF READ.ERR THEN
                CALL F.READV(FN.FOREX$NAU,FX.ID,YRETURN,FX.LIMIT.REFERENCE.NO,F.FOREX$NAU,READ.ERR)
            END
            SAVE.PREF.NO = PREF.NO
            LI.REF.NO = FIELD(YRETURN,'.',1)
            PREF.NO = LI.REF.NO[4]
            GOSUB READ.LIMIT.NETTING.PARAM
            PREF.NO = SAVE.PREF.NO
*
            SEL.CCY = MLIM.DAILY.OS(LI.DAILY.OS.TXN.CURRENCY)<1,TXN1>
            SEL.AMT = MLIM.DAILY.OS(LI.DAILY.OS.TXN.FULL.AMT)<1,TXN1>
            BUY.CCY = MLIM.DAILY.OS(LI.DAILY.OS.OTHER.CURRENCY)<1,TXN1>
            BUY.AMT = MLIM.DAILY.OS(LI.DAILY.OS.OTHER.FULL.AMT)<1,TXN1>
*
            BUY.AMT = BUY.AMT * -1
            SEL.AMT = SEL.AMT * -1
            CCY.PAIR = ''
            IF NETTING.TYPE = 'PAIRED' THEN
                CCY.PAIR = BUY.CCY:'.':SEL.CCY
            END
            GOSUB ADD.NEW.TRANS
            MARGIN.AMT = ''
*
            IF PCALL.ID <> 'DEL' THEN
                GOSUB FIND.CONVERT.RATE
                GOSUB CALCULATE.PL.AMT
                GOSUB REPL.UPDATE
            END ELSE
                IF FX.ID NE PTXN.REF THEN
                    GOSUB FIND.CONVERT.RATE
                    GOSUB CALCULATE.PL.AMT
                    GOSUB REPL.UPDATE
                END
            END
*
            IF LIM.PL.AMT > 0 THEN
                PROFIT.AMT += LIM.PL.AMT
            END ELSE
                LOSS.AMT += LIM.PL.AMT
            END
*
        END
    NEXT TXN1

    RETURN
*------------------------
RECALCULATE.PL.AMT.OTHER:
*------------------------
    FOR TXN2 = 1 TO YNO.OF.NETS
        IF ID.NEW <> LIM.DAILY.OS(LI.DAILY.OS.TXN.REFERENCE)<1,TXN2> THEN       ;* SKIP THE CURRENT TRANSACTION AS PL AMT IS CALCULATED ALREADY.
            FX.ID = LIM.DAILY.OS(LI.DAILY.OS.TXN.REFERENCE)<1,TXN2>
            YRETURN = '' ; READ.ERR = ''
            CALL F.READV(FN.FOREX,FX.ID,YRETURN,FX.LIMIT.REFERENCE.NO,F.FOREX,READ.ERR)   ;* EF_83 S/E - changed ERR to READ.ERR
            IF READ.ERR THEN
                CALL F.READV(FN.FOREX$NAU,FX.ID,YRETURN,FX.LIMIT.REFERENCE.NO,F.FOREX$NAU,READ.ERR)
            END
            SAVE.PREF.NO = PREF.NO
            LI.REF.NO = FIELD(YRETURN,'.',1)
            PREF.NO = LI.REF.NO[4]
            GOSUB READ.LIMIT.NETTING.PARAM
            PREF.NO = SAVE.PREF.NO

            SEL.CCY = LIM.DAILY.OS(LI.DAILY.OS.TXN.CURRENCY)<1,TXN2>
            SEL.AMT = LIM.DAILY.OS(LI.DAILY.OS.TXN.FULL.AMT)<1,TXN2>
            BUY.CCY = LIM.DAILY.OS(LI.DAILY.OS.OTHER.CURRENCY)<1,TXN2>
            BUY.AMT = LIM.DAILY.OS(LI.DAILY.OS.OTHER.FULL.AMT)<1,TXN2>

            IF PCALL.ID = 'DEL' THEN    ;* reversal & deletion of txn
                DEL.SET = 1
            END

            BUY.AMT = BUY.AMT * -1
            SEL.AMT = SEL.AMT * -1
            CCY.PAIR = ''
            IF NETTING.TYPE = 'PAIRED' THEN
                CCY.PAIR = BUY.CCY:'.':SEL.CCY
            END
            MARGIN.AMT = ''
            SAVE.VALUE.DATE = VALUE.DATE
            VALUE.DATE = FIELD(LIM.DAILY.KEY,'.',5)
            GOSUB ADD.NEW.TRANS
            GOSUB FIND.CONVERT.RATE
            VALUE.DATE = SAVE.VALUE.DATE

            IF PCALL.ID <> 'DEL' THEN
                GOSUB CALCULATE.PL.AMT
                GOSUB REPL.UPDATE
            END ELSE
                IF FX.ID NE PTXN.REF THEN
                    GOSUB CALCULATE.PL.AMT
                    GOSUB REPL.UPDATE
                END
            END

            IF LIM.PL.AMT > 0 THEN
                PROFIT.AMT += LIM.PL.AMT
            END ELSE
                LOSS.AMT += LIM.PL.AMT
            END

        END
    NEXT TXN2

    RETURN
*----------------------
RECALCULATE.MARGIN.AMT:
*----------------------
* This para recalculate margin amt for all the NET.CURRENCY for a customer. This calculation varies depending
* on the Netting type

    BEGIN CASE
    CASE NETTING.TYPE = "NONE"
        GOSUB MARGIN.RECALC.FOR.NONE
    CASE NETTING.TYPE = "PAIRED"
        GOSUB MARGIN.RECALC.FOR.PAIRED
    CASE NETTING.TYPE = "MULTI"
        GOSUB MARGIN.RECALC.FOR.MULTI
    END CASE

    RETURN

*----------------------
MARGIN.RECALC.FOR.NONE:
*----------------------

    NO.OF.NETS = DCOUNT(MLIM.FX.PL(LI.FX.NET.CURRENCY),VM)

    MATCHED.BUY = '' ; MATCH.SEL = '' ; TOT.MARGIN.AMT = ''

    FOR MARG1 = 1 TO NO.OF.NETS

        NO.OF.CCY = DCOUNT(MLIM.FX.PL(LI.FX.NET.CURRENCY)<1,NO.OF.NETS>,SM)

        FOR MARG2 = 1 TO NO.OF.CCY

            NET.CCY = MLIM.FX.PL(LI.FX.NET.CURRENCY)<1,MARG1,MARG2>
            TOT.SEL.AMT = MLIM.FX.PL(LI.FX.TOT.SELL.POS)<1,MARG1,MARG2>

            DEAL.CCY = NET.CCY ; DEAL.AMT = TOT.SEL.AMT
            EQU.MID.VALUE = ''
            CALL LIMIT.CURR.CONV(DEAL.CCY,DEAL.AMT,LOCAL.CCY,EQU.MID.VALUE,'')

            AMT.TO.CONVERT = EQU.MID.VALUE ; CCY.TO.CONVERT = SEL.CCY

            GOSUB CALCULATE.MARGIN.AMT  ;* obtain margin amt for sel amt

            MLIM.FX.PL(LI.FX.MARGIN.AMT)<1,MARG1,MARG2> = MARGIN.AMT

            TOT.MARGIN.AMT += MARGIN.AMT

        NEXT MARG2

    NEXT MARG1

    RETURN

*------------------------
MARGIN.RECALC.FOR.PAIRED:
*------------------------

    NO.VALUE.DATE = DCOUNT(MLIM.FX.PL(LI.FX.VALUE.DATE),VM)

    TOT.MARGIN.AMT = ''

    FOR MARG1 = 1 TO NO.VALUE.DATE      ;* Var changed.

        NO.CCY.PAIR = DCOUNT(MLIM.FX.PL(LI.FX.CUS.BUY.CCY)<1,MARG1>,SM)

        FOR MARG2 = 1 TO NO.CCY.PAIR
            SEL.CCY = MLIM.FX.PL(LI.FX.CUS.SEL.CCY)<1,MARG1,MARG2>    ;* VM to SM changes.
            SEL.AMT = MLIM.FX.PL(LI.FX.CUS.SEL.POS)<1,MARG1,MARG2>

            IF SEL.CCY <> PLIM.CCY THEN ;* if sel.ccy is diff from limit ccy then convert
                CALL LIMIT.CURR.CONV(SEL.CCY,SEL.AMT,PLIM.CCY,CONVERTED.SEL.AMT,'')
                AMT.TO.CONVERT = CONVERTED.SEL.AMT ; CCY.TO.CONVERT = SEL.CCY
            END ELSE
                AMT.TO.CONVERT = SEL.AMT ; CCY.TO.CONVERT = SEL.CCY
            END

            GOSUB CALCULATE.MARGIN.AMT  ;* obtain margin amt for sel amt
*
* update the margin amt in live file.
*
            MLIM.FX.PL(LI.FX.MARGIN.AMT)<1,MARG1,MARG2> = MARGIN.AMT
*
            TOT.MARGIN.AMT += MARGIN.AMT
        NEXT MARG2
    NEXT MARG1
*
    RETURN

*-----------------------
MARGIN.RECALC.FOR.MULTI:
*-----------------------

    NO.VALUE.DATE = DCOUNT(MLIM.FX.PL(LI.FX.VALUE.DATE),VM)
    FOR MARG1 = 1 TO NO.VALUE.DATE
        NO.CCY.PAIR = DCOUNT(MLIM.FX.PL(LI.FX.NET.CURRENCY)<1,MARG1>,SM)
        FOR MARG2 = 1 TO NO.CCY.PAIR
*
            NET.CCY = MLIM.FX.PL(LI.FX.NET.CURRENCY)<1,MARG1,MARG2>
            TOT.SEL.AMT = MLIM.FX.PL(LI.FX.TOT.SELL.POS)<1,MARG1,MARG2>
            TOT.BUY.AMT = MLIM.FX.PL(LI.FX.TOT.BUY.POS)<1,MARG1,MARG2>

            DIFF.AMT = ABS(TOT.SEL.AMT) - ABS(TOT.BUY.AMT)

            IF NOT(DEL.SET) THEN
                CHECK.CCY = NET.CCY
                GOSUB GET.MARGIN.AMT

                MLIM.FX.PL(LI.FX.MARGIN.AMT)<1,MARG1,MARG2> = MARGIN.AMT
                TOT.MARGIN.AMT += MARGIN.AMT

            END ELSE
                CHECK.CCY = NET.CCY
                GOSUB GET.MARGIN.AMT

                MLIM.FX.PL(LI.FX.MARGIN.AMT)<1,MARG1,MARG2> = MARGIN.AMT
                TOT.MARGIN.AMT += MARGIN.AMT
            END

        NEXT MARG2
*
    NEXT MARG1

    RETURN

*----------------
CALCULATE.PL.AMT:
*----------------
*
    CUS.PL.AMT = CONV.RATE.BUY - ABS(CONV.RATE.SEL)

    IF PCALL.ID = 'DEL' THEN
        CUS.PL.AMT = ABS(CONV.RATE.BUY) - ABS(CONV.RATE.SEL)          ;* This amt is the profit/loss amt.- SUR S/E
    END

    CCY.TO.CONVERT = LOCAL.CCY
    CONV.AMT = CUS.PL.AMT
    LIM.PL.AMT = ""
    CALL LIMIT.CURR.CONV(CCY.TO.CONVERT,CONV.AMT,PLIM.CCY,LIM.PL.AMT,'')

    RETURN

*----------------
REPLACE.POSITION:
*---------------
    IF MLIM.FX.PL(LI.FX.CUS.BUY.POS)<1,POS,NET4> < 0 OR MLIM.FX.PL(LI.FX.CUS.SEL.POS)<1,POS,NET4> > 0 THEN
        BY.CCY = MLIM.FX.PL(LI.FX.CUS.BUY.CCY)<1,POS,NET4>
        BY.AMT = MLIM.FX.PL(LI.FX.CUS.BUY.POS)<1,POS,NET4>
        SL.CCY = MLIM.FX.PL(LI.FX.CUS.SEL.CCY)<1,POS,NET4>
        SL.AMT = MLIM.FX.PL(LI.FX.CUS.SEL.POS)<1,POS,NET4>
*
        MLIM.FX.PL(LI.FX.CUS.BUY.CCY)<1,POS,NET4> = SL.CCY
        MLIM.FX.PL(LI.FX.CUS.BUY.POS)<1,POS,NET4> = SL.AMT
        MLIM.FX.PL(LI.FX.CUS.SEL.CCY)<1,POS,NET4> = BY.CCY
        MLIM.FX.PL(LI.FX.CUS.SEL.POS)<1,POS,NET4> = BY.AMT
    END
    RETURN

*---------------
ADD.MARGIN.AMT:
*---------------
* This para will add up all the margin amounts of the previous transactions.
* This amount can be used when RECALC.ONLINE is set to 'NO'.
*
    TOT.OLD.MARGIN = ''
*
    NO.VALUE.DATE = DCOUNT(MLIM.FX.PL(LI.FX.VALUE.DATE),VM)
*
    IF NETTING.TYPE = 'MULTI' THEN
        FIELD.TO.DCOUNT = LI.FX.NET.CURRENCY
    END

    IF NETTING.TYPE = 'PAIRED' THEN
        FIELD.TO.DCOUNT = LI.FX.CUS.SEL.POS
    END

    FOR TOT.MARG1 = 1 TO NO.VALUE.DATE
        NO.MARGIN.AMTS = DCOUNT(MLIM.FX.PL(FIELD.TO.DCOUNT)<1,TOT.MARG1>,SM)
        FOR TOT.MARG2 = 1 TO NO.MARGIN.AMTS
            TOT.OLD.MARGIN += MLIM.FX.PL(LI.FX.MARGIN.AMT)<1,TOT.MARG1,TOT.MARG2>
        NEXT TOT.MARG2
    NEXT TOT.MARG1
*
    TOT.MARGIN.AMT = TOT.OLD.MARGIN
    RETURN

*------------------
RECALCULATE.OS.AMT:
*------------------
* This para applies the new/latest (if changed in LIMIT.NETTING.PARAM) profit % on
* the total customer profit amount and loss % on the total custoemr loss percentage
* and calculates the OS amt.
*

    CALL EB.ROUND.AMOUNT(PLIM.CCY,PROFIT.AMT,1,'')
    MLIM.FX.PL(LI.FX.TOTAL.CUS.PROFIT) = PROFIT.AMT
    CALL EB.ROUND.AMOUNT(PLIM.CCY,LOSS.AMT,1,'')
    MLIM.FX.PL(LI.FX.TOTAL.CUS.LOSS) = LOSS.AMT

*
* apply profit percentage to  customer total profit
*
    CUS.PROFIT = MLIM.FX.PL(LI.FX.TOTAL.CUS.PROFIT)

    IF PROFIT.PERC NE '' THEN
        CUS.PROFIT.PERC = CUS.PROFIT * PROFIT.PERC / 100
    END ELSE
        CUS.PROFIT.PERC = CUS.PROFIT
    END
*
* apply loss percentage to  customer total profit
*
    CUS.LOSS = MLIM.FX.PL(LI.FX.TOTAL.CUS.LOSS)


    IF REPL.PERC NE '' THEN
        CUS.LOSS.PERC = CUS.LOSS * REPL.PERC / 100
    END ELSE
        CUS.LOSS.PERC = CUS.LOSS
    END
*
    TOTAL.CUS.PL = CUS.PROFIT.PERC -ABS(CUS.LOSS.PERC)

    GOSUB CALCULATE.OS.AMT    ;* calculate limit os amt

*
    RETURN

*-----------
REPL.UPDATE:
*-----------
    FX.IDS = MLIM.DAILY.OS(LI.DAILY.OS.TXN.REFERENCE)
    IF NOT(DEL.SET) THEN
        IF PTXN.DATE EQ FIELD(LIM.DAILY.KEY,'.',5) THEN
            PR.LS.AMT = ''
            PR.LS.AMT = -1 * LIM.PL.AMT
            CALL EB.ROUND.AMOUNT(PLIM.CCY,PR.LS.AMT,1,'')
            LOCATE PTXN.REF IN FX.IDS<1,1> SETTING FOUND.POS THEN     ;* EF_83 S/E as this locate was giving a reality type warning in Universe
                MLIM.DAILY.OS(LI.DAILY.OS.REPL.VALUE)<1,FOUND.POS> = PR.LS.AMT
            END ELSE
                MLIM.DAILY.OS(LI.DAILY.OS.REPL.VALUE)<1,YNO.OF.NETS+1> = PR.LS.AMT
            END
        END
    END ELSE
        IF PTXN.DATE EQ FIELD(LIM.DAILY.KEY,'.',5) THEN
            LOCATE PTXN.REF IN FX.IDS<1,1> SETTING FOUND.POS THEN
                MLIM.DAILY.OS(LI.DAILY.OS.REPL.VALUE)<1,FOUND.POS> = ''
            END
        END
    END
    RETURN

*--------------
GET.MARGIN.AMT:
*--------------
    IF DIFF.AMT > 0 THEN      ;* if sell amt is greater then buy amt, then  only calculate margin
        IF CHECK.CCY <> PLIM.CCY THEN   ;* if net ccy differ from limit ccy
            CONVERTED.SEL.AMT = ''
            CALL LIMIT.CURR.CONV(CHECK.CCY,DIFF.AMT,PLIM.CCY,CONVERTED.SEL.AMT,'')
            AMT.TO.CONVERT = NEG(CONVERTED.SEL.AMT) ; CCY.TO.CONVERT = NET.CCY
        END ELSE
            AMT.TO.CONVERT = NEG(DIFF.AMT) ; CCY.TO.CONVERT = NET.CCY
        END
        GOSUB CALCULATE.MARGIN.AMT
    END ELSE        ;* don't calculate margin  as sell amt is less than buy amt
        MARGIN.AMT = 0
    END
    RETURN
*----------
DEL.RECORD:
*----------
    BEGIN CASE
    CASE NETTING.TYPE = 'MULTI' OR NETTING.TYPE = 'NONE'
        IF MLIM.FX.PL(LI.FX.TOT.BUY.POS) = '' AND MLIM.FX.PL(LI.FX.TOT.BUY.POS) = '' THEN
            CALL F.DELETE('F.LIMIT.FX.PROFIT.LOSS',FX.LIMIT.ID)
        END
    CASE NETTING.TYPE = 'PAIRED'
        IF MLIM.FX.PL(LI.FX.CUS.BUY.POS) = '' AND MLIM.FX.PL(LI.FX.CUS.SEL.POS) = '' THEN
            CALL F.DELETE('F.LIMIT.FX.PROFIT.LOSS',FX.LIMIT.ID)
        END
    END CASE
    RETURN
************************************************************************
END
