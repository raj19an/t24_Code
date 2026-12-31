*-----------------------------------------------------------------------------
* <Rating>-138</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE AZ.PROCESS.CI.SCH(NEW.TODAY.ID)

*
*****************************************************************
* 03/06/03 - BG_100004361
*            Routine to caluclate interest for the next repayment date.
*
* 08/07/03 - BG_100004742/BG_100004743
*            Main AZ schedules is to be updated with total interest amount.
*
* 25/08/03 - CI_10011971/CI_10011950
*            EOD crash when create Card Issue record without AZ main account
*
* 12/11/03 - CI_10012584/CI_10012583
*            Since this is EOD job for calculating interest increment START.DATE by ONE.
*
* 23/10/03 - CI_10013961/CI_10013962
*            COB crashes if no drawdown is made from main a/c and COB is run. FATAL.ERROR
*            is called here. Hence removed.
*
* 31/01/04 - EN_10002139
*            Company level parameters in a MB environment.
*            Used EB.READ.PARAMETER routine to read the
*            AZ.PRODUCT.PARAMETER and ACCOUNT.ACCRUAL file
*
* 02/02/04 - CI_10017058
*            CI calculated is one day lesser than actual for credit card
*            when Last.Day.Incl = 'N'
*
* 01/04/04 - BG_100006469
*            The common variable PROCESS.DATE was not assigned in Select routine
*            after the enhancement EN_10002025. The same has been fixed now using
*            the control.list variable
*
* 22/04/04  - EN_10002226
*             Accrual with Last Day inclusive for I schedule.
*             Earlier LAST.DAY.INCL is referred from ACCOUNT.ACCRUAL file, henceforth
*             LAST.DAY.INCL is referred from AZ.ACCOUNT.
*
* 10/12/04 - CI_10025384
*            LAST.DAY.INCL is assigned after the calculations of interest over.
*            Now the same has been moved before calculations of interest.
*
* 01/06/05 - EN_10002529
*            Enable T24 Non Stop functionality.
*            Should not process the NS contract during COB.
*
* 30/05/06 - EN_10002949
*            Daily compounding of interest in the CDs.One  new argument and 3-reserved arguments
*            are introduced to AZ.INTEREST.CALC routine.
*
* 12/06/06 - EN_10002969
*            AZ.BUILD.AUTO.SCHEDULES routine is called for sub account schedules building and calculation of TYPE.CI for the next
*            repay date. This happen when there is a BI rate key attached and rate change exists before next repay date and
*            there is no DD.INT.RATE. During this the past R schedules except for the value date are getting erased.
*
* 31/10/06 - CI_10045180
*
* 14/12/07 - BG_100016318
*            initialising variables.
*
* 23/04/10 - Defect # 40306
*            Task # 43586
*            System skips the process when the R schedule is define with zero rate.
*
* 20/01/12 - Task: 342607
*            Defect: 326657
*            During the cob system throws Fatal error.
*
*****************************************************************
*
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.ACCOUNT
    $INSERT I_F.CARD.ISSUE
    $INSERT I_F.AZ.ACCOUNT
    $INSERT I_F.AZ.SCHEDULES
    $INSERT I_F.AZ.PRODUCT.PARAMETER
    $INSERT I_AZ.PROCESS.CI.SCH.COMMON
    $INSERT I_BATCH.FILES     ;*BG_100006469 - S/E
*
*************
* MAIN PARA *
*************

    NS.RESULT = ''  ;* EN_10002529 - S
    CONSOL.INT.AMOUNT = ''    ;* BG_100016318
    CALL AZ.NS.CHECK(NEW.TODAY.ID,'NS.CONTRACT',NS.RESULT)  ;* Should not process the NS contract during COB.
    IF NS.RESULT EQ 'YES' THEN
        RETURN      ;* EN_10002529 - E
    END

    PROCESS.DATE = CONTROL.LIST<1,1>    ;*BG_100006469 - S/E

    NEW.CUSTOMER = ''         ;* CI_10011950 S
    NO.SUB.ACC.FLG = ''       ;*CI_10013961 - S/E
    FLOAT.CCY = ''  ;*EN_10002969 - S
    RATE.KEY = ''
    FLOAT.DATES = ''
    FLOAT.RATES = ''
    MAIN.TYPE.CI = 0
    Y.SCH.NO = ''
    Y.SCH.CNT = ''
    Y.DATE.CNT = ''
    Y.DATE.POS = ''
    Y.BRC.POS = ''  ;*EN_10002969 - E
    CALL F.READ(FN.AZ.ACCOUNT,NEW.TODAY.ID,R.AZ.ACCOUNT,FV.AZ.ACCOUNT,AZ.ACC.ERR)         ;*CI_10013961 - S/E
    IF R.AZ.ACCOUNT THEN      ;* CI_10011950 E;*CI_10013961 - S/E
        LAST.DAY.INCL = R.AZ.ACCOUNT<AZ.LAST.DAY.INCL>      ;* CI_10025384 - S/E
        GOSUB MAIN.PROCESS
        IF NOT(NO.SUB.ACC.FLG) THEN     ;*CI_10013961 - S/E
            GOSUB CONSOL.INT.AMT
        END
    END   ;* CI_10011950 S/E
    RETURN

*************
MAIN.PROCESS:
*************
* Reading the AZ.ACTIVE.SUB.ACC using master account id.
* Each account is processed here for calculating interest.
*
    CALL DBR('ACCOUNT':FM:AC.MASTER.ACCOUNT,NEW.TODAY.ID,MAST.ACC.NO)

    IF NOT(MAST.ACC.NO) THEN
        SET.SUB.ACC.FLAG = ''
        CALL F.READ(FN.AZ.ACT.SUB.ACC,NEW.TODAY.ID,R.AZ.ACT.SUB.ACC,FV.AZ.ACT.SUB.ACC,ERR.SUB.ACC)
        IF ERR.SUB.ACC THEN
*CI_10013961 - S
* IF NO SUB ACC IS FOUND IT MEANS NO DRAWDOWN HAS BEEN MADE OR THE SUB AC'S HAS MATURED AND MOVED
* TO AVLBL SUB ACC. HENCE DO NOT RAISE ANY ERROR. JUST RETURN AS THERES NOTHING TO PROCESS.
            NO.SUB.ACC.FLG = 1
            RETURN
*CI_10013961 - E

        END

        LOOP
            REMOVE AZ.SUB.ACC.ID FROM R.AZ.ACT.SUB.ACC SETTING ACC.POS
        WHILE AZ.SUB.ACC.ID:ACC.POS
            GOSUB GET.AZ.ACCOUNT.DETAILS
            IF R.AZ.ACCOUNT THEN
                GOSUB PROCESS.ACCOUNTS
            END
        REPEAT
    END ELSE
        SET.SUB.ACC.FLAG = 1
        AZ.SUB.ACC.ID = NEW.TODAY.ID
        GOSUB GET.AZ.ACCOUNT.DETAILS
        IF R.AZ.ACCOUNT THEN
            GOSUB PROCESS.ACCOUNTS
        END
    END

    IF MAIN.TYPE.CI NE 0 THEN ;*EN_10002969 - S
        CALL F.READU(FN.AZ.SCHEDULES,NEW.TODAY.ID,R.AZ.SCHEDULES,FV.AZ.SCHEDULES,ERR.AZ.SCH,'')
        LOCATE REPAY.DATE IN R.AZ.SCHEDULES<AZ.SLS.DATE,1> BY 'AR' SETTING Y.DATE.POS ELSE
            NULL
        END
* Update the new TYPE.CI details to Main AZ.SCHEDULES record
        R.AZ.SCHEDULES<AZ.SLS.DATE,Y.DATE.POS> = REPAY.DATE
        R.AZ.SCHEDULES<AZ.SLS.TYPE.CI,Y.DATE.POS> = MAIN.TYPE.CI
        R.AZ.SCHEDULES<AZ.SLS.LAST.CIGEN.DATE,Y.DATE.POS> = TODAY
        CALL F.WRITE(FN.AZ.SCHEDULES,NEW.TODAY.ID,R.AZ.SCHEDULES)
* CONSOL.INT.AMOUNT holds the sum of TYPE.CI of fixed rate contracts. As fixed rate TYPE.CI
* also added to MAIN.TYPE.CI along with Variable rate TYPE.CI, CONSOL.INT.AMOUNT is assigned to null here
* so that the TYPE.CI for master account is not updated with CONSOL.INT.AMOUNT.
        CONSOL.INT.AMOUNT = ''
    END   ;*EN_10002969 - E

    RETURN

***********************
GET.AZ.ACCOUNT.DETAILS:
***********************

    CALL F.READ(FN.AZ.ACCOUNT,AZ.SUB.ACC.ID,R.AZ.ACCOUNT,FV.AZ.ACCOUNT,ERR.AZ.ACC)

    RETURN

*****************
PROCESS.ACCOUNTS:
*****************

    AMOUNT = R.AZ.ACCOUNT<AZ.PRINCIPAL>
    INT.RATE = R.AZ.ACCOUNT<AZ.INTEREST.RATE>
    CURRENCY = R.AZ.ACCOUNT<AZ.CURRENCY>
    PRODUCT.CODE = R.AZ.ACCOUNT<AZ.ALL.IN.ONE.PRODUCT>
* EN_10002139 - S
    CALL EB.READ.PARAMETER(FN.AZ.PRODUCT.PARAMETER,'N','',R.AZ.PRODUCT.PARAMETER,PRODUCT.CODE,FV.AZ.PRODUCT.PARAMETER,ERR.AZ.PARAM)         ;* record stored dynamic array
* EN_10002139 - E
    IF ERR.AZ.PARAM THEN
        E = 'AZ.PRODUCT.PARAMETER ':PRODUCT.CODE:'-':ERR.AZ.PARAM
        GOSUB FATAL.ERROR
    END

    CARD.TYPE = R.AZ.PRODUCT.PARAMETER<AZ.APP.CARD.TYPE>
    INT.BASIS = R.AZ.PRODUCT.PARAMETER<AZ.APP.INT.BASIS>
    INT.BASIS = FIELD(INT.BASIS,' ',1)

    IF CARD.TYPE EQ '' THEN
        RETURN
    END

    CALL AZ.GET.CARD.REPAYMENT.DATE(NEW.TODAY.ID,REPAY.REC)
    REPAY.DATE = REPAY.REC<CARD.IS.REPAY.DATE>[1,8]

    IF R.AZ.PRODUCT.PARAMETER<AZ.APP.RATE.KEY> AND NOT(SET.SUB.ACC.FLAG) AND R.AZ.ACCOUNT<AZ.DD.INT.RATE> EQ '' THEN    ;*EN_10002969 - S
        CALL F.READU(FN.AZ.SCHEDULES,AZ.SUB.ACC.ID,R.AZ.SCHEDULES,FV.AZ.SCHEDULES,ERR.AZ.SCH,'')
        Y.SCH.NO = DCOUNT(R.AZ.SCHEDULES<AZ.SLS.DATE>,VM)
* All past R schedules except on value date has to be removed
        FOR Y.SCH.CNT = 2 TO Y.SCH.NO
            IF R.AZ.SCHEDULES<AZ.SLS.TYPE.R,Y.SCH.CNT> NE '' THEN
                GOSUB BUILD.AUTO.SCHEDULES
                RETURN
            END
        NEXT
        FLOAT.CCY = R.AZ.ACCOUNT<AZ.CURRENCY>
        RATE.KEY = R.AZ.PRODUCT.PARAMETER<AZ.APP.RATE.KEY>
        CALL EB.GET.FLOATING.RATE.CHANGES(FLOAT.CCY,RATE.KEY,PROCESS.DATE,FLOAT.DATES,FLOAT.RATES)
* If there is a BI rate change between Process date and repay date, then build the AZ schedule record
        LOCATE REPAY.DATE IN FLOAT.DATES<1,1> BY 'AR' SETTING Y.BRC.POS THEN
            GOSUB BUILD.AUTO.SCHEDULES
            RETURN
        END ELSE
            IF Y.BRC.POS NE '' AND Y.BRC.POS NE 1 THEN
                GOSUB BUILD.AUTO.SCHEDULES
                RETURN
            END
        END
    END   ;*EN_10002969 - E

    GOSUB CALC.INT.AMT
    GOSUB UPDATE.SCHEDULES

    RETURN

*************
CALC.INT.AMT:
*************
* Interest amount is calculated for the period.

    START.DATE = PROCESS.DATE
    IF LAST.DAY.INCL EQ 'Y' THEN        ;*CI_10017058 -S/E
        CALL CDT(REGION.CODE,START.DATE,'+1C')    ;* CI_10012584 - S/E
    END   ;*CI_10017058 -S/E
    END.DATE = REPAY.DATE
    INT.AMOUNT = ''
    INT.AMTS=''     ;*EN_10002949S/E
    CALL AZ.INTEREST.CALC(START.DATE,END.DATE,INT.RATE,AMOUNT,INT.BASIS,REGION.CODE,CURRENCY,LAST.DAY.INCL,INT.AMOUNT,INT.AMTS,RESERVED.3,RESERVED.2,RESERVED.1)          ;*EN_10002949S/E

    CONSOL.INT.AMOUNT += INT.AMOUNT

    RETURN

*****************
UPDATE.SCHEDULES:
*****************
* Update schedules for each account with the calculated interest amount.

    CALL F.READU(FN.AZ.SCHEDULES,AZ.SUB.ACC.ID,R.AZ.SCHEDULES,FV.AZ.SCHEDULES,ERR.AZ.SCH,'')
    IF ERR.AZ.SCH THEN
        E = 'AZ.SCHEDULES ':AZ.SUB.ACC.ID:'-':ERR.AZ.SCH
        GOSUB FATAL.ERROR
    END

    LOCATE REPAY.DATE IN R.AZ.SCHEDULES<AZ.SLS.DATE,1> BY 'AR' SETTING REP.POS THEN
        R.AZ.SCHEDULES<AZ.SLS.TYPE.CI,REP.POS> = INT.AMOUNT
        R.AZ.SCHEDULES<AZ.SLS.DATE,REP.POS> = REPAY.DATE
        R.AZ.SCHEDULES<AZ.SLS.LAST.CIGEN.DATE,REP.POS> = TODAY
    END ELSE
        IF REP.POS THEN
            R.AZ.SCHEDULES<AZ.SLS.TYPE.CI,REP.POS> = INT.AMOUNT
            R.AZ.SCHEDULES<AZ.SLS.DATE,REP.POS> = REPAY.DATE
            R.AZ.SCHEDULES<AZ.SLS.LAST.CIGEN.DATE,REP.POS> = TODAY
        END
    END
    IF AZ.SUB.ACC.ID NE NEW.TODAY.ID THEN         ;*EN_10002969 - S
        MAIN.TYPE.CI += R.AZ.SCHEDULES<AZ.SLS.TYPE.CI,REP.POS>
    END   ;*EN_10002969 - E
    CALL F.WRITE(FN.AZ.SCHEDULES,AZ.SUB.ACC.ID,R.AZ.SCHEDULES)

    RETURN

***************
CONSOL.INT.AMT:
***************
* Update the consolidated interest amount to the master account.

    IF SET.SUB.ACC.FLAG THEN
        RETURN
    END
* BG_100004742 - s
    IF CONSOL.INT.AMOUNT EQ '' THEN
        RETURN
    END
* BG_100004742 - e

    AZ.SUB.ACC.ID = NEW.TODAY.ID
    R.AZ.SCHEDULES = ''
    ERR.AZ.SCH = ''
    INT.AMOUNT = CONSOL.INT.AMOUNT
*
    GOSUB UPDATE.SCHEDULES
*
* BG_100004742 - s
    CONSOL.INT.AMOUNT = ''
* BG_100004742 - e


    RETURN
*-------------------  ;*EN_10002969 - S
BUILD.AUTO.SCHEDULES:
*-------------------
    CALL AZ.BUILD.AUTO.SCHEDULES(AZ.SUB.ACC.ID,R.AZ.ACCOUNT,R.AZ.PRODUCT.PARAMETER,PROCESS.DATE,R.AZ.SCHEDULES,'AUT',RESERVED.3,RESERVED.2,RESERVED.1)
    LOCATE REPAY.DATE IN R.AZ.SCHEDULES<AZ.SLS.DATE,1> BY 'AR' SETTING Y.DATE.POS THEN
* TYPE.CI of sub accounts are added to update the Main account TYPE.CI
        MAIN.TYPE.CI += R.AZ.SCHEDULES<AZ.SLS.TYPE.CI,Y.DATE.POS>
        Y.DATE.POS = ''
    END
    CALL F.WRITE(FN.AZ.SCHEDULES,AZ.SUB.ACC.ID,R.AZ.SCHEDULES)

    RETURN          ;*EN_10002969 - E


************
FATAL.ERROR:
************

    TEXT = E
    CALL FATAL.ERROR(TEXT)

EXIT.PROCESS:
    RETURN TO EXIT.PROCESS
    RETURN
*****************
* END OF CODING *
*****************
END

