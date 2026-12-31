*-----------------------------------------------------------------------------
* <Rating>439</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE AZ.PROCESS.CC.SCH(ACC.ID)

*******************************************
* This routine calculates the CC schedule amount based on the ratio specified
* in AZ.PRODUCT.PARAMETER and the range specified in it(if its RANGED REVOLVING).
* After calculating the CC amt this routine updates TYPE.CC field of
* AZ.SCHEDULES for that date(TODAY).
*
* INCOMING PARAMETERS:
* ********************
* ACC.ID - The Main account number
*
* OUTGOING PARAMETER:
* *******************
* None
*
*******************************************
*
*MODIFICATION HISTORY:
**********************
*
* 07/04/03 - EN_10001740/EN_10001773
*            New routine written
*
* 23/05/03 - BG_100004277/BG_100004267
*            Bug Fixes for Loan Pass
*
* 03/06/03 - BG_100004367/BG_100004445
*            Last repayment shld be only upto the
*            principal and not min repay amt. Logic
*            of CC amt calculation changed.
*
* 30/06/03 - BG_100004682
*            Move the call to AZ.GET.REPAYMENT.DATE
*            to initialise para. Appropriation logic
*            moved to AZ.GET.CC.AMT. So made a call
*            to that rtn and commented the logic here.
*
* 21/01/04 - CI_10016737 / CI_10016734 / CI_10016733
*            On Billing Close dates the Principal of the Last
*            Drawdown gets populated to the Principal of all the
*            earlier Drawdowns
*
* 31/01/04 - EN_10002139
*            Company level parameters in a MB environment.
*            Used EB.READ.PARAMETER routine to read the AZ.PRODUCT.PARAMETER file
*
* 27/07/04 - EN_10002284
*            A new field AZ.GRACE.PERIOD is intro in AZ.ACCOUNT and a variable
*            with the same name is used here.
*
* 01/06/05 - EN_10002529
*            Enable T24 Non Stop functionality.
*            Should not process the NS contract during COB.
*
* 22/06/05 - CI_10031468
*            Write back the changed grace period onto AZ.ACCOUNT which
*            is returned from AZ.GEN.CC.AMT routine.
*
* 23/04/06 - EN_10002912
*            Amendment of REPAYMENT.TYPE in AZ.LOANS. Changes are made to refer REPAYMENT.TYPE
*            from AZ.ACCOUNT instead of AZ.PRODUCT.PARAMETER in AZ.LOANs to give provision for
*            changing the REPAYMENT.TYPE during the life term of a contract.
*
* 24/05/06 - EN_10003021
*            LOC Repayment options .If hook up routine exist then system calculates CC.amt
*            based on the hook up routine else existing flow continues .If hookup routine
*            present then updation of CC.AMT in main and sub az files will be done in that routine itself.
*
* 17/07/09 - BG_100024557
*            If incoming argument ACC.ID has no AZ contract then return.
*
* 25/07/11 - Task: 236033
*            Defect: 126553 & Ref: HD1044026
*            When repayment and bill date falls holiday, System update the CC amount
*            in next repayment date position.
*
*******************************************

    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.ACCOUNT
    $INSERT I_F.AZ.ACCOUNT
    $INSERT I_F.AZ.PRODUCT.PARAMETER
    $INSERT I_F.AZ.SCHEDULES
    $INSERT I_F.CARD.ISSUE
    $INSERT I_AZ.PROCESS.CC.SCH.COMMON
    $INSERT I_BATCH.FILES

    NS.RESULT = ''  ;* EN_10002529 - S
    CALL AZ.NS.CHECK(ACC.ID,'NS.CONTRACT',NS.RESULT)        ;* Should not process the NS contract during COB.
    IF NS.RESULT EQ 'YES' THEN RETURN   ;* EN_10002529 - E

    CALL F.READ(FN.AZ.ACC,ACC.ID,MAIN.AZ.REC,FV.AZ.ACC,AZ.ACC.ERR)
    IF AZ.ACC.ERR THEN        ;*BG_100024557
        RETURN
    END

    GOSUB INITIALISE
    CC.AMT.RTN =''  ;*EN_10003021S
    CC.AMT.RTN = TRIM(AZ.APP.REC<AZ.APP.CC.AMT.RTN>)
    IF CC.AMT.RTN THEN
        CALL @CC.AMT.RTN(ACC.ID,SUB.ACC.REC,MAIN.AZ.REC,AZ.PROD,AZ.APP.REC,CARD.REC,RES.4,RES.3,RES.2,RES.1)
        IF ETEXT THEN RETURN
    END ELSE        ;*EN_10003021E
        LOOP
            REMOVE SUB.ACC.ID FROM SUB.ACC.REC SETTING SUB.ACC.POS
        WHILE SUB.ACC.ID:SUB.ACC.POS
            IF AZ.GRACE.PERIOD.FLG THEN
                CALL F.READU(FN.AZ.ACC,SUB.ACC.ID,AZ.ACC.REC,FV.AZ.ACC,AZ.ACC.ERR,'')
            END ELSE
                CALL F.READ(FN.AZ.ACC,SUB.ACC.ID,AZ.ACC.REC,FV.AZ.ACC,AZ.ACC.ERR)
            END
            IF AZ.ACC.REC<AZ.VALUE.DATE> GT CONTROL.LIST<1,1> THEN CONTINUE
            AZ.GRACE.PERIOD.REC<-1> = AZ.ACC.REC<AZ.CC.PR.GRACE.PERIOD>
            SUB.PRINCIPAL.REC<-1> = AZ.ACC.REC<AZ.PRINCIPAL>
        REPEAT
        IF AZ.REPAY.TYPE = 'CREDIT-CARD' THEN
            CALL AZ.GEN.CC.AMT(AZ.APP.REC,CONSOL.CC.AMT,MAIN.AZ.REC,SUB.PRINCIPAL.REC,AZ.GRACE.PERIOD.REC,SUB.CC.AMT)   ;*BG_100004684-S/E
            SUB.ACC.REC = SUB.ACC.REC
            CNT=0   ;*CI_10016733 - S/E
            LOOP
                REMOVE SUB.ACC.ID FROM SUB.ACC.REC SETTING SUB.ACC.POS
            WHILE SUB.ACC.ID:SUB.ACC.POS
*CI_10016733 - S
                CNT += 1
                IF AZ.GRACE.PERIOD.REC<CNT> <> '' THEN      ;* CI_10031468 S/E
                    CALL F.READU(FN.AZ.ACC,SUB.ACC.ID,AZ.ACC.REC,FV.AZ.ACC,AZ.ACC.ERR,'')
                    AZ.ACC.REC<AZ.CC.PR.GRACE.PERIOD> = AZ.GRACE.PERIOD.REC<CNT>
*CI_10016733 - E
                    CALL F.WRITE(FN.AZ.ACC,SUB.ACC.ID,AZ.ACC.REC)
                END ;* CI_10031468 S/E
            REPEAT

            GOSUB UPDATE.SUB.AZ.FILES
            GOSUB UPDATE.MAIN.AZ.FILES
        END
    END   ;*EN_10003021S/E
    RETURN

INITIALISE:
!----------

    LAST.REPAY.DATE = ''
    CALL F.READ(FN.AZ.ACT.SUB.ACC,ACC.ID,SUB.ACC.REC,FV.AZ.ACT.SUB.ACC,AZ.ACT.SUB.ACC.ERR)
    AZ.PROD = MAIN.AZ.REC<AZ.ALL.IN.ONE.PRODUCT>
    IF MAIN.AZ.REC<AZ.CC.PR.GRACE.PERIOD> THEN AZ.GRACE.PERIOD.FLG = 1 ELSE AZ.GRACE.PERIOD.FLG = ''
* EN_10002139 - S
    IF AZ.PROD THEN
        CALL EB.READ.PARAMETER(FN.AZ.APP,'N','',AZ.APP.REC,AZ.PROD,FV.AZ.APP,AZ.APP.ERR)  ;* record stored in dynamic array
    END
* EN_10002139 - E
    AZ.REPAY.TYPE = MAIN.AZ.REC<AZ.REPAYMENT.TYPE>          ;*EN_10002912S/E
    APPROP.TYPE = AZ.APP.REC<AZ.APP.APPROPRIATE.TYPE>
    REVOL.RAT = AZ.APP.REC<AZ.APP.REVOLVING.RATIO>
    HIGH.RANGE = AZ.APP.REC<AZ.APP.HIGHEST.RANGE>
    AMT.PERCENT = AZ.APP.REC<AZ.APP.AMT.PERCENT>
    CONSOL.PRINCE = 0
    CALL AZ.GET.CARD.REPAYMENT.DATE(ACC.ID,CARD.REC)        ;*BG_100004277 - S/E BG_100004682 - S
    REPAY.DATE = CARD.REC<CARD.IS.REPAY.DATE>[1,8]          ;*BG_100004682 - E

    LAST.REPAY.DATE = CARD.REC<CARD.IS.LST.REPAY.DATE>
    PROCESS.DATE = CONTROL.LIST<1,1>
    IF LAST.REPAY.DATE AND PROCESS.DATE LE LAST.REPAY.DATE THEN
        REPAY.DATE = LAST.REPAY.DATE
    END

    CONSOL.CC.AMT = ''        ;*BG_100004684-S
    SUB.CC.AMT = ''
    AZ.GRACE.PERIOD.REC = ''
    SUB.PRINCIPAL.REC = ''    ;*BG_100004684-E
    RETURN

PROCESS.FOR.PIA:
!---------------

    GRACE.PERIOD.AZ -= 1      ;* EN_10002284 - S
    AZ.ACC.REC<AZ.CC.PR.GRACE.PERIOD> = GRACE.PERIOD.AZ
    CALL F.WRITE(FN.AZ.ACC,SUB.ACC.ID,AZ.ACC.REC)
    IF GRACE.PERIOD.AZ EQ 0 AND AZ.REPAY.TYPE = 'CREDIT-CARD' THEN    ;* EN_10002284 - E
*         CC.AMT = SUB.PRINCIPAL
    END ELSE
        CC.AMT = 0
    END

    RETURN

PROCESS.FOR.AHA:
!---------------

    RANGE.POS = 1
    LOOP
        REMOVE HIGH.RANGE.AMT FROM HIGH.RANGE SETTING R.POS
    WHILE HIGH.RANGE.AMT:R.POS
        IF CONSOL.PRINCE <= HIGH.RANGE.AMT THEN
            HIGHEST.RANGE = HIGH.RANGE.AMT
            EXIT
        END
        RANGE.POS += 1
    REPEAT
    IF NOT(HIGHEST.RANGE) THEN
*               HIGHEST.RANGE = SUB.PRINCIPAL
    END
    IF AMT.PERCENT<1,RANGE.POS> = '' THEN
        CC.AMT = ((HIGHEST.RANGE * REVOL.RAT)/100)
    END ELSE
        BEGIN CASE
        CASE AMT.PERCENT<1,RANGE.POS>[1,1] = '*'
            CC.AMT = ((HIGHEST.RANGE * AMT.PERCENT<1,RANGE.POS>[2,99999])/100)
        CASE AMT.PERCENT<1,RANGE.POS>[1,1] = 'B'  ;*BG_100004277 - S
            CC.AMT = ((CONSOL.PRINCE * AMT.PERCENT<1,RANGE.POS>[3,99999])/100)  ;*BG_100004277 - E
        CASE OTHERWISE
            CC.AMT = AMT.PERCENT<1,RANGE.POS>
        END CASE
    END

    RETURN

UPDATE.SUB.AZ.FILES:
!-------------------

    SUB.ACC.CNT = 1
    SUB.ACC.REC = SUB.ACC.REC
    LOOP
        REMOVE SUB.ACC.ID FROM SUB.ACC.REC SETTING SUB.ACC.POS
    WHILE SUB.ACC.ID:SUB.ACC.POS
        CALL F.READU(FN.AZ.SCH,SUB.ACC.ID,AZ.SUB.SCH.REC,FV.AZ.SCH,AZ.SCH.ERR,'')
        CALL F.READ(FN.AZ.ACC,SUB.ACC.ID,AZ.SUB.ACC.REC,FV.AZ.ACC,AZ.ACC.ERR)
*         SUB.PRINCE = AZ.SUB.ACC.REC<AZ.PRINCIPAL>
*         IF APPROP.TYPE = 'PROPORTIONATE' THEN
*            GOSUB APPROPRIATE.PROP
*         END ELSE
*            GOSUB APPROPRIATE.FIFO
*         END
        LOCATE REPAY.DATE IN AZ.SUB.SCH.REC<AZ.SLS.DATE,1> SETTING SCH.POS THEN ;*BG_100004277 - S/E
            AZ.SUB.SCH.REC<AZ.SLS.TYPE.CC,SCH.POS> = SUB.CC.AMT<SUB.ACC.CNT>
        END ELSE
            MAX.SCH.CNT = DCOUNT(AZ.SUB.SCH.REC<AZ.SLS.DATE>,VM)
            AZ.SUB.SCH.REC<AZ.SLS.TYPE.CC,MAX.SCH.CNT+1> = SUB.CC.AMT<SUB.ACC.CNT>
            AZ.SUB.SCH.REC<AZ.SLS.DATE,MAX.SCH.CNT+1> = REPAY.DATE
        END
        CALL F.WRITE(FN.AZ.SCH,SUB.ACC.ID,AZ.SUB.SCH.REC)
        SUB.ACC.CNT += 1
    REPEAT
    RETURN

UPDATE.MAIN.AZ.FILES:
!--------------------

    CALL F.READU(FN.AZ.SCH,ACC.ID,AZ.ACC.SCH.REC,FV.AZ.SCH,AZ.SCH.ERR,'')
    LOCATE REPAY.DATE IN AZ.ACC.SCH.REC<AZ.SLS.DATE,1> SETTING AZ.SCH.POS THEN  ;*BG_100004277 - S/E
        AZ.ACC.SCH.REC<AZ.SLS.TYPE.CC,AZ.SCH.POS> = CONSOL.CC.AMT
    END ELSE
        MAX.AZ.SCH.CNT = DCOUNT(AZ.ACC.SCH.REC<AZ.SLS.DATE>,VM)
        AZ.ACC.SCH.REC<AZ.SLS.TYPE.CC,MAX.AZ.SCH.CNT+1> = CONSOL.CC.AMT
        AZ.ACC.SCH.REC<AZ.SLS.DATE,MAX.AZ.SCH.CNT+1> = REPAY.DATE
    END
    CALL F.WRITE(FN.AZ.SCH,ACC.ID,AZ.ACC.SCH.REC)
    RETURN
*BG_100004445 - S
APPROPRIATE.PROP:
!----------------

    SUB.CC.AMT = ''
*      SUB.CC.AMT = CC.AMT * (SUB.PRINCE/CONSOL.PRINCE)
    RETURN

APPROPRIATE.FIFO:
!----------------

    IF SUB.ACC.CNT = 1 THEN
*         IF CC.AMT <= SUB.PRINCE THEN
        SUB.CC.AMT = CC.AMT
    END ELSE
*            SUB.CC.AMT = SUB.PRINCE
*            RET.AMT = CC.AMT - SUB.PRINCE
    END
*      END ELSE
    IF RET.AMT THEN
*            IF RET.AMT <= SUB.PRINCE THEN
        SUB.CC.AMT = RET.AMT
        RET.AMT -= SUB.CC.AMT
*            END ELSE
*               SUB.CC.AMT = SUB.PRINCE
*               RET.AMT -= SUB.PRINCE
*            END
    END ELSE
        SUB.CC.AMT = 0
    END
*      END

    RETURN
*BG_100004445 - E
END

