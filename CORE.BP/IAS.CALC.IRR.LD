*-----------------------------------------------------------------------------
* <Rating>1248</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE IAS.CALC.IRR.LD(TRAN.ID,R.RECORD.APPL,R.EVENT,Y.SCHED,Y.COMM,N.YTM)


*
*27/02/08 - BG_100022133
*           For REST schedule, charges collected till today should not be applied on outstanding principal as principal repayments would have
*           been done and applying charge amounts till today on outstanding principal would not give a correct EIR as charges can be high compared
*           to outstanding principal.
*
**********************************************************************************************

    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.DATES
    $INSERT I_TAEG.COMMON
    $INSERT I_LD.SCH.LIST
    $INSERT I_F.LD.LOANS.AND.DEPOSITS
    $INSERT I_F.LD.SCHEDULE.DEFINE
    $INSERT I_F.LMM.CHARGE.CONDITIONS

**********************************************************************************************
    EQU EVENT.DATE TO 1, PRIN.AMOUNT TO 2, INT.AMOUNT TO 3, TOT.AMOUNT TO 4

    CALC.TAEG = ''
    CALC.USURE = ''

    IF Y.SCHED <> 'FULL' THEN Y.SCHED = 'REST'

    IF N.YTM[1,1] = 'N' THEN SW.CALC.TAEG = 'N' ELSE SW.CALC.TAEG = 'Y'

    N.YTM = ''

    GOSUB EXTRACT.DATA

    RETURN

**********************************************************************************************
*************
EXTRACT.DATA:
*************

    EOD.Y.N = ''

    TAEG.OR.TEG = 'TAEG'      ;* Yearly interest instead of periodic one (TEG)

    LD.TAEG.REC = '' ; R.CONTRACT = '' ; SCHEDULE.RECORD = ''

    CALL Y.TAEG.LD.EXTRACT(TRAN.ID)
*     The TAEG calculation unique routine is executed with the EOD flag set to ''

    MOVEMENT.REC = LD.TAEG.REC
    IF MOVEMENT.REC<LD.SL.EVENT.DATE,1> = '' THEN RETURN    ;* Wrong TAKE-OVER

    ANN.MTHD = R.CONTRACT<LD.ANNUITY.PAY.METHOD>

*     The following schedule clean up removes all the events without payment plus all
*     the taxes, commissions, fees and charges that are not considered as interests.

    WORK.EVENT.DATE = ''
    WORK.INT.AMOUNT = ''
    WORK.PRIN.AMOUNT = ''
    WORK.TOTAL.PAYMENT = ''

    Y.NB.DECIMAL = 8
    Y.STEP.MIN = 1/10**(Y.NB.DECIMAL)



    I.WORK = 0 ; I.PAST.CAP = 0 ; I.PAST.INT = 0 ; I.PAST.DATE = ''
    NB.EVENTS.DATES = DCOUNT(MOVEMENT.REC<LD.SL.SCH.DATE.TYPE>,VM)
    NB.INTCAP.DATES = DCOUNT(MOVEMENT.REC<LD.SL.EVENT.DATE>,VM)
    FOR IJK = 1 TO NB.INTCAP.DATES
        I.PAST.COM = 0
        IF MOVEMENT.REC<LD.SL.TOTAL.PAYMENT,IJK> AND MOVEMENT.REC<LD.SL.EVENT.DATE,IJK> THEN
            INT.PLUS.CAP = MOVEMENT.REC<LD.SL.INT.AMOUNT,IJK> + MOVEMENT.REC<LD.SL.PRIN.AMOUNT,IJK>
            IF INT.PLUS.CAP <> MOVEMENT.REC<LD.SL.TOTAL.PAYMENT,IJK> THEN
                ANN.MTHD = ''
                MOVEMENT.REC<LD.SL.TOTAL.PAYMENT,IJK> = INT.PLUS.CAP
                FOR ILJ = 1 TO NB.EVENTS.DATES
                    IF MOVEMENT.REC<LD.SL.SCH.DATE.TYPE,ILJ> = MOVEMENT.REC<LD.SL.EVENT.DATE,IJK> THEN
                        SCH.TYPE = MOVEMENT.REC<LD.SL.SCH.TYPE,ILJ>
*
*                    The non interest nor tax events are treated here after
*
                        IF SCH.TYPE = 'FEE' OR SCH.TYPE = 'CHG' OR SCH.TYPE = 'COMM' THEN
                            IF Y.COMM = 'ALL' OR Y.COMM = SCH.TYPE THEN
                                I.PAST.COM += MOVEMENT.REC<LD.SL.SCH.AMT,ILJ>
                                MOVEMENT.REC<LD.SL.INT.AMOUNT,IJK> += MOVEMENT.REC<LD.SL.SCH.AMT,ILJ>
                                MOVEMENT.REC<LD.SL.TOTAL.PAYMENT,IJK> += MOVEMENT.REC<LD.SL.SCH.AMT,ILJ>
                            END
                        END
                    END
                NEXT ILJ
            END
            IF MOVEMENT.REC<LD.SL.TOTAL.PAYMENT,IJK> THEN
                IF Y.SCHED = 'REST' AND MOVEMENT.REC<LD.SL.EVENT.DATE,IJK> < R.DATES(EB.DAT.TODAY) THEN
                    I.PAST.DATE = MOVEMENT.REC<LD.SL.EVENT.DATE,IJK>
                    I.PAST.INT = I.PAST.COM
                    I.PAST.CAP += MOVEMENT.REC<LD.SL.PRIN.AMOUNT,IJK>
                END ELSE
                    IF I.PAST.DATE OR I.PAST.INT OR I.PAST.CAP THEN
                        I.WORK += 1
                        WORK.EVENT.DATE<1,I.WORK> = I.PAST.DATE
                        WORK.INT.AMOUNT<1,I.WORK> = I.PAST.INT
                        WORK.PRIN.AMOUNT<1,I.WORK> = I.PAST.CAP
                        WORK.TOTAL.PAYMENT<1,I.WORK> = I.PAST.INT + I.PAST.CAP
                        I.PAST.CAP = 0 ; I.PAST.INT = 0 ; I.PAST.DATE = ''
                    END
                    I.WORK += 1
                    WORK.EVENT.DATE<1,I.WORK> = MOVEMENT.REC<LD.SL.EVENT.DATE,IJK>
                    WORK.INT.AMOUNT<1,I.WORK> = MOVEMENT.REC<LD.SL.INT.AMOUNT,IJK>
                    WORK.PRIN.AMOUNT<1,I.WORK> = MOVEMENT.REC<LD.SL.PRIN.AMOUNT,IJK> + I.PAST.CAP
                    WORK.TOTAL.PAYMENT<1,I.WORK> = MOVEMENT.REC<LD.SL.TOTAL.PAYMENT,IJK> + I.PAST.CAP
                END
            END
        END
    NEXT IJK

    R.EVENT = ''
    R.EVENT<EVENT.DATE> = WORK.EVENT.DATE
    R.EVENT<PRIN.AMOUNT> = WORK.PRIN.AMOUNT
    R.EVENT<INT.AMOUNT> = WORK.INT.AMOUNT
    R.EVENT<TOT.AMOUNT> = WORK.TOTAL.PAYMENT

    R.RECORD.APPL = R.CONTRACT

    IF SW.CALC.TAEG = 'N' THEN RETURN

    CHRG.AMOUNT = 0

*For REST schedule, charges collected till today should not be applied on outstanding principal as principal repayments would have
*been done and applying charge amounts till today on outstanding principal would not give a correct EIR as charges can be high compared to outstanding principal.
*
    IF (Y.COMM = 'ALL' OR Y.COMM = 'CHG') AND NOT(Y.SCHED EQ "REST" AND R.EVENT<EVENT.DATE,1> GT R.RECORD.APPL<LD.VALUE.DATE>) THEN
        FOR IOT = 1 TO DCOUNT(R.CONTRACT<LD.CHRG.CODE>,VM)
            IF R.CONTRACT<LD.CHRG.CLAIM.DATE,IOT> > R.EVENT<EVENT.DATE,1> ELSE
                CHRG.AMOUNT += R.CONTRACT<LD.CHRG.AMOUNT,IOT>
            END
        NEXT IOT
    END

    S.AMT = -1 * R.EVENT<TOT.AMOUNT,1> - CHRG.AMOUNT

    N.CATEG = R.CONTRACT<LD.CATEGORY>
    N.RATE.TYPE = R.CONTRACT<LD.INT.RATE.TYPE>
    N.SPREAD = R.CONTRACT<LD.INTEREST.SPREAD>
    N.INT.KEY = R.CONTRACT<LD.INTEREST.KEY>
    N.START.DATE = R.EVENT<EVENT.DATE,1>
    N.MATURITY.DATE = R.CONTRACT<LD.FIN.MAT.DATE>
    N.AMT = S.AMT
    N.CCY = R.CONTRACT<LD.CURRENCY>
    INT1 = R.CONTRACT<LD.INTEREST.RATE>
    CALL Y.TAEG.INT.REF(N.RATE.TYPE,N.SPREAD,N.INT.KEY,N.START.DATE,N.MATURITY.DATE,N.AMT,N.CCY,N.CATEG,'',INT1,N.ERR)

    IF INT1 = '' THEN
        RETURN
    END ELSE
        INT1 = INT1/100


    END

    FN.LD.SCHEDULE.DEFINE = 'F.LD.SCHEDULE.DEFINE' ; F.LD.SCHEDULE.DEFINE = ''
    CALL OPF(FN.LD.SCHEDULE.DEFINE,F.LD.SCHEDULE.DEFINE)
    ER = ''
    CALL F.READ(FN.LD.SCHEDULE.DEFINE,TRAN.ID,SCHEDULE.RECORD,F.LD.SCHEDULE.DEFINE,ER)
*     Check if the frequency is the same for all the schedule events

    FREQUENCY = SCHEDULE.RECORD<LD.SD.FREQUENCY,1>
    FOR IOY = 2 TO DCOUNT(SCHEDULE.RECORD<LD.SD.FREQUENCY>,VM)
        IF FREQUENCY <> SCHEDULE.RECORD<LD.SD.FREQUENCY,IOY> THEN FREQUENCY = ''
    NEXT IOY

    FREQ = '' ; F1 = '' ; M = ''
    IF ANN.MTHD NE '' AND FREQUENCY <> '' THEN
        FREQ = RIGHT(FREQUENCY,1)
        BEGIN CASE
        CASE FREQ EQ 'M'
            M = 365/12
        CASE FREQ EQ 'W'
            M = 365/52
        CASE FREQ EQ 'D'
            M = 1
        CASE OTHERWISE
            RETURN
        END CASE
        FREQ.LEN = LEN(FREQUENCY) - 1
        F1 = FREQUENCY[1,FREQ.LEN]
        IF F1 EQ '' THEN F1 = 1
    END

*     The following routine will calculate the yearly effective interest related to the R.EVENT payment schedule.
*     If the annuity is the same for all events, the calculation considers each of them equally, otherwise, the
*     exact number of days is considered against a constant of 365 days in a year.


    CALL Y.TAEG.CALC(S.AMT,N.CCY,Y.NB.DECIMAL,R.EVENT,INT1,Y.STEP.MIN,FREQ,M,F1)

    N.YTM = CALC.TAEG

    RETURN

END

**********************************************************************************************
