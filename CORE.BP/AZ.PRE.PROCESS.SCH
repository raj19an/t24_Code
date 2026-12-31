*-----------------------------------------------------------------------------
* <Rating>-59</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE AZ.PRE.PROCESS.SCH(AZ.ID)
*--------------------------------------------------------------------------------------------
* This job does the following: 1) Schedule rebuilding on EOD for all type of AZ contracts due
* to BI change. 2) 'B' schedule processing for AZ loans during EOD. 3) Updation AZ.ACCOUNT
* with latest eligible interest rate and interest key in AZ.SCHEDULES as per the rate change
* during SOD.
* SAR Ref: SAR-2005-02-10-0002
*--------------------------------------------------------------------------------------------
* 18/04/07 - EN_10003299
*            New routine.
*
*--------------------------------------------------------------------------------------------

    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_BATCH.FILES
    $INSERT I_F.AZ.ACCOUNT
    $INSERT I_F.AZ.PRODUCT.PARAMETER
    $INSERT I_F.AZ.SCHEDULES
    $INSERT I_AZ.COMMON
    $INSERT I_AZ.PRE.PROCESS.SCH.COMMON

    GOSUB INITIALISE

* Check for NS contract
    CALL AZ.NS.CHECK(AZ.ID,'NS.CONTRACT',NS.RESULT)
    IF NS.RESULT EQ 'YES' THEN
        AZ.ID = ''
        RETURN
    END

    GOSUB READ.FILES

    GOSUB CHECK.EOD.SOD

    GOSUB PROCESS

    RETURN

INITIALISE:
*---------

    NS.RESULT = ''
    R.AZ.ACCOUNT = ''
    R.AZ.PRODUCT = ''
    R.AZ.SCHEDULES = ''
    START.OF.DAY = ''
    END.OF.DAY = ''
    AZ.BSCH.DATES = ''
    AZ.RSCH.DATES = ''
    RSCH.DATE = ''
    BSCH.DATE = ''

    RETURN

READ.FILES:
*---------

    CALL F.READ(FN.AZ.ACCOUNT,AZ.ID,R.AZ.ACCOUNT,FV.AZ.ACCOUNT,ERR.AZ)

    APP.ID = R.AZ.ACCOUNT<AZ.ALL.IN.ONE.PRODUCT>

    CALL EB.READ.PARAMETER(FN.AZ.PRODUCT.PARAMETER,'N','',R.AZ.PRODUCT,APP.ID,FV.AZ.PRODUCT.PARAMETER,ERR.APP)

    LOAN.DEPOSIT = R.AZ.PRODUCT<AZ.APP.LOAN.DEPOSIT>

    RETURN

CHECK.EOD.SOD:
*------------

    IF C$BATCH.START.DATE NE TODAY THEN
        START.OF.DAY = 1
    END ELSE
        END.OF.DAY = 1
    END

    RETURN

PROCESS:
*------

    AZ.BSCH.DATES = AZ$PRE.B.DATES
    AZ.RSCH.DATES = AZ$PRE.R.DATES

*Process like schedule rebuilding will be done for BI rate change at AZ.SCHEDULES.UPDATE
    IF END.OF.DAY AND R.BI.RATE.CHANGE NE '' THEN
        CALL AZ.SCHEDULES.UPDATE(AZ.ID)
    END

*If there is any 'B' schedule for a date in AZ$PRE.B.DATES, then AZ.PROCESS.B.SCH called for executing that schedule.
    IF LOAN.DEPOSIT EQ 'LOAN' AND AZ.BSCH.DATES NE '' THEN

        CALL F.READ(FN.AZ.SCHEDULES,AZ.ID,R.AZ.SCHEDULES,FV.AZ.SCHEDULES,SCH.ERR)

        LOOP
            REMOVE BSCH.DATE FROM AZ.BSCH.DATES SETTING YDLIM
        WHILE BSCH.DATE:YDLIM

            LOCATE BSCH.DATE IN R.AZ.SCHEDULES<AZ.SLS.DATE,1> SETTING BSCH.POS ELSE
                BSCH.POS = ''
            END
            IF BSCH.POS AND R.AZ.SCHEDULES<AZ.SLS.TYPE.B,BSCH.POS> NE '' THEN
                CALL AZ.PROCESS.B.SCH(AZ.ID,BSCH.DATE)
            END

        REPEAT
    END

*If there is any 'R' schedule for a date in AZ$PRE.R.DATES, interest key in schedule has to be updated.
*INTEREST.RATE in AZ contract has to be updated with the latest eligible interest rate.
    IF START.OF.DAY AND AZ.RSCH.DATES NE '' THEN

        CALL F.READ(FN.AZ.SCHEDULES,AZ.ID,R.AZ.SCHEDULES,FV.AZ.SCHEDULES,SCH.ERR)

        LOOP
            REMOVE RSCH.DATE FROM AZ.RSCH.DATES SETTING Y.DLIM
        WHILE RSCH.DATE:Y.DLIM

            LOCATE RSCH.DATE IN R.AZ.SCHEDULES<AZ.SLS.DATE,1> SETTING RSCH.POS ELSE
                RSCH.POS = ''
            END
            IF RSCH.POS AND R.AZ.SCHEDULES<AZ.SLS.TYPE.R,RSCH.POS> NE '' THEN
                Y.INT.RATE = R.AZ.SCHEDULES<AZ.SLS.TYPE.R,RSCH.POS>
                GOSUB PROCESS.R.SCH
            END

        REPEAT
    END

    RETURN

PROCESS.R.SCH:
*------------

*Update AZ.SCHEDULES>AZ.SLS.INTEREST.KEY
    CALL AZ.UPDATE.INTEREST.KEY(AZ.ID,R.AZ.SCHEDULES,'',LOAN.DEPOSIT,'')

    CALL F.READ(FN.AZ.ACCOUNT,AZ.ID,R.AZ.ACCOUNT,FV.AZ.ACCOUNT,ERR.AZ)

*Update AZ.ACCOUNT with latest interest rate
    R.AZ.ACCOUNT<AZ.INTEREST.RATE> = Y.INT.RATE

    CALL F.WRITE(FN.AZ.ACCOUNT,AZ.ID,R.AZ.ACCOUNT)

    CALL F.WRITE(FN.AZ.SCHEDULES,AZ.ID,R.AZ.SCHEDULES)

    RETURN
END
*---------------------------------------* End of routine *---------------------------------------*
