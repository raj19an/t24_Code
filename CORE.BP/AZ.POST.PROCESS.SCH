*-----------------------------------------------------------------------------
* <Rating>-76</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE AZ.POST.PROCESS.SCH(AZ.ID)
*--------------------------------------------------------------------------------------------
* This job handles delivery, limit updation and cycling of 'R' schedules for AZ loans at EOD.
* During SOD, cycling of 'R' schedules is also handled here. For delivery process, AZ.DELIVERY
* routine is called. AZ.LIMIT.UPDATE routine is called to update limit.
* SAR Ref: SAR-2005-02-10-0002
*--------------------------------------------------------------------------------------------
* 18/04/07 - EN_10003299
*            New routine.
*
* 31/10/07 - CI_10051979
*            AC.ID is passed to AZ.CYCLE.SCHEDULE.DATE for reading AZ.SCHEDULES.
*
* 29/12/09 - CI_10068529
*            After deleting schedules if no schedules present in AZ then update SCHEDULES field 'Y' to 'N'
*
* 28/10/10 - Defect - 102007 / Task - 102915
*            Automatic rollover of Fixed deposits does not define schedules
*            based on ROLL.INT.CAP.FQU or CR.INT.FQU
*
*--------------------------------------------------------------------------------------------

    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_BATCH.FILES
    $INSERT I_F.ACCOUNT
    $INSERT I_F.AZ.ACCOUNT
    $INSERT I_F.AZ.PRODUCT.PARAMETER
    $INSERT I_F.DATES
    $INSERT I_F.SPF
    $INSERT I_AZ.COMMON
    $INSERT I_AZ.POST.PROCESS.SCH.COMMON

    GOSUB INITIALISE

* Check for NS contract *
    CALL AZ.NS.CHECK(AZ.ID,'NS.CONTRACT',NS.RESULT)
    IF NS.RESULT EQ 'YES' THEN
        RETURN
    END

    GOSUB READ.FILES

    GOSUB CHECK.EOD.SOD

    GOSUB PROCESS

    RETURN

INITIALISE:
*---------

    NS.RESULT = ''
    R.ACCOUNT = ''
    R.AZ.ACCOUNT = ''
    R.AZ.PRODUCT = ''
    Y.CHK.WRITE = ''
    START.OF.DAY = ''
    END.OF.DAY = ''
    R.INT.WORK = ''

    NEXT.WORK.DAY = R.DATES(EB.DAT.NEXT.WORKING.DAY)

    RETURN

READ.FILES:
*---------

    CALL F.READ(FN.ACCOUNT,AZ.ID,R.ACCOUNT,FV.ACCOUNT,ERR.ACC)

    CALL F.READ(FN.AZ.ACCOUNT,AZ.ID,R.AZ.ACCOUNT,FV.AZ.ACCOUNT,ERR.AZ)

    APP.ID = R.AZ.ACCOUNT<AZ.ALL.IN.ONE.PRODUCT>

    CALL EB.READ.PARAMETER(FN.AZ.PRODUCT.PARAMETER,'N','',R.AZ.PRODUCT,APP.ID,FV.AZ.PRODUCT.PARAMETER,ERR.APP)

    RETURN

CHECK.EOD.SOD:
*------------

    IF C$BATCH.START.DATE NE TODAY THEN
        START.OF.DAY = 1
        PROCESS.DATE = TODAY
    END ELSE
        END.OF.DAY = 1
        PROCESS.DATE = NEXT.WORK.DAY
    END

    RETURN

PROCESS:
*------

    LOAN.DEPOSIT = R.AZ.PRODUCT<AZ.APP.LOAN.DEPOSIT>
    INT.LIQ.ACC = R.ACCOUNT<AC.INTEREST.LIQU.ACCT>
    REPAY.STO.ACC = R.AZ.ACCOUNT<AZ.REPAY.STO.ACCT>
    MAT.DATE = R.AZ.ACCOUNT<AZ.MATURITY.DATE>

    BEGIN CASE

        CASE END.OF.DAY

            *If repay STO account present for a loan, then call delivery process
            IF REPAY.STO.ACC AND LOAN.DEPOSIT EQ 'LOAN' THEN
                CALL AZ.DELIVERY(AZ.ID,R.ACCOUNT,R.AZ.ACCOUNT,R.AZ.PRODUCT,'','','')
            END

            IF (MAT.DATE GE NEXT.WORK.DAY) AND NOT(INT.LIQ.ACC) AND LOAN.DEPOSIT EQ 'LOAN' THEN
                CALL AZ.LIMIT.UPDATE(AZ.ID,R.ACCOUNT,R.AZ.ACCOUNT,R.AZ.PRODUCT,'','','')
            END
            *Cycle 'R' sch date in AZ.ACCOUNT according to the frequency
            GOSUB CYCLE.R.SCH

        CASE START.OF.DAY

            GOSUB CYCLE.R.SCH

    END CASE

    RETURN

CYCLE.R.SCH:
*----------

    LOCATE 'R' IN R.AZ.ACCOUNT<AZ.TYPE.OF.SCHDLE,1> SETTING RPOS ELSE
        *Exit - No R sch exists in AZ contract
        RETURN
    END

    SCH.DATES = RAISE(R.AZ.ACCOUNT<AZ.FREQUENCY>)
    NO.OF.SCH = DCOUNT(SCH.DATES,FM)

    FOR SCH.CNT = 1 TO NO.OF.SCH

        SCH.FQU = R.AZ.ACCOUNT<AZ.FREQUENCY,SCH.CNT>[9,5]
        SCH.DATE = R.AZ.ACCOUNT<AZ.FREQUENCY,SCH.CNT>[1,8]

        BEGIN CASE

                *Do cycle only 'R' schedules
            CASE (R.AZ.ACCOUNT<AZ.TYPE.OF.SCHDLE,SCH.CNT> NE 'R')
                CONTINUE
                *Return if process date is less than 'R' schedule date
            CASE (R.AZ.ACCOUNT<AZ.TYPE.OF.SCHDLE,SCH.CNT> EQ 'R') AND (SCH.DATE GE PROCESS.DATE)
                EXIT

                *If frequency exists, schedule date has to be cycled to next date as per the frequency
            CASE SCH.FQU NE ''
                * AC.ID is passed along with the YNEXT.DATE,as AC.ID is not available in AZ.CYCLE.SCHEDULE.DATE for reading AZ.SCHEDULES.
                PROCESS.DATE<1> = PROCESS.DATE
                PROCESS.DATE<2> = AZ.ID
                CALL AZ.CYCLE.SCHEDULE.DATE(R.AZ.ACCOUNT,SCH.CNT,PROCESS.DATE,Y.CHK.WRITE)

                *If there is no frequency, then related values for this schedule have to be removed from AZ contract.
            CASE OTHERWISE
                Y.CHK.WRITE = 'Y'
                FOR Y.SCH.FLD = AZ.TYPE.OF.SCHDLE TO AZ.RES.5
                    DEL R.AZ.ACCOUNT<Y.SCH.FLD,SCH.CNT>
                NEXT Y.SCH.FLD
                SCH.CNT -= 1
                NO.OF.SCH -= 1
                DEL SCH.DATES<1,0,0>
                *After deleting schedules if no schedules present in AZ then update SCHEDULES field 'Y' to 'N'
                IF NOT(R.AZ.ACCOUNT<AZ.TYPE.OF.SCHDLE,1>)  AND R.AZ.ACCOUNT<AZ.REPAYMENT.TYPE> EQ "FIXED" AND R.AZ.ACCOUNT<AZ.MATURITY.DATE> GT R.DATES(EB.DAT.NEXT.WORKING.DAY) THEN
                    BEGIN CASE
                        CASE R.AZ.ACCOUNT<AZ.MATURITY.INSTR> = 'AUTOMATIC ROLLOVER'
                            R.AZ.ACCOUNT<AZ.TYPE.OF.SCHDLE,1> = 'I'
                            R.AZ.ACCOUNT<AZ.AMT.PERCENT,1> = ''
                            R.AZ.ACCOUNT<AZ.AMOUNT,1> = ''
                            R.AZ.ACCOUNT<AZ.FREQUENCY,1> = R.AZ.ACCOUNT<AZ.MATURITY.DATE>
                            R.AZ.ACCOUNT<AZ.NUMBER,1> = ''
                            R.AZ.ACCOUNT<AZ.RATE.SCH.KEY,1> = ''
                            R.AZ.ACCOUNT<AZ.RATE.SCH.SPREAD,1> = ''
                            R.AZ.ACCOUNT<AZ.RATE.SCH.OPERND,1> = ''
                            R.AZ.ACCOUNT<AZ.RATE.SCH.PERCNT,1> = ''
                            R.AZ.ACCOUNT<AZ.SCH.FIXED.RATE,1> = ''
                        CASE 1
                            R.AZ.ACCOUNT<AZ.SCHEDULES> = 'N'
                            R.AZ.ACCOUNT<AZ.CALCULATION.BASE> = 'PRINCIPAL'
                    END CASE
                END
        END CASE

    NEXT SCH.CNT

*Changed AZ contract record has to be written back to file
    IF Y.CHK.WRITE THEN

        IF R.SPF.SYSTEM<SPF.DATE.TIME.MV> EQ "YES" THEN
            R.AZ.ACCOUNT<AZ.INPUTTER,1> = 'AZ.POST.PROCESS.SCH'
        END ELSE
            R.AZ.ACCOUNT<AZ.INPUTTER> = 'AZ.POST.PROCESS.SCH'
        END
        R.AZ.ACCOUNT<AZ.AUTHORISER> = 'AZ.POST.PROCESS.SCH'

        GOSUB UPD.AZ.LIVE.HIS

    END

    RETURN

UPD.AZ.LIVE.HIS:
*--------------
*AZ.ACCOUNT$HIS is updated only once during COB for any number of schedule cycling. When any schedule is cycled,
*the original AZ.ACCOUNT record is moved to $HIS file and AZ.INTEREST.WORK file is updated for the AZ account
*ID as COB-AZ.ID only once. Any other cycling of any schedule will not move AZ record to $HIS in the same COB.
*In AZ.PURGE.LIST.FILES job, AZ.INTEREST.WORK file for COB-AZ.ID would be cleared.

    INT.WORK.ID = 'COB-':AZ.ID
    CALL F.READ(FN.AZ.INTEREST.WORK,INT.WORK.ID,R.INT.WORK,FV.AZ.INTEREST.WORK,INT.ERR)
    IF R.INT.WORK THEN
        CALL F.WRITE(FN.AZ.ACCOUNT,AZ.ID,R.AZ.ACCOUNT)
    END ELSE
        CALL AZ.AUTH.AND.HIST.WRITE('AZ.ACCOUNT',AZ.ID,R.AZ.ACCOUNT)
        R.INT.WORK<1> = TODAY
        CALL F.WRITE(FN.AZ.INTEREST.WORK,INT.WORK.ID,R.INT.WORK)
    END

    RETURN

    END
*---------------------------------------* End of routine *---------------------------------------*

