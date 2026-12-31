*-----------------------------------------------------------------------------
* <Rating>-33</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE AZ.PROCESS.I.SCH(U.AC.ID)
****************************************************************
* This job handles the 'I' schedule process. Currently it calls
* az.process.acap, but needs to be re-written to do the cap from
* az itself and not from ic.
****************************************************************
* MODIFICATIONS:
* --------------
* 08/07/04  - EN_10002223
*             New routine.
*
* 18/08/04  - BG_100007101
*             Calling the AZ.CAPITALISATION only in 'S' mode
*
* 05/01/05 - CI_10026091
*            Revert the changes in CD CI_10025670, since IC is picking up the
*            date from GCAP record, since there will not be any record in ACAP,
*            (during month end) and capitalising interest even I Sch is not defined.
*
* 08/01/05 - CI_10027149
*            Syntax of F.WRITE is wrong.
*
* 21/02/05 - CI_10027573
*            Dont write AZ.ACCOUNT to AZ.ACCOUNT$HIS during schedule cycling.
*            Use  F.WRITE to update the AZ.ACCOUNT record with scheduled frequency date.
*
* 20/08/05 - CI_10033681
*            I schedule for Deposits on the maturity.date is not allowed.
*            So do not cycle the I sch date, if the new sch.date after cycling
*            falls on the maturity.date
*
* 31/08/05 - EN_10002652
*            Add L or D into control list variable while enable the settlement priority during cob
*            So here assign the date value only into the U.PROCESS.DATE variable.
*
* 15/12/05 -  BG_100009857
*             If Interest amount is paid online, then ACT.I.AMT will be updated
*             with amount paid. Online repayments always have LAST.DAY.INCL
*             as 'NO'. Hence if the contract has LAST.DAY.INCL as YES, then the
*             system updates only 1 day intersest in ACT.I.AMT where as it
*             should have updated online amount repaid upto yeserday+ today's
*             interest amount.
*
* 19/04/06 - CI_10040590
*            Print  'NO INTEREST AMOUNT TO CAP' message with AZ account number
*
* 18/07/06 - CI_10042704
*            AZ.ACCOUNTs are made to capitalise based on the frequency set in ACCT.CAPITALISATION
*            instead of GROUP.CAPITALISATION.If 6th position of GROUP.ACCOUNT id is assigned with
*            next cap date,IC will not process the group capitalisation.
*
* 25/04/07 - EN_10003299
*            History file is updated due to 'I' schedule cycling.
*
* 31/10/07 - CI_10051979
*            AC.ID is passed to AZ.CYCLE.SCHEDULE.DATE for reading AZ.SCHEDULES.
*
* 29/12/09 - CI_10068529
*            After deleting schedules if no schedules present in AZ then update SCHEDULES field 'Y' to 'N'
*
* 28/10/10 - Defect - 102007 / Task - 102915
*            Instead of making the SCHEDULES as 'Y' introduce an I schedule on the maturity date.
*
************************************************************************
*
    $INSERT I_COMMON
    $INSERT I_EQUATE
*
    $INSERT I_AZ.EOD.PROCESS.SCH.COMMON
    $INSERT I_AZ.COMMON
    $INSERT I_BATCH.FILES
*
    $INSERT I_F.AZ.ACCOUNT
    $INSERT I_F.AZ.SCHEDULES
    $INSERT I_F.DATES         ;*CI_10026091 S
    $INSERT I_F.ACCT.CAPITALISATION     ;*CI_10026091 E
    $INSERT I_F.AZ.PRODUCT.PARAMETER    ;*CI_10033681 S/E
*
    U.PROCESS.DATE = CONTROL.LIST<1,1>[8]         ;* EN_10002652 - S/E
    U.INT.AMT = ''
*
*    U.SAVE.PROCESS.DATE = U.PROCESS.DATE          ;* The date might get changed in ICE...
*    CALL AZ.CAPITALISATION(U.AC.ID, U.SAVE.PROCESS.DATE, 'I', U.INT.AMT)        ;* This is only temp till az.cap is changed...
*    U.SAVE.INT.AMT = U.INT.AMT
*
    U.SAVE.PROCESS.DATE = U.PROCESS.DATE          ;* The date might get changed in ICE...
    CALL AZ.CAPITALISATION(U.AC.ID, U.SAVE.PROCESS.DATE, 'S', U.INT.AMT)        ;* This does the cap by calling int.charge.enter...
*
*    U.INT.AMT = U.SAVE.INT.AMT
*
* Now update the cap amount into az.schedules so that the 'N' sch can use this to collect from the repay account...
*
    R.AZ.SCHEDULES = ''
    U.ERR = ''
    CALL F.READU(FN.AZ.SCHEDULES, U.AC.ID, R.AZ.SCHEDULES, FV.AZ.SCHEDULES, U.ERR, '')
    IF R.AZ.SCHEDULES THEN
        U.DATE.MV = ''
        LOCATE U.PROCESS.DATE IN R.AZ.SCHEDULES<AZ.SLS.DATE, 1> SETTING U.DATE.MV THEN
            * BG_100009857 S
            CALL DBR('AZ.ACCOUNT':FM:AZ.LAST.DAY.INCL,U.AC.ID,LAST.DAY.INCL)
            IF LAST.DAY.INCL THEN
                R.AZ.SCHEDULES<AZ.SLS.ACT.I.AMT, U.DATE.MV> += U.INT.AMT        ;* The actual amount that was capped by ICE...
            END ELSE
                R.AZ.SCHEDULES<AZ.SLS.ACT.I.AMT, U.DATE.MV> = U.INT.AMT
            END
            * BG_100009857 E
        END ELSE    ;* Control should never ever come here...
            TEXT = 'AZ.SCHEDULES RECORD FOR ': U.AC.ID : ' CORRUPT, SCHEDULE DATE ': U.PROCESS.DATE : ' NOT FOUND IN THE RECORD.'
            CALL FATAL.ERROR('AZ.PROCESS.I.SCH')
        END
    END ELSE        ;* Highly unlikely to happen...
        TEXT = 'AZ.SCHEDULES RECORD FOR ': U.AC.ID : ' NOT FOUND.'
        CALL FATAL.ERROR('AZ.PROCESS.I.SCH')
    END
    CALL F.WRITE(FN.AZ.SCHEDULES, U.AC.ID, R.AZ.SCHEDULES)
*
* Delete the ACCT.CAPITALISATION record, if present, so that IC does not pick this account for cap...
*
    U.ERR = ''
    U.ACAP.REC = ''
* Check if there is any PD or Overdues for the account on maturity, If present don't purge
* the ACAP record, just cycle I schedule to next working day.
    CALL F.READ(FN.AZ.ACCOUNT, U.AC.ID, R.AZ.ACCOUNT, FV.AZ.ACCOUNT, U.ERR)     ;* Read AZ account  ;*CI_10026091 S
    APP.ID = R.AZ.ACCOUNT<AZ.ALL.IN.ONE.PRODUCT>  ;*CI_10033681 S
    CALL EB.READ.PARAMETER(FN.AZ.PRODUCT.PARAMETER,'N','',APP.REC,APP.ID,FV.AZ.PRODUCT.PARAMETER,APP.ERR)     ;* record stored in dynamic array
    LOAN.DEPOSIT = APP.REC<AZ.APP.LOAN.DEPOSIT>   ;*CI_10033681 E
    IF U.PROCESS.DATE EQ R.AZ.ACCOUNT<AZ.MATURITY.DATE> THEN          ;*CI_10026091 E
        U.CAP.REC = ''
        CALL F.READU(FN.ACCT.CAPITALISATION, U.AC.ID, U.ACAP.REC, FV.ACCT.CAPITALISATION, U.ERR, '')
        IF NOT(U.ERR) THEN
            U.CAP.REC<IC.ACCAP.CR.CAP.FREQUENCY> = R.DATES(EB.DAT.NEXT.WORKING.DAY):'M9931'         ;*CI_10026091 S
            U.CAP.REC<IC.ACCAP.DR.CAP.FREQUENCY> = R.DATES(EB.DAT.NEXT.WORKING.DAY):'M9931'
            CALL F.WRITE(FN.ACCT.CAPITALISATION,U.AC.ID,U.CAP.REC)    ;* CI_10027149 - E
            SAVE.MATURITY.DATE = R.DATES(EB.DAT.NEXT.WORKING.DAY)     ;* CI_10042704 -S
            GOSUB UPDATE.ACCOUNT        ;* CI_10042704 -E
        END
    END
*    IF U.ACAP.REC THEN
*        CALL F.DELETE(FN.ACCT.CAPITALISATION, U.AC.ID)
*    END  ;*CI_10026091 E
    GOSUB CYCLE.I.FREQUENCY

*
    RETURN
*
CYCLE.I.FREQUENCY:
* cycling para calling for I schedule only

*    CALL F.READ(FN.AZ.ACCOUNT, U.AC.ID, R.AZ.ACCOUNT, FV.AZ.ACCOUNT, U.ERR)     ;* Read AZ account  ;*CI_10026091 S/E

* Generate Next Calendar Date, Because SCH Cycling up to Next Calendar date
    SAVE.COMI = COMI
    COMI = U.PROCESS.DATE:'DAILY'
    CALL CFQ
    YNEXT.DATE = COMI[1,8]
    COMI = SAVE.COMI

* Update the cycle schedules date
    CNT.TYP.SCH = DCOUNT(R.AZ.ACCOUNT<AZ.TYPE.OF.SCHDLE>,VM)
    FOR CNT = 1 TO CNT.TYP.SCH
        IF R.AZ.ACCOUNT<AZ.TYPE.OF.SCHDLE,CNT> NE 'I' THEN CONTINUE
        GOSUB CYCLE.SCHEDULE.DATE
    NEXT CNT
*
    RETURN

*
CYCLE.SCHEDULE.DATE:
*-------------------
    YCHK.WRITE = ''
* AC.ID is passed along with the YNEXT.DATE,as AC.ID is not available in AZ.CYCLE.SCHEDULE.DATE for reading AZ.SCHEDULES.
    YNEXT.DATE<1> = YNEXT.DATE
    YNEXT.DATE<2> = U.AC.ID
    CALL AZ.CYCLE.SCHEDULE.DATE(R.AZ.ACCOUNT,CNT,YNEXT.DATE,YCHK.WRITE)         ;* Schedule cycling routine
    SCH.FREQUENCY = R.AZ.ACCOUNT<AZ.FREQUENCY,CNT>[9,5]
    SCH.DATE = R.AZ.ACCOUNT<AZ.FREQUENCY,CNT>[1,8]
    IF NOT(SCH.FREQUENCY) AND SCH.DATE LT YNEXT.DATE OR (SCH.DATE AND SCH.DATE GE R.AZ.ACCOUNT<AZ.MATURITY.DATE> AND LOAN.DEPOSIT = 'DEPOSIT') THEN   ;* Schedule Completed  ;*CI_10033681 S/E
        YCHK.WRITE = 'Y'      ;* changing the schedules
        FOR YI = AZ.TYPE.OF.SCHDLE TO AZ.RES.5    ;* remove the completed schedule frequencey
            DEL R.AZ.ACCOUNT<YI,CNT>
        NEXT YI
        CNT -= 1
        CNT.TYP.SCH -= 1
        *After deleting schedules if no schedules present in AZ then introduce an 'I' schedule on the maturity date.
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
    END
    IF YCHK.WRITE THEN        ;* Schedule has been Changed
        GOSUB UPD.AZ.LIVE.HIS
    END
    RETURN

*

UPDATE.ACCOUNT:
*-------------
    AC.FIELD.VALUES = ''      ;* CI_10042704 -S
    AC.FIELD.VALUES<5> = SAVE.MATURITY.DATE
    CALL AZ.UPDATE.ACCOUNT(U.AC.ID,'', AC.FIELD.VALUES)
*
    RETURN          ;* CI_10042704 -E
*
UPD.AZ.LIVE.HIS:
*--------------
*AZ.ACCOUNT$HIS is updated only once during COB for any number of schedule cycling. When any schedule is cycled,
*the original AZ.ACCOUNT record is moved to $HIS file and AZ.INTEREST.WORK file is updated for the AZ account
*ID as COB-AZ.ID only once. Any other cycling of any schedule will not move AZ record to $HIS in the same COB.
*In AZ.PURGE.LIST.FILES job, AZ.INTEREST.WORK file for COB-AZ.ID would be cleared.

    R.INT.WORK = ''
    INT.WORK.ID = 'COB-':U.AC.ID
    CALL F.READ(FN.AZ.INTEREST.WORK,INT.WORK.ID,R.INT.WORK,FV.AZ.INTEREST.WORK,INT.ERR)
    IF R.INT.WORK THEN
        CALL F.WRITE(FN.AZ.ACCOUNT,U.AC.ID,R.AZ.ACCOUNT)
    END ELSE
        CALL AZ.AUTH.AND.HIST.WRITE('AZ.ACCOUNT',U.AC.ID,R.AZ.ACCOUNT)
        R.INT.WORK<1> = TODAY
        CALL F.WRITE(FN.AZ.INTEREST.WORK,INT.WORK.ID,R.INT.WORK)
    END

    RETURN

    END
