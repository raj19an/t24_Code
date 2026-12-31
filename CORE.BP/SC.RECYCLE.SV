*-----------------------------------------------------------------------------
* <Rating>-48</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE SC.RECYCLE.SV(FEES.TYPE)
*-----------------------------------------------------------------------------
* Routine to nullify VALUE.DATE and POST.CHARGES field in
* safecustody values after posting the fees either online
* or batch.

* This routine is called by batch and posting services
* Called by COB through SC.BATCH.START batch to reset
* both SC & IC fees.
* Called from services to reset either SC or IC dependent
* on which fees have been posted.
*---------------------------------------------------
* 23/06/05 - CI_10031530
*             Set POST.CHARGES to NO its a mandatory field
*
* 31/07/06 - BG_100011786
*            SAFECUSTODY.VALUES file to be read with EB.READ.PARAMETER
*
* 30/07/08 - GLOBUS_CI_10057034 - dgearing@temenos.com
*            call eb.read.parameter with a lock flag otherwise it
*            uses cache.read and first update (from cob) is lost
*
* 29/10/09 - 6828 - dgearing@temenos.com
*            The COB reset job now run in two batches.
*            If daily accrual is set then reset should happen in
*            sc.sys.end.of.day, if not then reset happens in
*            sc.batch.start.
*
* 20/12/10 - DEFECT:117364 TASK:120410
*            COB crash in the job SC.SAFE.ADV.POST
*---------------------------------------------------
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.SAFECUSTODY.VALUES
    $INSERT I_F.USER
    $INSERT I_BATCH.FILES

    GOSUB INITIALISE
    GOSUB PROCESS

    RETURN


*********************
INITIALISE:
*********************

    READ.ERROR = ''
    R.SCV = ''
    DO.WRITE = 0
    BATCH.NAME = BATCH.INFO<1> ; * what batch are we running?

    RETURN

*********************
PROCESS:
*********************

    PARAM.ID = ''
* Read with lock as we might update.
    CALL EB.READ.PARAMETER('F.SAFECUSTODY.VALUES','Y','',R.SCV,PARAM.ID,'',READ.ERROR) ; * CI_10057034
    IF READ.ERROR THEN
        RETURN
    END
    DAILY.ACCRUAL = @FALSE ; * is daily accrual setup for this fee type?
    LOCATE FEES.TYPE IN R.SCV<SC.SCV.CHARGE.TYPE,1> SETTING FOUND THEN
        DAILY.ACCRUAL = (R.SCV<SC.SCV.PERFORM.ACCRUAL,FOUND> = "DAILY") ; * Determine if daily accrual run for this fee type
        * Fee type is setup, if either post.charges or value.date are set
        * then they should be cleared
        BEGIN CASE
            CASE INDEX(BATCH.INFO<1>,'SC.BATCH.START',1) AND DAILY.ACCRUAL
                * we're in the COB and it's sc.batch.start & daily accrual is set
                * so we want to do NOT want to do the reset now
                * as it should be done in sc.sys.end.of.day

            CASE INDEX(BATCH.INFO<1>,'SC.SYS.END.OF.DAY',1) AND NOT(DAILY.ACCRUAL)
                * we're in the COB and it's sc.sys.end.of.day & daily accrual is NOT set
                * so we want to do NOT want to do the reset now
                * as it should be done in sc.batch.start

            CASE R.SCV<SC.SCV.POST.CHARGES,FOUND> NE 'NO' OR R.SCV<SC.SCV.VALUE.DATE,FOUND> NE ''      ;* CI_10057034
                GOSUB CLEAR.THE.FIELDS ; *Clear fields and write record ; * CI_10057034
        END CASE
    END
    CALL F.RELEASE('F.SAFECUSTODY.VALUES',PARAM.ID,'') ; * CI_10057034

    RETURN

*-----------------------------------------------------------------------------
*** <region name= CLEAR.THE.FIELDS>
CLEAR.THE.FIELDS:
*** <desc>Clear fields and write record </desc>

* Clear the fields
    R.SCV<SC.SCV.POST.CHARGES,FOUND> = 'NO'
    R.SCV<SC.SCV.VALUE.DATE,FOUND> = ''
* update the audit fields
    R.SCV<SC.SCV.INPUTTER> = TNO:'_':OPERATOR
    X = OCONV(DATE(),"D-")
    X = X[9,2]:X[1,2]:X[4,2]:TIME.STAMP[1,2]:TIME.STAMP[4,2]
    R.SCV<SC.SCV.DATE.TIME> = X
    R.SCV<SC.SCV.AUTHORISER> = TNO:'_':OPERATOR
    R.SCV<SC.SCV.CO.CODE> = ID.COMPANY
    R.SCV<SC.SCV.DEPT.CODE> = R.USER<EB.USE.DEPARTMENT.CODE>
    R.SCV<SC.SCV.AUDITOR.CODE> = ''
    R.SCV<SC.SCV.AUDIT.DATE.TIME> = ''
* write the record
    CALL F.WRITE('F.SAFECUSTODY.VALUES',PARAM.ID,R.SCV) ; * CI_10057034

    RETURN
*** </region>

    END

