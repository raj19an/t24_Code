*-----------------------------------------------------------------------------
* <Rating>-66</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE SEAT.CHECK.RESULTS.COB(RESULTS.ID)
*
* Just call SEAT.CHECK.RESULTS with COB.DATE, set to indicate the system needs to do
* a read of the record rather than a T.GET.IMAGE. because the code is almost the same
*
** Modification History
*------------------------------------------------------------------------------------------------
* 15/12/06    BG_100012536
*             Changes done to incorporate the checks for result defined at system level during COB
*
* 12/01/07    BG_100012756
*             Argument to SEAT.CHECK.RESULTS have been changed.
*
* 02/02/07    BG_100012378
*             Argument change to SEAT.CHECK.RESULTS
*
* 15/05/07    BG_100013880
*             SEAT.SCRIPT.RESULT.FILES record id, is changed to 'RESULTS.ID'
*
* 09/08/07    BG_100014805
*             Changes made to assign COB.STAGE with the appropriate values according to SCR.BATCH.STAGE
*
* 27/08/07    BG_100013437
*             Changes made to assign COB.STAGE as te PROCESS.NAME if it is run as a SERVICE.
*             Changes made to do SYSTEM.WIDE.CHECK only during END.OF.DAY.
*
* 02/11/07    BG_100015423
*             Changes made not to check results when running in RECORD mode.
*
* 17/11/07    BG_100015920
*             Changes made to call SEAT.UPDATE.IDS.IN.RESULT.FILES.
*
* 08/01/08    BG_100016576
*             Changes made to remove the check for not running in RECORD option as this check is
*             being made in the '.SELECT' routine.
*
* 17/03/08    BG_100017750
*             Changes made to check for SERVICE name in COB.STAGE.
*
* 25/03/09    BG_100022938
*             Changes made to also check updates at ONLINE batch stage.
*
* 27/05/09    BG_100023799
*             Service names in RF should be with company mnemonic (ie.., as like TSA record reference)
*
* 09/06/09 - BG_100023950
*            Open the file using READ or CACHE.READ ; instead of F.READ [because we are out of transaction boundary]
*------------------------------------------------------------------------------------------------
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_SEAT.CHECK.RESULTS.COMMON
    $INSERT I_F.SEAT.SCRIPT.RESULT.FILES
    $INSERT I_F.DATES
    $INSERT I_BATCH.FILES
    $INSERT I_F.SPF

    BEGIN CASE
    CASE CONTROL.LIST<1,1> = 'RESULT.FILES'
        GOSUB SCRIPT.WISE.CHECK

    CASE CONTROL.LIST<1,1> = 'SYSTEM.CHECKS' AND SCR.BATCH.STAGE[1,1] NE 'D'
        GOSUB SYSTEM.WIDE.CHECK

    END CASE

    RETURN
*--------------------------------------------------------------------------------------------------------------
SCRIPT.WISE.CHECK:
*------------------
* This code checks script wise results defined for COB

    E = ''
    TEXT = ''
    RESULT = ''

    BEGIN CASE
    CASE SCR.BATCH.STAGE[1,1] = ''      ;* online service
        COB.STAGE = PROCESS.NAME        ;* name of the service , pass this into SEAT.CHECK.RESULTS
    CASE SCR.BATCH.STAGE[1,1] = 'D'
        COB.STAGE = TODAY:'-SOD'
    CASE SCR.BATCH.STAGE[1,1] = 'S'
        COB.STAGE = TODAY:'-EOD'
    CASE SCR.BATCH.STAGE[1,1] = 'O'
        COB.STAGE = TODAY:'-ONLINE'
    END CASE


    SEAT.DET = ''   ;* initialise SEAT.DET
    RESULT.CONCAT.ID = COB.STAGE:'*':RESULTS.ID

    CALL SEAT.UPDATE.IDS.IN.RESULT.FILES(RESULTS.ID,RESULT.CONCAT.ID,SEAT.DET,'0',RESULT)
    CALL SEAT.CHECK.RESULTS(RESULTS.ID,COB.STAGE,'',RESULT) ;* BG_100012756
    IF RESULT THEN
        GOSUB UPDATE.RESULT
    END


    RETURN
*--------------------------------------------------------------------------------------------------------------
SYSTEM.WIDE.CHECK:
*------------------
* This code checks field values for system wide files

    FN.FILE.NAME = FIELD(RESULTS.ID,'*',2)
    FILE.NAME = FIELD(FN.FILE.NAME,'.',2,999)
    DATE.DEFINED = FIELD(RESULTS.ID,'*',4)
    RESULT = ''
    IF DATE.DEFINED = TODAY THEN
        CALL SEAT.CHECK.FILE.UPDATES(FILE.NAME,'','',RESULTS.ID,'',TODAY,'UPDATE',RESULT)
    END


    IF RESULT THEN  ;* Assign to common variables so that can be picked up in a SEAT routine
        GOSUB UPDATE.RESULT
    END
    RETURN
*---------------------------------------------------------------------------------------------------------------------------------
*---------------
UPDATE.RESULT:
*------------------------

    READ R.SEAT.SCRIPT.RESULT.FILES FROM F.SEAT.SCRIPT.RESULT.FILES,RESULTS.ID ELSE       ;* BG_100013880
        ER = 'READ ERROR'
    END
    TEXT = "APPLICATION :":R.SEAT.SCRIPT.RESULT.FILES<EB.SRF.APPLICATION>
    TEXT := "TRANSACTION.ID :":R.SEAT.SCRIPT.RESULT.FILES<EB.SRF.TRANSACTION.ID>
    TEXT := "TRANSACTION.COMPANY :":R.SEAT.SCRIPT.RESULT.FILES<EB.SRF.TRANSACTION.COMPANY>
    E<1> = RESULT<2>
    E<2> = RESULT<3>

    RETURN
END
