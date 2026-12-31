* Version 29 25/05/01  GLOBUS Release No. G12.0.00 29/06/01
*-----------------------------------------------------------------------------
* <Rating>-13</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE LIMIT.EXPIRED.MOVE(LIST.ID)
*
************************************************************************
*
* 17/07/02 - EN_10000833
* Multi- threading of LIMIT.REP.EXPIRED job. This routine does the job
* of moving the expired limits from the LIVE FILE to HISTORY FILE and
* does reporting too.The process of removing the expired limits from the
* LIVE FILE to HISTORY FILE is alone multi-thread by this routine :
* LIMIT.EXPIRED.MOVE.
* This is the Record routine which does the processing.All the common
* variables are declared in I_LIMIT.EXPIRED.MOVE.COMMON.All the files
* need for processing are initialised and opened in LIMIT.EXPIRED.MOVE.LOAD
* The select routine LIMIT.EXPIRED.MOVE.SELECT selects the limit ids that
* are to be moved to history.And the work file is cleared by post routine
* LIMIT.EXPIRED.MOVE.POST.
*
* 30/03/2010 - DEFECT 32416 / TASK 34269
*              CROSS COMPILATION
*              Initialized R.NEW and V with LIMIT in I_LIMIT.HISTORY.MOVE
*************************************************************************
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.LIMIT
    $INSERT I_F.LIMIT.REFERENCE
    $INSERT I_LIMIT.EXPIRED.MOVE.COMMON

    DIM MLIM.REC(LI.AUDIT.DATE.TIME)
    DIM R.NEW.SAVE(C$SYSDIM)
    MAT MLIM.REC = ''
    SIZE = LI.AUDIT.DATE.TIME
    YERR = ''
    CALL F.MATREAD(YF.LIMIT, LIST.ID, MAT MLIM.REC,SIZE,F.LIMIT,YERR)
    IF YERR THEN
        TEXT = "MISSING LIMIT ":LIST.ID
        GOSUB FATAL.ERROR
    END

    YLINE.ID = LIST.ID        ;* assign the selected record id to YLINE.ID.

* This insert file does the real prosessing of moving expired file from live to history file.

    $INSERT I_LIMIT.HISTORY.MOVE

    IF NOT(MLIM.REC(LI.RECORD.PARENT)) THEN
        CALL LIMIT.UPDATE.MAT(LIST.ID, MAT MLIM.REC)
    END
    RETURN

***********
FATAL.ERROR:
***********
    CALL FATAL.ERROR("LIMIT.EXPIRED.MOVE")
    END

*** end of program****
