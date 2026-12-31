* Version 4 12/07/88  GLOBUS Release No. G14.2.00 08/04/04
REM "I_LIMIT.HISTORY.MOVE",870311-001
*
* Used in below pgms
* 1.LIMIT.EXPIRED.MOVE
* 2.LIMIT.REP.LIAB.MOVE.ONLINE
**************************************************************************
* This insert file will delete the LIMIT record from live file and move
* to history and also remove the LIMIT ID from concat files LIMIT.LIABILITY
* and LIMIT.LINES
***************************************************************************
* Incoming arguments
* -------------------
* YLINE.NO - Hold the LIMIT ID
* MLIM.REC - Hold the LIMIT record for that ID
***************************************************************************
* MODIFICATION HISTORY
***************************************************************************
* 28/05/2003 - EN_10001726
*              Changed the MATWRITE to F.MATWRITE
*              DELETE to F.DELETE.
*
* 25/01/04 - GLOBUS_BG_100006070
*            To avoid Locking Problems some of the Concat files that cause
*            the problem are refrained from updation. Here Removed updation of
*            LIMIT.REVIEW.FQU and LIMIT.EXPIRY
*
* 26/10/2010 - DEFECT 32416 / TASK 34269
*              Intialized the R.NEW with the LIMIT record without RECORD.STATUS
*              and with CURR.NO not 1 to remove from concat files
*************************************************************************

* Move the existing LIMIT record to history
    YHIST.KEY = YLINE.ID:";":MLIM.REC(LI.CURR.NO)
    CALL F.MATWRITE("F.LIMIT$HIS",YHIST.KEY,MAT MLIM.REC,LI.AUDIT.DATE.TIME)
*-----------------------------------------------------------------------------

* Move the existing LIMIT record to history with RECORD STATUS
    MLIM.REC(LI.CURR.NO) += 1
    MAT R.NEW.SAVE = ''
    MAT R.NEW.SAVE = MAT R.NEW ;* Save R.NEW vaules
    V.SAVE = V ;* Store V value
    MAT R.NEW = MAT MLIM.REC ; * Intialize the R.NEW with the LIMIT record without RECORD.STATUS to remove from concat files
    V = LI.AUDIT.DATE.TIME ; * Populate the V common variable for LIMIT
    MLIM.REC(LI.RECORD.STATUS) = "REVE"
    MLIM.REC(LI.INPUTTER) = TNO:"_":OPERATOR
    X = OCONV(DATE(),"D-")
    X = X[9,2]:X[1,2]:X[4,2]:TIMEDATE()[1,2]:TIMEDATE()[4,2]
    MLIM.REC(LI.DATE.TIME) = X
    MLIM.REC(LI.AUTHORISER) = MLIM.REC(LI.INPUTTER)
    YHIST.KEY = YLINE.ID:";":MLIM.REC(LI.CURR.NO)
    CALL F.MATWRITE("F.LIMIT$HIS",YHIST.KEY,MAT MLIM.REC,LI.AUDIT.DATE.TIME)
*-----------------------------------------------------------------------------

* Remove the LIMIT ID from CONCAT files LIMMIT.LIABILITY and LIMIT.LINES
    ID.NEW = YLINE.ID
    IF MLIM.REC(LI.LIABILITY.NUMBER) THEN
        YFILE = "AL":FM:"LIMIT.LIABILITY" ; YNEW.CONCAT = ""
        YOLD.CONCAT = MLIM.REC(LI.LIABILITY.NUMBER)
        CALL TABLE.FILE.UPDATE (YFILE, YOLD.CONCAT, YNEW.CONCAT)
    END
    IF MLIM.REC(LI.CREDIT.LINE) THEN
        YFILE = "AL":FM:"LIMIT.LINES" ; YNEW.CONCAT = ""
        YOLD.CONCAT = MLIM.REC(LI.CREDIT.LINE)
        CALL TABLE.FILE.UPDATE (YFILE, YOLD.CONCAT, YNEW.CONCAT)
    END
*-----------------------------------------------------------------------------

* Delete the LIMIT record from LIVE file
    CALL F.DELETE("F.LIMIT",YLINE.ID)
*-----------------------------------------------------------------------------

    MAT R.NEW = MAT R.NEW.SAVE ;* Restore R.NEW vaules
    V = V.SAVE ;* Restore V value

*************************************************************************

