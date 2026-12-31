*
*-----------------------------------------------------------------------------
* <Rating>-29</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE DC.HISTORY.MOVE(DC.ID,DC.REC,DC.UNAUTH.REC)
*
*************************************************************************
*
*************************************************************************
* Modifications:
* ==============
* 20/01/05 - BG_100007918
*            To write history records in the right order. The original
*            unauthorised DC record with ;1 and  the changed record
*            with ;2
*
* 03/07/09 - CI_10064364
*            Curr number updated wrongly for Suspense records.
*
*************************************************************************
*
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.DATA.CAPTURE
*************************************************************************
*
    GOSUB INITIALISATION

    GOSUB MOVE.TO.HIST
    RETURN
***********************************************************************
INITIALISATION:
    F.DATA.CAPTURE = ""
    CALL OPF("F.DATA.CAPTURE",F.DATA.CAPTURE)
    F.DATA.CAPTURE$NAU = ""
    CALL OPF("F.DATA.CAPTURE$NAU",F.DATA.CAPTURE$NAU)
    F.DATA.CAPTURE$HIS = ""
    CALL OPF("F.DATA.CAPTURE$HIS",F.DATA.CAPTURE$HIS)

    RETURN
***********************************************************************
MOVE.TO.HIST:

    BEGIN CASE
    CASE DC.REC<DC.DC.RECORD.STATUS>[2,3] = 'HLD'

    CASE DC.REC<DC.DC.RECORD.STATUS> = ''
        DC.REC<DC.DC.RECORD.STATUS> = 'MAT'
    CASE OTHERWISE
        DC.REC<DC.DC.RECORD.STATUS> = 'SUS'
    END CASE

    TIME.STAMP = TIMEDATE()
    X = OCONV(DATE(),"D-")
    X = X[9,2]:X[1,2]:X[4,2]:TIME.STAMP[1,2]:TIME.STAMP[4,2]
    DC.REC<DC.DC.DATE.TIME> = X
    DC.REC<DC.DC.INPUTTER> = 'DC.BATCH.COB'
    DC.REC<DC.DC.AUTHORISER> = 'DC.BATCH.COB'

* BG_100007918 S
    IF DC.UNAUTH.REC THEN
        DC.REC<DC.DC.CURR.NO> = DC.UNAUTH.REC<DC.DC.CURR.NO> + 1
        HIST.ID = DC.ID:';':DC.REC<DC.DC.CURR.NO>
    END ELSE
        HIST.ID = DC.ID:';':1
        DC.REC<DC.DC.CURR.NO> = 1
    END
* BG_100007918 E
    IF LEN(DC.ID) = 17 THEN
        CALL F.WRITE('F.DATA.CAPTURE$HIS', HIST.ID,DC.REC)
    END
* For Unauthorised item, write the original unauthorised entry as another history record
    IF DC.UNAUTH.REC THEN
        HIST.ID = DC.ID:';':DC.UNAUTH.REC<DC.DC.CURR.NO>    ;* BG_100007918 S/E
        IF LEN(DC.ID) = 17 THEN
            CALL F.WRITE('F.DATA.CAPTURE$HIS', HIST.ID,DC.UNAUTH.REC)
        END
    END
* Delete from LIVE file
* Check if there is a live record  first,delete it, otherwise
* check if there is an unauthorised record, and delete it.
    CALL F.DELETE('F.DATA.CAPTURE', DC.ID)
    CALL F.DELETE('F.DATA.CAPTURE$NAU', DC.ID)

    RETURN
*************************************************************************

END
