* Version 3 02/06/00  GLOBUS Release No. G10.2.01 25/02/00
*-----------------------------------------------------------------------------
* <Rating>65</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE COLLATERAL.ALLOCATION.I
*
*     COLLATERAL ALLOCATION (PART I)
*     ==============================
*
*     Creates inverted work file from collateral allocation table and CRF
*     lines:
*
*     F.RE.CO.CONSOL.LINE
*     -------------------
*     0 CONSOL KEY
*     1 ASSET TYPE
*     2 SOURCE LINE
*
*     which is used in PART II.
*
* 18/01/08 - BG_100016719
*           RE.CO.CONSOL.LINE is populated with all the asset types mentioned in
*           RE.STAT.LINE.CONT.
*
* 03/05/10 - DEFECT 32847 / TASK 45618
*            Remove calling EXECUTE and use DAS to select records as per standard.
*

    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.COLLATERAL.ALLOCATION
    $INSERT I_F.RE.STAT.LINE.CONT
    $INSERT I_DAS.RE.STAT.LINE.CONT
*
    EQUATE REPORT.ID TO ID.NEW
    RE.STAT.LINE.CONT.FILE='F.RE.STAT.LINE.CONT'; F.RE.STAT.LINE.CONT=''
**HY9200721
*
    REPORT.ID = FIELD(REPORT.ID, ".",1 )
*
    CALL OPF(RE.STAT.LINE.CONT.FILE,F.RE.STAT.LINE.CONT)
    F.RE.CO.CONSOL.LINE=''; CALL OPF('F.RE.CO.CONSOL.LINE',F.RE.CO.CONSOL.LINE)
    ER=''
*
*=====MAIN CONTROL=======================================================
*

    ID.LIST = dasReStatLineContIdLikeIdWithAsstKey
    THE.ARGS = REPORT.ID
    CALL DAS('RE.STAT.LINE.CONT', ID.LIST, THE.ARGS, '')
    IF ID.LIST THEN
        SOURCE.LINES=R.NEW(COLL.ALL.SOURCE.LINE)
        CONVERT VM:SM TO FM:FM IN SOURCE.LINES
        LOOP
            REMOVE RE.STAT.LINE.CONT.ID FROM ID.LIST SETTING POS
        WHILE RE.STAT.LINE.CONT.ID:POS DO
            LINE.ID=FIELD(RE.STAT.LINE.CONT.ID,'.',2)
            LOCATE LINE.ID IN SOURCE.LINES<1> SETTING A$ THEN
                GOSUB RE.STAT.LINE.CONT
            END
        REPEAT
    END ELSE
        ER='NO RECORDS SELECTED - &':FM:RE.STAT.LINE.CONT.FILE
    END
    ETEXT=ER
    RETURN
*
*-----RE STAT LINE CONT--------------------------------------------------
*
RE.STAT.LINE.CONT:
    READ RE.STAT.LINE.CONT FROM F.RE.STAT.LINE.CONT,RE.STAT.LINE.CONT.ID THEN
        ASST.CONSOL.KEYS=RE.STAT.LINE.CONT<RE.SLC.ASST.CONSOL.KEY>
        ASSET.TYPES=RE.STAT.LINE.CONT<RE.SLC.ASSET.TYPE>
        IDX = 0
        LOOP
            IDX+=1
            REMOVE RE.CO.CONSOL.LINE.ID FROM ASST.CONSOL.KEYS SETTING RE.STAT.LINE.CONT.REMOVE
            ASSET.EACH.CONSOL = ASSET.TYPES<1,IDX>
            LOOP
                REMOVE ASSET.TYPE FROM ASSET.EACH.CONSOL SETTING ASSET.TYPE.POS
            WHILE ASSET.TYPE:ASSET.TYPE.POS
                GOSUB RE.CO.CONSOL.LINE
            REPEAT
        WHILE RE.STAT.LINE.CONT.REMOVE DO
        REPEAT
    END ELSE
        TEXT='MISSING & RECORD -&':FM:'RE.STAT.LINE.CONT':VM:RE.STAT.LINE.CONT.ID ; GOTO FATAL.ERROR
    END
    RETURN
*
*-----RE CO CONSOL LINE--------------------------------------------------
*
RE.CO.CONSOL.LINE:
    READ RE.CO.CONSOL.LINE FROM F.RE.CO.CONSOL.LINE,RE.CO.CONSOL.LINE.ID THEN
        RE.CO.CONSOL.LINE<1,-1>=ASSET.TYPE
        RE.CO.CONSOL.LINE<2,-1>=LINE.ID
    END ELSE
        RE.CO.CONSOL.LINE=ASSET.TYPE:FM:LINE.ID
    END
    WRITE RE.CO.CONSOL.LINE ON F.RE.CO.CONSOL.LINE,RE.CO.CONSOL.LINE.ID
    RETURN
*
*-----FATAL ERROR--------------------------------------------------------
*
FATAL.ERROR:
    CALL FATAL.ERROR('COLLATERAL.ALLOCATION.I')
    END

