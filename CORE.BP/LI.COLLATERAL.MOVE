* Version 7 08/06/01  GLOBUS Release No. G12.0.00 19/06/01
*-----------------------------------------------------------------------------
* <Rating>1770</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE LI.COLLATERAL.MOVE(RIGHT.ID)

*
* This program checks in the work file (COLLATERAL.MOVE) to see if
* any Limit has move to another. If so COLLATERAL.RIGHT is selected
* and each Limit.reference is checked for change.
* The work file COLLATERAL.MOVE is updated in the END.OF.DAY program
* LIMIT.REP.LIAB.MOVE and this program clear's this file when finished.
*
*
* PIF 9401098 - 4/10/94 - Change pgm to goto Report.End even if
*                         LI.COLLATERAL.WORK file empty.
*
*
* 30/05/95 - GB9500650
*            Incorrect use of R.NEW(X,Y) should be R.NEW(X)<1,y>
*
* 15/05/1995  -  GB9500588
*                The CONCATFILE.APPLICATION section has been amended to
*                set the variable YAPPLICATION to SL if the concatfile
*                begins SL.
*
* 29/01/97 - GB9700097
*            An Eod crash is caused due to a field incorrectly referenced
*
* 04/02/99 - GB9900136
*            Add LC option.
*
* 06/06/2001 - GB0101673
*         This job LI.COLLATERAL.MOVE is attached to two processes
*         SYSTEM.LIMIT.EOD1 and SYSTEM.LIMIT.EOD. Changes made to
*         decide - job in any one process to be run, based on values
*         in the fields PROCS.LIMIT.SWEEP and BATCH.STAGE in
*         LIMIT.PARAMETER.
*
* 14/08/01 - CHANGE DOCUMENT NUMBER : GLOBUS_EN_10000054
*
* 28/09/01 - CI_101764
*            Collateral Right not updated properly When the Attached
*            Limit reference is reversed at eod because of change in
*            Liability.This results Fatal Error in JLMT.COLLATERAL
*            in System.Limit.Eod.
*
* 19/11/02 - CI_10004796
*            Processing for Syndicated loans corrected.
*
* 19.05/2003 - EN_10001726
*              Code has been done to update the file LIMIT.REP.KEYS
*              for generating the report COLLATERAL.AMENDMENT,which
*              has been done as a separate batch job next to LI.COL
*              LATERAL.MOVE. Changed READ to F.READ.
*
* 11/06/03 - CI_10009843
*            Collateral Right not updated properly when the there is
*            change in Liability.This results in a fatal error in
*            COLLATERAL.LIMIT.EOD in SYSTEM.LIMIT.EOD1.
*
*11/01/08 - CI_10053265
*            New liable customer is updated in COLLATERAL.RIGHT.
*
* 30/03/09 - EN_10004029
*            SAR-2008-05-08-0002
*            Removal of COLLATERAL & COLLATERAL.RIGHT concat files
*            and move to update in ECB as fields. As of now SC,BL,LI and CQ
*            are not moved. They still update their own concat files. Common
*            rotuine CO.COLLATERAL.UPDATE.ECB to update ECB/concat files
*
* 02/05/08 - EN_10004141
*            SAR-2009-04-15-0003
*            LI.COLLATERAL.MOVE job falls in loop or fatals out in COB.
*            This routine is called both during online and in COB.
*
* 26/11/09 - CI_10067879
*            Reassign R.NEW variable to COLLAT.RIGHT.NEW to populate
*            alloc work id properly.
*
* 28/01/10 - 11559 - 12999
*            Changes done to update the COLLATERAL.RIGHT record,
*            While removing the Self Liability of a CUSTOMER.
* --------------------------------------------------------------------
* MULTI-THREADING
* ===============
* During EOD, this main routine will be processed in many threads
* simultaneously. From the LIST file, each ID is passed to this
* routine for processing. This routine is invoked
* from another routine BATCH.JOB.CONTROL which controls the
* multi-threading process.
* Note: When a routine is multi-threaded, the main routine will
* not contain any initialsation, open files. These operations will
* be done in '.SELECT' and '.LOAD' routines respectively.
*
*------------------------------------------------------------------------
*
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.COLLATERAL.RIGHT
    $INSERT I_F.LIMIT.CHANGE
    $INSERT I_F.LIMIT.REFERENCE
    $INSERT I_F.CUSTOMER
    $INSERT I_F.COMPANY
    $INSERT I_LI.COLLATERAL.MOVE.COMMON
    $INSERT I_F.LIMIT
*
    IF LIMIT.CHANGE THEN
* GLOBUS_EN_10000054 -- S
* R.NEW, R.OLD, ID.NEW  & ID.OLD have been changed to local variables
* R.NEW = COLLAT.RIGHT.NEW ; R.OLD = COLLAT.RIGHT.OLD
* ID.NEW = NEW.COLLAT.RIGHT  ; ID.OLD = OLD.COLLAT.RIGHT
        DIM COLLAT.RIGHT.NEW(COLL.RIGHT.AUDIT.DATE.TIME)
        MAT COLLAT.RIGHT.NEW = ''
        DIM COLLAT.RIGHT.OLD(COLL.RIGHT.AUDIT.DATE.TIME)
        MAT COLLAT.RIGHT.OLD = ''
        NEW.COLLAT.RIGHT = '' ; OLD.COLLAT.RIGHT = ''
* GLOBUS_EN_10000054 -- E
        NO.LIMIT.CHANGES = COUNT(LIMIT.CHANGE.REC<LI.CH.CUSTOMER.NO>,VM)+1
        WRITE.REC = 0 ; YREC = ''
        YP.WARNING = ''
*
        CALL F.MATREAD('F.COLLATERAL.RIGHT', RIGHT.ID, MAT COLLAT.RIGHT.NEW ,
        COLL.RIGHT.AUDIT.DATE.TIME, F.COLLATERAL.RIGHT, '')
        NEW.COLLAT.RIGHT = RIGHT.ID
        MAT COLLAT.RIGHT.OLD = MAT COLLAT.RIGHT.NEW
        OLD.COLLAT.RIGHT = NEW.COLLAT.RIGHT
*
* CI_10009843 - If LIMIT.REFERENCE is not defined, then check the
* LIMIT.IDS in COLLATERAL.RIGHT file.
        IF COLLAT.RIGHT.NEW(COLL.RIGHT.LIMIT.REFERENCE) THEN          ;* CI_10009843s/e
            NO.RIGHTS = COUNT(COLLAT.RIGHT.NEW(COLL.RIGHT.LIMIT.REFERENCE),VM)+1
        END ELSE    ;* CI_10009843s
            NO.RIGHTS = COUNT(COLLAT.RIGHT.NEW(COLL.RIGHT.LIMIT.ID),VM)+1
        END         ;* CI_10009843e
*
        FOR I2 = 1 TO NO.RIGHTS
            FOR I3 = 1 TO NO.LIMIT.CHANGES
* LINE DELETED * CI_101764 S
                LIM.CHANGE.CUS = LIMIT.CHANGE.REC<LI.CH.CUSTOMER.NO,I3>
                LIM.CNT = DCOUNT(LIMIT.CHANGE.REC,FM)
                YOLD.LIAB = LIMIT.CHANGE.REC<LIM.CNT,I3>    ;* CI_101764 E
                YNEW.LIAB = LIMIT.CHANGE.REC<LI.CH.LIABILITY.NO, I3>
* LINES DELETED ; * CI_101764 S/E
                IF YNEW.LIAB NE YOLD.LIAB THEN

                    IF YNEW.LIAB EQ '' THEN       ;* CI_101764 S
                        YNEW.LIAB = FIELD(RIGHT.ID,'.',1)
                    END       ;* CI_101764 E
                    IF COLLAT.RIGHT.NEW(COLL.RIGHT.LIMIT.REFERENCE) THEN
* LINE DELETED   ; * CI_101764 S
* Check whether the Limit reference belong to the Limit change customer.
                        LIM.CUS = FIELD(COLLAT.RIGHT.NEW(COLL.RIGHT.LIMIT.REFERENCE)<1,I2>,'.',4)
                        IF NOT(LIM.CUS) THEN
                            LIM.CUS = FIELD(COLLAT.RIGHT.NEW(COLL.RIGHT.LIMIT.REFERENCE)<1,I2>,'.',1)
                        END
                        IF LIM.CUS EQ LIM.CHANGE.CUS AND ( LIM.CHANGE.CUS NE LIMIT.CHANGE.REC<LI.CH.LIABILITY.NO, I3> OR LIM.CUS NE YOLD.LIAB ) THEN  ;* CI_101764 E
                            COLLAT.RIGHT.OLD(COLL.RIGHT.LIMIT.REFERENCE)<1,I2> = COLLAT.RIGHT.NEW(COLL.RIGHT.LIMIT.REFERENCE)<1,I2>
                            IF LIMIT.CHANGE.REC<LI.CH.LIABILITY.NO, I3> THEN    ;* CI_101764 S
                                IF YOLD.LIAB THEN
                                    NEW.LIMIT.KEY = YNEW.LIAB:'.':FIELD(COLLAT.RIGHT.NEW(COLL.RIGHT.LIMIT.REFERENCE)<1,I2>,'.',2,3)         ;* Changing Liability
                                END ELSE
                                    NEW.LIMIT.KEY = YNEW.LIAB:'.':FIELD(COLLAT.RIGHT.NEW(COLL.RIGHT.LIMIT.REFERENCE)<1,I2>,'.',2,2):'.':FIELD(COLLAT.RIGHT.NEW(COLL.RIGHT.LIMIT.REFERENCE)<1,I2>,'.',1) ;* Adding Liability
                                END
                            END ELSE
                                NEW.LIMIT.KEY = YNEW.LIAB:'.':FIELD(COLLAT.RIGHT.NEW(COLL.RIGHT.LIMIT.REFERENCE)<1,I2>,'.',2,2)   ;* removing Liability
                            END         ;* CI_101764 E
                            YREC<1> = YOLD.LIAB
* GB9700097 - The following field was not referenced correctly
                            YREC<2> = FIELD(COLLAT.RIGHT.OLD(COLL.RIGHT.LIMIT.REFERENCE)<1,I2>,'.',1)
                            YREC<3> = NEW.LIMIT.KEY
                            YREC<5> = RIGHT.ID
                            ER = ''     ;* CI_101764 S
* Update the collateral Only when the Limit attached is available if not clear the Limit details from the collateral.
*                        READ LIM.REC FROM F.LIMIT, NEW.LIMIT.KEY ELSE ER = 'ERROR' ; *  EN_10001726 S
                            CALL F.READ(YF.LIMIT,NEW.LIMIT.KEY,LIM.REC,F.LIMIT,ER)        ;* EN_10001726 E
                            IF NOT(ER) AND LIM.REC<LI.FIXED.VARIABLE> THEN       ;* CI_101764 E

                                COLLAT.RIGHT.NEW(COLL.RIGHT.LIMIT.REFERENCE)<1,I2> = NEW.LIMIT.KEY
                                COLLAT.RIGHT.NEW(COLL.RIGHT.LIMIT.ID)<1,I2> = NEW.LIMIT.KEY         ;* CI_101764 S
                                COLLAT.RIGHT.NEW(COLL.RIGHT.LIMIT.REF.CUST)<1,I2> = YNEW.LIAB
                            END ELSE
*Clear the Entire multivalue for the limit reference
                                FOR XX = COLL.RIGHT.COMPANY TO COLL.RIGHT.PERCENT.ALLOC
                                    COLLAT.RIGHT.NEW(XX)<1,I2> = ''
                                NEXT XX
                                COLLAT.RIGHT.NEW(COLL.RIGHT.LIMIT.ID)<1,I2> = ''
                            END         ;* CI_101764 E
                            GOSUB PRINT.REPORT
                            WRITE.REC = 1
                        END
                    END ELSE
*
* You can have Limit.ids without Limit.references
*
* LINE DELETED  ; * CI_101764 S
* Check whether the Limit id belong to the Limit change customer.
                        LIM.CUS = FIELD(COLLAT.RIGHT.NEW(COLL.RIGHT.LIMIT.ID)<1,I2>,'.',4)
                        IF NOT(LIM.CUS) THEN
                            LIM.CUS = FIELD(COLLAT.RIGHT.NEW(COLL.RIGHT.LIMIT.ID)<1,I2>,'.',1)
                        END
                        IF LIM.CUS EQ LIM.CHANGE.CUS AND ( LIM.CHANGE.CUS NE LIMIT.CHANGE.REC<LI.CH.LIABILITY.NO, I3> OR LIM.CUS NE YOLD.LIAB ) THEN  ;* CI_101764 E
                            COLLAT.RIGHT.OLD(COLL.RIGHT.LIMIT.ID)<1,I2> = COLLAT.RIGHT.NEW(COLL.RIGHT.LIMIT.ID)<1,I2>
                            IF LIMIT.CHANGE.REC<LI.CH.LIABILITY.NO, I3> THEN    ;* CI_101764 S
                                IF YOLD.LIAB THEN
                                    NEW.LIMIT.KEY = YNEW.LIAB:'.':FIELD(COLLAT.RIGHT.NEW(COLL.RIGHT.LIMIT.ID)<1,I2>,'.',2,3)      ;* Changing Liability
                                END ELSE
                                    NEW.LIMIT.KEY = YNEW.LIAB:'.':FIELD(COLLAT.RIGHT.NEW(COLL.RIGHT.LIMIT.ID)<1,I2>,'.',2,2):'.':FIELD(COLLAT.RIGHT.NEW (COLL.RIGHT.LIMIT.ID)<1,I2>,'.',1)    ;* Adding Liability
                                END
                            END ELSE
                                NEW.LIMIT.KEY = YNEW.LIAB:'.':FIELD(COLLAT.RIGHT.NEW(COLL.RIGHT.LIMIT.ID)<1,I2>,'.',2,2)          ;* removing Liability
                            END         ;* CI_101764 E
                            YREC<1> = YOLD.LIAB
                            YREC<2> = FIELD(COLLAT.RIGHT.OLD(COLL.RIGHT.LIMIT.ID)<1,I2>,'.',1)
                            YREC<3> = NEW.LIMIT.KEY
                            YREC<5> = RIGHT.ID
                            ER = ''     ;* CI_101764 S
* Update the collateral Only when the Limit attached is available if not clear the Limit details from the collateral.
*                        READ LIM.REC FROM F.LIMIT, NEW.LIMIT.KEY ELSE ER = 'ERROR' ; * EN_10001726 S
                            CALL F.READ(YF.LIMIT,NEW.LIMIT.KEY,LIM.REC,F.LIMIT,ER)        ;*  EN_10001726 E
                            IF NOT(ER) AND LIM.REC<LI.FIXED.VARIABLE> THEN       ;* CI_101764 E

                                COLLAT.RIGHT.NEW(COLL.RIGHT.LIMIT.ID)<1,I2> = NEW.LIMIT.KEY
                            END ELSE    ;* CI_101764 S
                                COLLAT.RIGHT.NEW(COLL.RIGHT.LIMIT.ID)<1,I2> = ''
                            END         ;* CI_101764 E
                            GOSUB PRINT.REPORT
                            WRITE.REC = 1
                        END
                    END
                END
            NEXT I3
        NEXT I2
*CI_101764 ---- S - Delete any blank multi value set.
        LIMIT.REF.CNT = COUNT(COLLAT.RIGHT.NEW(COLL.RIGHT.COMPANY), VM) + 1
        CTR = LIMIT.REF.CNT
        LOOP
        WHILE CTR >= 1 DO
            LIM.REF = COLLAT.RIGHT.NEW(COLL.RIGHT.LIMIT.REFERENCE)<1, CTR>
            IF LIM.REF = '' THEN
                FOR XX = COLL.RIGHT.COMPANY TO COLL.RIGHT.PERCENT.ALLOC
                    DEL COLLAT.RIGHT.NEW(XX)<1, CTR>
                NEXT XX
            END
            CTR = CTR - 1
        REPEAT
        LIMIT.ID.CNT = COUNT(COLLAT.RIGHT.NEW(COLL.RIGHT.LIMIT.ID), VM) + 1
        CTR = LIMIT.ID.CNT
        LOOP
        WHILE CTR >= 1 DO
            LIM.ID = COLLAT.RIGHT.NEW(COLL.RIGHT.LIMIT.ID)<1, CTR>
            IF LIM.ID = '' THEN
                DEL COLLAT.RIGHT.NEW(COLL.RIGHT.LIMIT.ID)<1, CTR>
            END
            CTR = CTR - 1
        REPEAT
*CI_101764 ---- E
        IF WRITE.REC THEN
            GOSUB UPDATE.COLLATERAL.RIGHT
            WRITE.REC = 0
        END

    END


    RETURN          ;* PGM ENDS
******************************************************************
UPDATE.COLLATERAL.RIGHT:

*
*
* Update the History record because we are going to update
* Collateral right either if there is a error
*
    DIM SAVE.R.NEW(500)
    DIM SAVE.R.OLD(500)
    GOSUB UPDATE.HISTORY.RIGHT
* If limit.id ne '' then CHANGE
*
    MAT SAVE.R.NEW = MAT R.NEW          ;* as these are common variables save them and restore later
    MAT SAVE.R.OLD = MAT R.OLD
    MAT R.NEW = MAT COLLAT.RIGHT.NEW    ;* assign these since they will be used in COLLATERAL.LIMITS
    MAT R.OLD = MAT COLLAT.RIGHT.OLD
    INSERT.COLL.CODE = "" ; LIMIT.REF = ""

    LIMIT.REF = COLLAT.RIGHT.NEW(COLL.RIGHT.LIMIT.REFERENCE)
    IF LIMIT.REF EQ '' THEN
        LIMIT.REF = COLLAT.RIGHT.NEW(COLL.RIGHT.LIMIT.ID)
    END

    INSERT.COLL.CODE = COLLAT.RIGHT.NEW(COLL.RIGHT.COLLATERAL.CODE)
    IF LIMIT.REF EQ '' THEN
        INSERT.COLL.CODE = ''
    END
    
    IF COLLAT.RIGHT.OLD(COLL.RIGHT.LIMIT.ID) NE "" THEN
        LIMIT.IDS = COLLAT.RIGHT.OLD(COLL.RIGHT.LIMIT.ID) ; ERROR.CODE = ''
        CALL COLLATERAL.LIMITS(NEW.COLLAT.RIGHT, INSERT.COLL.CODE,
        COLLAT.RIGHT.OLD(COLL.RIGHT.COLLATERAL.CODE), LIMIT.REF,
        LIMIT.IDS, '', ERROR.CODE)
    END ELSE
* If limit.id eq '' then INSERT mode
*
        LIMIT.IDS = '' ; ERROR.CODE = '' ; COLLAT.RIGHT.NEW(COLL.RIGHT.LIMIT.ID) = ''
        CALL COLLATERAL.LIMITS(NEW.COLLAT.RIGHT,COLLAT.RIGHT.NEW(COLL.RIGHT.COLLATERAL.CODE),'',
        COLLAT.RIGHT.NEW(COLL.RIGHT.LIMIT.REFERENCE),LIMIT.IDS, '', ERROR.CODE)
    END

    MAT COLLAT.RIGHT.NEW = MAT R.NEW
    ERROR.CODE = ''

    CHECK.LIMIT.IDS = LIMIT.IDS
    LOOP
        REMOVE NEXT.LIMIT.ID FROM CHECK.LIMIT.IDS SETTING LIM.POS
    WHILE NEXT.LIMIT.ID AND NOT(ERROR.CODE)
        CALL F.READ(YF.LIMIT,NEXT.LIMIT.ID,LIMIT.REC,F.LIMIT,ERROR.CODE)
    REPEAT

    IF ERROR.CODE EQ '' THEN
        COLLAT.RIGHT.NEW(COLL.RIGHT.LIMIT.ID) = LIMIT.IDS
        LIMIT.ID = COLLAT.RIGHT.NEW(COLL.RIGHT.LIMIT.ID)

        IF LIMIT.IDS THEN
*
* You have to write the record away because the called program
* reads the Collateral.right record again . Without this you will
* get the old record ........
*
            CALL F.MATWRITE('F.COLLATERAL.RIGHT', RIGHT.ID, MAT COLLAT.RIGHT.NEW, COLL.RIGHT.AUDIT.DATE.TIME )
            CALL LI.CO.UPDATE(LIMIT.IDS, '', '', ERROR.CODE)
        END
    END ELSE
        COLLAT.RIGHT.NEW(COLL.RIGHT.LIMIT.ID) = ''          ;* CAN'T UPDATE THIS RECORD
    END
    CALL F.MATWRITE('F.COLLATERAL.RIGHT', RIGHT.ID, MAT COLLAT.RIGHT.NEW, COLL.RIGHT.AUDIT.DATE.TIME )
    IF ERROR.CODE THEN
*
* ERROR.CODE will be still if there has been a problem updating the
* limits file so we need to report a warning message.
*
*         COLLAT.RIGHT.NEW(COLL.RIGHT.LIMIT.REFERENCE) = ''
*         COLLAT.RIGHT.NEW(COLL.RIGHT.COMPANY) = ''
        YP.WARNING = 'UNABLE TO UPDATE ':RIGHT.ID

    END
    MATBUILD REC.NEW FROM COLLAT.RIGHT.NEW
    MATBUILD REC.OLD FROM COLLAT.RIGHT.OLD
    CALL CO.COLLATERAL.UPDATE.ECB(NEW.COLLAT.RIGHT, REC.OLD, REC.NEW, 'UPD')

    ERROR.CODE = ''
    MAT R.NEW = MAT SAVE.R.NEW          ;* restore the values of R.NEW & R.OLD
    MAT R.OLD = MAT SAVE.R.OLD
    RETURN
******************************************************************
UPDATE.HISTORY.RIGHT:

*      MATWRITE COLLAT.RIGHT.OLD TO F.COLLATERAL.RIGHT$HIS, RIGHT.ID:';':COLLAT.RIGHT.OLD(COLL.RIGHT.CURR.NO) ; * EN_10001726 S
    CALL F.MATWRITE(YF.COLLATERAL.RIGHT$HIS,RIGHT.ID:';':COLLAT.RIGHT.OLD(COLL.RIGHT.CURR.NO),MAT COLLAT.RIGHT.OLD,COLL.RIGHT.AUDIT.DATE.TIME)        ;* EN_10001726 E
    COLLAT.RIGHT.NEW(COLL.RIGHT.CURR.NO) = COLLAT.RIGHT.NEW(COLL.RIGHT.CURR.NO) + 1
    X = OCONV(DATE(),"D-") ; Y = TIMEDATE()
    COLLAT.RIGHT.NEW(COLL.RIGHT.DATE.TIME) = X[9,2]:X[1,2]:X[4,2]:Y[1,2]:Y[4,2]
    COLLAT.RIGHT.NEW(COLL.RIGHT.INPUTTER) = LIMIT.CHANGE<LI.CH.INPUTTER>
    COLLAT.RIGHT.NEW(COLL.RIGHT.AUTHORISER) = LIMIT.CHANGE<LI.CH.AUTHORISER>

    RETURN
************************************************************************
*
PRINT.REPORT:

*

* EN_10001726 S
* Write into LIMIT.REP.KEYS so that this can be read
* in LI.COLLATERAL.MOVE.REPORT batch job for the report
* COLLATERAL.AMENDMENT.And removed the code which was done
* to generate the report.

    LI.REP.DATA = YREC<1>:FM:YREC<2>:FM:YREC<3>:FM:YREC<5>:FM:YP.WARNING
    SYST.TIME = OCONV(TIME(),"MTS")
    LI.REP.KEY = YREC<1>:"*":YREC<2>:"*":YREC<3>:"*":YREC<5>:"*":SYST.TIME:"*":"COLLATERAL"
*      WRITE LI.REP.DATA TO F.LIMIT.REP.KEYS, LI.REP.KEY ; * EN_10001726 S
    CALL F.WRITE(YF.LIMIT.REP.KEYS,LI.REP.KEY,LI.REP.DATA)  ;* EN_10001726 E


* EN_10001726 E

    RETURN
******************************************************************
*
    RETURN
*********************************************************************

***********************************************************************
END
