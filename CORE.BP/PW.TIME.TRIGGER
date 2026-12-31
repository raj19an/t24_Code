*-----------------------------------------------------------------------------
* <Rating>923</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE PW.TIME.TRIGGER(PW.PROCESS.ID)

    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_PW.COMMON
    $INSERT I_F.PW.PROCESS
    $INSERT I_F.PW.PROCESS.DEFINITION
    $INSERT I_PW.TIME.TRIGGER.COMMON

**
* This is the record routine of the job PW.TIME.TRIGGER.
* Desc:
* -----
* 1. This routine reads the PW.PROCESS rec with the incoming argument as the ID.
* 2. Gets the PROCESS.DEF id.
* 3. Gets the list of activities in the Process.Def record.
* 4. For every time based activity which is not completed yet:
*    4.1 If PW.ACTIVITY.TXN rec exists for that activity then sets PW$ACTIVITY.TXN.ID and
*        calls PW.MAP.ACTIVITY.
*    4.2 If PW.ACTIVITY.TXN rec does not exists then sets PW$ACTIVITY.TXN.ID = 'NEW' and calls
*    PW.UPDATE.ACTIVITY.
*
*-----------------------------------------------------------------------------
* Arguments:
* ---------
* PW.PROCESS.ID = Incoming :- Id of PW.PROCESS
*
*-----------------------------------------------------------------------------
* Modifications:
* -------------
*
* 30/12/05 - EN_10002742
*            Creation
*            Ref: SAR-2005-09-27-0007
*
* 01/02/06 - EN_10002782
*            PW.UPDATE.ACTIVITY changed to update the PW.PROCESS rec. Therefore
*            no need to write the process record here as well.
*            Ref: SAR-2005-09-27-0002
*
* 21/04/06 - EN_10002910 - PW Strategic Developments - Data mapping
*            Changing all PW Common file variables from FV. to F.
*            Ref:SAR-2005-09-27-0003
*
* 16/05/06 - BG_100011245
*            Bug fixes and changes to the SAR - PW.TIME.TRIGGER(SAR-2005-09-27-0007)
*
* 25/09/06 - EN_10003079 ( SAR-2006-09-19-0003)
*            Initialisation of common variables PW$PARENT.PROCESS &
*            PW$ORIGINATE.PROCESS before calling PW.UPDATE.ACTIVITY.
*
*----------------------------------------------------------------------------------------------
    GOSUB INIT      ;* all initialisation
    GOSUB PROCESS   ;* real processing

    RETURN
*-----------------------------------------------------------------------------
INIT:
*---
*
*
    ID.NEW = '' ; MAT R.NEW = ''        ;* both these are used in PW.UPDATE.ACTIVITY
    ER = '' ;  RETRY = '' ; R.PW.PROCESS = ''     ;* initialisation
*
    RETURN
*-------------------------------------------------------------------------------
PROCESS:
*------

    CALL F.READU(FN.PW.PROCESS,PW.PROCESS.ID,R.PW.PROCESS,F.PW.PROCESS,ER,RETRY)

    IF NOT(ER) THEN ;* odd, but to be safe

        DEF.ID = R.PW.PROCESS<PW.PROC.PROCESS.DEFINITION>   ;* process.def id

        LOCATE DEF.ID IN C$PW.PROC.DEF.ID<1> SETTING POS THEN         ;* caching the process def record, if found
            R.PW.PROCESS.DEF = C$R.PW.PROCESS.DEF(POS)      ;* getting the detals from cache
            NO.OF.ACT = C$PW.NO.OF.ACT<POS>       ;* getting the detals from cache
        END ELSE    ;* not found in cache
            R.PW.PROCESS.DEF = '' ; ER = ''       ;* initialise
            CALL F.READ(FN.PW.PROCESS.DEF,DEF.ID,R.PW.PROCESS.DEF,F.PW.PROCESS.DEF,ER)    ;* read the process def record
            NO.OF.ACT = DCOUNT(R.PW.PROCESS.DEF<PW.DEF.ACTIVITY>,VM)  ;* no of activities
            C$PW.NO.OF.ACT<POS> = NO.OF.ACT       ;* loading the cache
            C$R.PW.PROCESS.DEF(POS) = R.PW.PROCESS.DEF
            C$PW.PROC.DEF.ID<POS> = DEF.ID
        END
        
        FOR ACT = 1 TO NO.OF.ACT        ;* for every activity

            ID.NEW = '' ; MAT R.NEW = ''          ;* both these are used in PW.UPDATE.ACTIVITY
            PW.ACTIVITY.TXN = ''        ;* initialise
            PW$PARENT.PROCESS = ''; PW$ORIGINATE.PROCESS = ''
            CALL F.READU(FN.PW.PROCESS,PW.PROCESS.ID,R.PW.PROCESS,F.PW.PROCESS,ER,RETRY) ; * read the latest copy of it for every activity

            IF R.PW.PROCESS.DEF<PW.DEF.TIME.TRIGGER,ACT>[1,1] EQ 'Y' THEN       ;* if it is time based

                PW.ACTIVITY = R.PW.PROCESS.DEF<PW.DEF.ACTIVITY,ACT>   ;* get activity name
                UNIQUE.NAME = R.PW.PROCESS.DEF<PW.DEF.UNIQUE.NAME,ACT>          ;* get its unique.name

                NO.MORE = @FALSE        ;* flag for locate
                NEXT.ACT = 1  ;* locate index
                LOOP
                WHILE NO.MORE = @FALSE  ;* until said to stop looping
                    LOCATE PW.ACTIVITY IN R.PW.PROCESS<PW.PROC.ACTIVITY,NEXT.ACT> SETTING POS THEN  ;* check whether the activity exists
                        IF UNIQUE.NAME NE '' THEN ;* if unique.name is defined
                            IF UNIQUE.NAME EQ R.PW.PROCESS<PW.PROC.UNIQUE.NAME,POS> THEN  ;* and both of them matches
                                IF R.PW.PROCESS<PW.PROC.COMPLETED,POS> NE 'Y' THEN        ;* if the activity is not completed yet
                                    NO.MORE = @TRUE         ;* ask the loop to stop
                                    PW.ACTIVITY.TXN = R.PW.PROCESS<PW.PROC.ACTIVITY.TXN,POS>        ;* get the txn id
                                    CALL.PW.ENGINE = 1      ;* can start the engine
                                END ELSE
                                    NO.MORE = @TRUE         ;* ask the loop to stop
                                    CALL.PW.ENGINE = 0      ;* no need to start the engine
                                END
                            END ELSE    ;* If Unique.name does not match, try to locate the matching one
                                NEXT.ACT = POS + 1
                            END
                        END ELSE
                            IF R.PW.PROCESS<PW.PROC.COMPLETED,POS> NE 'Y' THEN  ;* if the activity is not completed yet
                                NO.MORE = @TRUE   ;* ask the loop to stop
                                PW.ACTIVITY.TXN = R.PW.PROCESS<PW.PROC.ACTIVITY.TXN,POS>  ;* get the txn id
                                CALL.PW.ENGINE = 1          ;* flag to start the engine
                            END ELSE
                                NO.MORE = @TRUE   ;* ask the loop to stop
                                CALL.PW.ENGINE = 0          ;* no need to call the engine
                            END
                        END
                    END ELSE
                        NO.MORE = @TRUE ;* ask the loop to stop
                        CALL.PW.ENGINE = 1        ;* flag to start the engine
                    END
                REPEAT
                IF CALL.PW.ENGINE THEN
                    PW$ACTIVITY.TXN.ID = PW.ACTIVITY.TXN    ;* set the pw common variable
                    IF PW$ACTIVITY.TXN.ID EQ '' THEN        ;* if the txn record already created for that activity
                        PW$ACTIVITY.TXN.ID = 'NEW'          ;* say that txn record does not exists and hv to be created new
                        MATPARSE R.NEW FROM R.PW.PROCESS    ;* might be used in PW.UPDATE.ACTIVITY
                        ID.NEW = PW.PROCESS.ID
                    END
                    CALL PW.UPDATE.ACTIVITY       ;* run the engine
                END
            END
        NEXT ACT
    END ELSE        ;* very odd
        CALL F.RELEASE(FN.PW.PROCESS,ID.NEW,F.PW.PROCESS)   ;* no write, so release it
    END

    PW$ACTIVITY.TXN.ID = ''   ;* finished processing so reset it

    RETURN
*---------------------------------------------------------------------------------
END
