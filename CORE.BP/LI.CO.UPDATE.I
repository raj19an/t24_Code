* Version 7 25/05/01  GLOBUS Release No. 200508 30/06/05
*-----------------------------------------------------------------------------
* <Rating>714</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE LI.CO.UPDATE.I(LIMIT.COLLATERAL.IDS,COL.RGT.IDS,COL.RGT.CCYS,COL.RGT.CODES,COL.RGT.VALS,LIMIT.IDS,LIM.CCYS,LIM.PRIOR1,MODE,LIMIT.PRIOR2,LIM.PRIOR3,LIM.SORT.RGTS,LIM.MAX.SECS,LIM.COL.CODES,ER,MAT R.LIMIT.COL.WORK,COLR.WORK.ID)
*
*     LIMIT/COLLATERAL UPDATE (PART I)
*     ================================
*
*     First phase in limit/collateral update. Gets collateral/limit group
*     for update purposes, returning (sorted) details of collateral and
*     locking limit records.
*
*    LIMIT.COLLATERAL.IDS  = (I) limit or collateral right id (start
*                                point for group)
*    COL.RGT.IDS           = (O) Collateral Right ids by fm
*    COL.RGT.CCYS          = (O) by fm
*    COL.RGT.CODES         = (O) Collateral Rgt codes by fm
*    COL.RGT.VALS          = (O) by fm
*    LIMIT.IDS             = (O) by fm
*    LIM.CCYS              = (O) by fm
*    MODE                  = (I) call mode = '' = update
*                                other = val/override
*    LIM.SORT.RGTS         = (O) Sorted Collateral Rights from Work file by fm
*    LIM.MAX.SECS          = (O) Max secured amt by fm
*    LIM.COL.CODES         = (O) Limit Collateral codes by fm
*
* 02/05/03 - CI_10008735
*            New mode 'OU' for Online update.
*
* 10/06/04 - EN_10002230
*            This Prioritasation of Collateral bring about
*            that collateral allocations would now be triggered from the limit rather
*            than from the collateral right which was the earlier method of working.
*
* 28/07/04 - BG_100006986
*            Changes done for updating the SECURED.AMT while changing/removing
*            the LIMIT ids in Collateral Right
*
* 05/11/04 - BG_100007579
*            The Error variable has been assigned properly to avoid the
*            locking problem when there is no COLLATERAL.PARAMETER record.
*
* 18/05/07 - CI_10049182
*            COB is halting on the job FIN.LIMITS.EOD_COLLATERAL.LIMIT.EOD
*            when it is run in multithread.If the same is run in single
*            thread, no problems occur.
*
* 12/08/09 - CI_10065321
*            Code changed to Lock LIMITs and COLLATERALs only when running during COB
*
* 23/08/09 - CI_10066276
*            Equality checks for collateral right ids fails as IDs are numeric.
*            Length of IDS need to be checked as a part of equality check.
*
* 16/11/09 - BG_100025819
*            Null id is used to read LIMIT.COL.ALLOC.WORK
*----------------------------------------------------------------------------

    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.COLLATERAL
    $INSERT I_F.COLLATERAL.RIGHT
    $INSERT I_F.COLLATERAL.PARAMETER
    $INSERT I_F.COMPANY
    $INSERT I_F.LIMIT
    $INSERT I_F.LIMIT.COL.ALLOC.WORK
    $INSERT I_F.DATES
*
    F.COLLATERAL.RIGHT='' ; CALL OPF('F.COLLATERAL.RIGHT',F.COLLATERAL.RIGHT)
    F.RIGHT.COLLATERAL='' ; CALL OPF('F.RIGHT.COLLATERAL',F.RIGHT.COLLATERAL)
    F.COLLATERAL='' ; CALL OPF('F.COLLATERAL',F.COLLATERAL)
    F.LIMIT='' ; CALL OPF('F.LIMIT',F.LIMIT)
    FN.LIMIT.COL.ALLOC.WORK = 'F.LIMIT.COL.ALLOC.WORK'
    F.LIMIT.COL.ALLOC.WORK = ''
    CALL OPF(FN.LIMIT.COL.ALLOC.WORK,F.LIMIT.COL.ALLOC.WORK)
    FN.COLLATERAL.PARAMETER = 'F.COLLATERAL.PARAMETER'
    F.COLLATERAL.PARAMETER = ''
    CALL OPF('F.COLLATERAL.PARAMETER',F.COLLATERAL.PARAMETER)
    COLLATERAL.PARAMETER = ''
    COLLATERAL.RIGHT=''
    RIGHT.COLLATERAL=''
    COLLATERAL=''
    LIMIT='' ; LIMIT.ID.POS = ''
    ER='' ; ALLOC.ERR = '' ; Y.ERR = ''
    COL.RGT.IDS = '' ; COL.RGT.CCYS = '' ; COL.RGT.CODES = '' ; COL.RGT.VALS = ''
    LIM.PRIOR1 = '' ; LIMIT.PRIOR2 = '' ; LIM.PRIOR3 = ''
    LI.PRI1 = '' ; LI.PRI2 = '' ; LI.PRI3 = ''
    LIM.SORT.RGTS = '' ; LIMIT.IDS = '' ; LIM.CCYS = '' ; LIM.COL.CODES = '' ; LIM.MAX.SECS = ''
    Y.COLLATERAL.PARAM.ID = R.COMPANY(EB.COM.CUSTOMER.COMPANY)
    CALL EB.READ.PARAMETER('F.COLLATERAL.PARAMETER','N','',COLLATERAL.PARAMETER,Y.COLLATERAL.PARAM.ID,F.COLLATERAL.PARAMETER,Y.ERR)
*
*=====MAIN CONTROL========================================================
*
    LOOP
        GOSUB LIMIT.COLLATERAL.IDS
        IF R.DATES(EB.DAT.CO.BATCH.STATUS) EQ 'B' THEN
*--- Lock Limits & collateral in the group to avoid dead lock.
            PROCESS = 'LOCK'   ;  GOSUB LOCK.RELEASE.IDS
        END
        COLLATERAL.CODES='' ; COLLATERAL.RIGHT.IDS='' ; COLLATERAL.CURRENCIES=''
        COL.RGT.VALS = ''
        LIM.IDS=''
        LOOP
        UNTIL COLLATERAL.RIGHT.ID.LIST='' AND LIMIT.ID.LIST='' DO
            GOSUB COLLATERAL.RIGHT.ID.LIST
            GOSUB LIMIT.ID.LIST
        REPEAT
    WHILE ER='RECORD LOCKED' DO
        CALL F.RELEASE('F.LIMIT','',F.LIMIT)
        ER=''
    REPEAT
    IF R.DATES(EB.DAT.CO.BATCH.STATUS) EQ 'B' THEN
*---- Release ids locked already.
        PROCESS = 'REL' ; GOSUB LOCK.RELEASE.IDS
    END
    RETURN
*
*-----COLLATERAL RIGHT ID LIST--------------------------------------------
*
COLLATERAL.RIGHT.ID.LIST:
    LOOP
    WHILE COLLATERAL.RIGHT.ID.LIST#'' DO
        COLLATERAL.RIGHT.ID=COLLATERAL.RIGHT.ID.LIST<1>
        GOSUB COLLATERAL.RIGHT.ID
        COLLATERAL.RIGHT.ID.LIST=DELETE(COLLATERAL.RIGHT.ID.LIST,1,0,0)
    REPEAT
    RETURN
*
*-----COLLATERAL RIGHT ID-------------------------------------------------
*
COLLATERAL.RIGHT.ID:
*
*Length of COLLATERAL.RIGHT id is included in equality check as id
*of COLLATERAL.RIGHT is numeric and check fails for COLLATERAL.RIGHTs with
*trailing zeros in ID(EG: 1.1 = 1.10)
*

    LOOP
        REMOVE OK FROM COLLATERAL.RIGHT.IDS SETTING REMOVE$
        IF (OK#COLLATERAL.RIGHT.ID) OR (LEN(OK) # LEN(COLLATERAL.RIGHT.ID)) THEN
            IF REMOVE$=0 THEN
                GOSUB COLLATERAL.RIGHT
            END
        END ELSE
            REMOVE$=0         ;* already processed
        END
    WHILE REMOVE$ DO
    REPEAT
    COLLATERAL.RIGHT.IDS=COLLATERAL.RIGHT.IDS
    RETURN
*
*-----COLLATERAL RIGHT----------------------------------------------------
*
COLLATERAL.RIGHT:
    CALL F.READ('F.COLLATERAL.RIGHT',COLLATERAL.RIGHT.ID,COLLATERAL.RIGHT,F.COLLATERAL.RIGHT,ER)
    IF ER='' THEN
        LIMIT.ID=COLLATERAL.RIGHT<COLL.RIGHT.LIMIT.ID>
        IF LIMIT.ID#'' THEN
            CURRENCIES='' ; VALUES='' ; GOSUB RIGHT.COLLATERAL
            GOSUB COLLATERAL.CODES
        END
    END ELSE
        ER='MISSING & RECORD -&':FM:'COLLATERAL.RIGHT':VM:COLLATERAL.RIGHT.ID ; GOTO V$ERROR
    END
    RETURN
*
*-----RIGHT COLLATERAL---------------------------------------------------
*
RIGHT.COLLATERAL:
    CALL F.READ('F.RIGHT.COLLATERAL',COLLATERAL.RIGHT.ID,RIGHT.COLLATERAL,F.RIGHT.COLLATERAL,ER)
    IF ER='' THEN
        LOOP
            REMOVE COLLATERAL.ID FROM RIGHT.COLLATERAL SETTING RIGHT.COLLATERAL.REMOVE
            GOSUB COLLATERAL
        WHILE RIGHT.COLLATERAL.REMOVE DO
        REPEAT
        IF CURRENCIES THEN
            COL.RGT.CCYS<-1>= CURRENCIES
        END ELSE
            COL.RGT.CCYS<-1>= ' '       ;* Here intialised with space
        END
        IF VALUES THEN
            COL.RGT.VALS<-1> = VALUES
        END ELSE
            COL.RGT.VALS<-1> = 0
        END
        CURRENCIES = ''
        VALUES = ''
    END ELSE
        VALUES = 0
* Here CURRENCIES should be intialised with space instead of null, to avoid the problem while reversing.
        CURRENCIES = ' '
        COL.RGT.CCYS<-1>= CURRENCIES
        COL.RGT.VALS<-1> = VALUES
        ER=''
    END
    RETURN
*
*-----COLLATERAL---------------------------------------------------------
*
COLLATERAL:
    CALL F.READ('F.COLLATERAL',COLLATERAL.ID,COLLATERAL,F.COLLATERAL,ER)
    IF ER='' THEN
        IF COLLATERAL<COLL.STATUS>='CUR' THEN
            VALUE=COLLATERAL<COLL.EXECUTION.VALUE>-COLLATERAL<COLL.THIRD.PARTY.VALUE>
            IF VALUE GT 0 THEN
                LOCATE COLLATERAL<COLL.CURRENCY> IN CURRENCIES<1> SETTING A$ THEN
                    VALUES<A$>=VALUES<A$>+VALUE
                END ELSE
                    CURRENCIES<1,-1>=COLLATERAL<COLL.CURRENCY>
                    VALUES<1,-1>=VALUE
                END
            END
        END
    END ELSE
        ER='MISSING & RECORD -&':FM:'COLLATERAL':VM:COLLATERAL.ID ; GOTO V$ERROR
    END
    RETURN
*
*-----COLLATERAL CODES---------------------------------------------------
*
COLLATERAL.CODES:
    LOCATE COLLATERAL.RIGHT<COLL.RIGHT.COLLATERAL.CODE> IN COLLATERAL.CODES<1> SETTING A$ THEN
        LOCATE COLLATERAL.RIGHT.ID IN COLLATERAL.RIGHT.IDS<A$,1> SETTING V$ ELSE
            NULL
        END
    END ELSE
        COLLATERAL.CODES=INSERT(COLLATERAL.CODES,A$,0,0,COLLATERAL.RIGHT<COLL.RIGHT.COLLATERAL.CODE>)
        V$=0
    END
    COL.RGT.CODES<-1> = COLLATERAL.RIGHT<COLL.RIGHT.COLLATERAL.CODE>
    CONVERT VM TO SM IN LIMIT.ID
    COLLATERAL.RIGHT.IDS=INSERT(COLLATERAL.RIGHT.IDS,A$,V$,0,COLLATERAL.RIGHT.ID)
    COL.RGT.IDS<-1> = COLLATERAL.RIGHT.ID
    CONVERT SM TO FM IN LIMIT.ID
    CONVERT FM TO SM IN VALUES
    LIMIT.ID.LIST<-1>=LIMIT.ID
    RETURN
*
*-----LIMIT ID LIST-------------------------------------------------------
*
LIMIT.ID.LIST:
    LOOP
    WHILE LIMIT.ID.LIST#'' AND ER='' DO
        LIMIT.ID=LIMIT.ID.LIST<1>
        GOSUB LIMIT.ID
        LIMIT.ID.LIST=DELETE(LIMIT.ID.LIST,1,0,0)
    REPEAT
    RETURN
*
*-----LIMIT ID------------------------------------------------------------
*
LIMIT.ID:
    LOCATE LIMIT.ID IN LIM.IDS<1> BY 'AL' SETTING A$ ELSE
        LIM.IDS=INSERT(LIM.IDS,A$,0,0,LIMIT.ID)
        GOSUB LIMIT
    END
    RETURN
*
*-----LIMIT---------------------------------------------------------------
*
LIMIT:
    RETRY = 'E'
    IF RUNNING.UNDER.BATCH THEN
        RETRY = ''
    END
    IF MODE AND MODE #'OU' THEN
        CALL F.READ('F.LIMIT',LIMIT.ID,LIMIT,F.LIMIT,ER)
    END ELSE        ;* CI_10008735 S/E
        CALL F.READU('F.LIMIT',LIMIT.ID,LIMIT,F.LIMIT,ER,RETRY)
    END
    BEGIN CASE
    CASE ER=''
* Here this para is used to get LIMIT ids, COLLATERAL.RIGHT ids from the Work file
* LIMIT.COL.ALLOC.WORK which are used for allocation, and passed to LI.CO.UPDATE.II.
        GOSUB GET.SORTED.COLR
        IF LIMIT<LI.COLLAT.RIGHT>#'' THEN
            LIMIT=LIMIT<LI.COLLAT.RIGHT>
            LOOP
                REMOVE LIMIT.COLLATERAL.ID FROM LIMIT SETTING LIMIT.REMOVE
                IF LIMIT.COLLATERAL.ID#'' THEN
                    LOCATE LIMIT.COLLATERAL.ID IN COLLATERAL.RIGHT.ID.LIST<1> SETTING A$ ELSE
                        COLLATERAL.RIGHT.ID.LIST<-1>=LIMIT.COLLATERAL.ID
                    END
                END
            WHILE LIMIT.REMOVE DO
            REPEAT
        END ELSE
            COLLATERAL.RIGHT.ID='' ; COLLATERAL.RIGHT='' ; CURRENCIES='' ; VALUES=''
            GOSUB COLLATERAL.CODES      ;* insert null values
        END
    CASE ER#'RECORD LOCKED'
        ER='MISSING & RECORD -&':FM:'LIMIT':VM:LIMIT.ID ; GOTO V$ERROR
    END CASE
    RETURN
*
*-----LIMIT COLLATERAL IDS------------------------------------------------
*
LIMIT.COLLATERAL.IDS:
    COLLATERAL.RIGHT.ID.LIST='' ; LIMIT.ID.LIST=''
    SORTED.RIGHTS = ''   ;  SORTED.LIMITS = ''
    PREV.ALLOC.WORK.ID = ''
    LOOP
        REMOVE LIMIT.COLLATERAL.ID FROM LIMIT.COLLATERAL.IDS SETTING REMOVE$
        BEGIN CASE

* GB9900750 - 24/05/99
* Amendment to allow for an id (customer) of 10N (previously = up to 6N)

        CASE LIMIT.COLLATERAL.ID MATCHES '1-10N"."1-2N'
            COLLATERAL.RIGHT.ID.LIST<-1>=LIMIT.COLLATERAL.ID
            FN.FILE = 'F.COLLATERAL.RIGHT'  ;  FV.FILE = F.COLLATERAL.RIGHT
            ALLOC.FLD = COLL.RIGHT.ALLOC.WORK.ID
            GOSUB SORT.IDS
        CASE LIMIT.COLLATERAL.ID MATCHES '1-10N"."7N"."2N...'
            LIMIT.ID.LIST<-1>=LIMIT.COLLATERAL.ID
            FN.FILE = 'F.LIMIT'  ;  FV.FILE = F.LIMIT
            ALLOC.FLD = LI.ALLOC.WORK.ID
            GOSUB SORT.IDS
        END CASE
    WHILE REMOVE$ DO
    REPEAT
    LIMIT.COLLATERAL.IDS=LIMIT.COLLATERAL.IDS

    RETURN

*********
SORT.IDS:
*********
    IF RUNNING.UNDER.BATCH THEN
        CALL F.READ(FN.FILE,LIMIT.COLLATERAL.ID,R.LIMIT.COLL,FV.FILE,"")
        ALLOC.WORK.ID = R.LIMIT.COLL<ALLOC.FLD>

        IF ALLOC.WORK.ID NE PREV.ALLOC.WORK.ID THEN
            CALL F.READ(FN.LIMIT.COL.ALLOC.WORK,ALLOC.WORK.ID,R.ALLOC.WORK,F.LIMIT.COL.ALLOC.WORK,"")
            LIMIT.LIST = R.ALLOC.WORK<LI.ALOC.LIMIT.ID>
            COLLATERAL.RIGHT.LIST = R.ALLOC.WORK<LI.ALOC.COLL.RIGHT.ID>

*--- Sort the Collateral rights.
            LOOP
                REMOVE COLLATERAL.RIGHT FROM COLLATERAL.RIGHT.LIST SETTING COLL
            WHILE COLLATERAL.RIGHT:COLL
                LOCATE COLLATERAL.RIGHT IN SORTED.RIGHTS<1> BY 'AR' SETTING CPOS ELSE
                    INS COLLATERAL.RIGHT BEFORE SORTED.RIGHTS<CPOS>
                END
            REPEAT

*--- Sort Limits
            LOOP
                REMOVE LIMIT FROM LIMIT.LIST SETTING LIM
            WHILE LIMIT:LIM
                LOCATE LIMIT IN SORTED.LIMITS<1> BY 'AR' SETTING LPOS ELSE
                    INS LIMIT BEFORE SORTED.LIMITS<LPOS>
                END
            REPEAT
        END
        PREV.ALLOC.WORK.ID = ALLOC.WORK.ID
    END
    RETURN

*****************
LOCK.RELEASE.IDS:
*****************

    LOOP
        REMOVE COLLATERAL.RIGHT FROM SORTED.RIGHTS SETTING COLL
    WHILE COLLATERAL.RIGHT:COLL
        IF PROCESS = 'LOCK' THEN
            CALL F.READU('F.COLLATERAL.RIGHT',COLLATERAL.RIGHT,R.COLLATERAL.RIGHT,F.COLLATERAL.RIGHT,ER,'')
        END ELSE
            CALL F.RELEASE('F.COLLATERAL.RIGHT',COLLATERAL.RIGHT,F.COLLATERAL.RIGHT)
        END
    REPEAT
    SORTED.RIGHTS = SORTED.RIGHTS

    LOOP
        REMOVE LIMIT FROM SORTED.LIMITS SETTING LIM
    WHILE LIMIT:LIM
        IF PROCESS = 'LOCK' THEN
            CALL F.READU('F.LIMIT',LIMIT,R.LIMIT,F.LIMIT,ER,'')
        END ELSE
            CALL F.RELEASE('F.LIMIT',LIMIT,F.LIMIT)
        END
    REPEAT
    SORTED.LIMITS = SORTED.LIMITS

    RETURN

***********
LIMIT.INFO:
***********
    DIM R.LIMIT(500)
    MAT R.LIMIT = ''
    MATPARSE R.LIMIT FROM LIMIT
    IF ER = '' THEN
        INS R.LIMIT(LI.LIMIT.CURRENCY) BEFORE LIM.CCYS<LIMIT.ID.POS,1>
        INS R.LIMIT(LI.COLLATERAL.CODE) BEFORE LIM.COL.CODES<LIMIT.ID.POS,1>
        INS R.LIMIT(LI.MAXIMUM.SECURED) BEFORE LIM.MAX.SECS<LIMIT.ID.POS,1>
        IF COLLATERAL.PARAMETER<COLL.PAR.COVER.UNSEC.1ST>[1,1] = 'Y' AND R.LIMIT(LI.MAXIMUM.UNSECURED) < LIM.MAX.SECS<LIMIT.ID.POS,1> THEN
            LIM.MAX.SECS<LIMIT.ID.POS,1> = LIM.MAX.SECS<LIMIT.ID.POS,1> - R.LIMIT(LI.MAXIMUM.UNSECURED)
        END

***********
*LIM.PRIOR1
***********
        GOSUB TOTAL.OS
        IF TOTAL.OS LT R.LIMIT(LI.MAXIMUM.TOTAL) THEN
            IF COLLATERAL.PARAMETER<COLL.PAR.COVER.UNSEC.1ST>[1,1] = 'Y' AND R.LIMIT(LI.MAXIMUM.UNSECURED) THEN
                IF R.LIMIT(LI.MAXIMUM.UNSECURED) < TOTAL.OS THEN
                    LI.PRI1 = TOTAL.OS - R.LIMIT(LI.MAXIMUM.UNSECURED)
                END ELSE
                    LI.PRI1 = TOTAL.OS
                END
            END ELSE
                LI.PRI1 = TOTAL.OS
            END
        END ELSE
            IF COLLATERAL.PARAMETER<COLL.PAR.COVER.UNSEC.1ST>[1,1] = 'Y' AND R.LIMIT(LI.MAXIMUM.UNSECURED) THEN
                LI.PRI1 = R.LIMIT(LI.MAXIMUM.TOTAL) - R.LIMIT(LI.MAXIMUM.UNSECURED)
            END ELSE
                LI.PRI1 = R.LIMIT(LI.MAXIMUM.TOTAL)
            END
        END
        INS LI.PRI1 BEFORE LIM.PRIOR1<LIMIT.ID.POS,1>
*************
*LIMIT.PRIOR2
*************
        IF COLLATERAL.PARAMETER<COLL.PAR.COVER.UNSEC.1ST>[1,1] = 'Y' AND R.LIMIT(LI.MAXIMUM.UNSECURED) THEN
            IF R.LIMIT(LI.MAXIMUM.UNSECURED) < TOTAL.OS THEN
                LI.PRI2 = TOTAL.OS - R.LIMIT(LI.MAXIMUM.UNSECURED)
            END ELSE
                LI.PRI2 = TOTAL.OS
            END
        END ELSE
            LI.PRI2 = TOTAL.OS
        END
        INS LI.PRI2 BEFORE LIMIT.PRIOR2<LIMIT.ID.POS,1>
***********
*LIM.PRIOR3
***********
        LI.PRI3 = R.LIMIT(LI.MAXIMUM.TOTAL)
        INS LI.PRI3 BEFORE LIM.PRIOR3<LIMIT.ID.POS,1>
        IF COLLATERAL.PARAMETER<COLL.PAR.COVER.UNSEC.1ST>[1,1] = 'Y' AND (R.LIMIT(LI.MAXIMUM.UNSECURED)) THEN
            LIM.PRIOR3<LIMIT.ID.POS,1> = LIM.PRIOR3<LIMIT.ID.POS,1> - R.LIMIT(LI.MAXIMUM.UNSECURED)
        END
    END
    RETURN
*********
TOTAL.OS:
*********
    TOTAL.OS= 0
    IF R.LIMIT(LI.ACCOUNT)#'' THEN
        CALL LIMIT.GET.ACC.BALS(MAT R.LIMIT,'','',TOTAL.OS)
    END
    TOTAL.OS=ABS(TOTAL.OS+R.LIMIT(LI.TOTAL.OS)<1,1>)
    RETURN
****************
GET.SORTED.COLR:
****************
    COLR.WORK.ID = ''
    COLR.WORK.ID = LIMIT<LI.ALLOC.WORK.ID>
* This code is especially to get the work id while reversing
    IF NOT(COLR.WORK.ID) THEN
        CALL F.READ('F.COLLATERAL.RIGHT',ID.NEW,R.COLLATERAL.RIGHT,F.COLLATERAL.RIGHT,ER)
        IF ER = '' THEN
            COLR.WORK.ID = R.COLLATERAL.RIGHT<COLL.RIGHT.ALLOC.WORK.ID>
        END ELSE
            ER = ''
        END
    END
    DIM R.LIMIT.COL.WORK(C$SYSDIM)
    MAT R.LIMIT.COL.WORK = ''
    IF NOT(COLR.WORK.ID) THEN
        RETURN
    END

    CALL F.MATREAD('F.LIMIT.COL.ALLOC.WORK',COLR.WORK.ID,MAT R.LIMIT.COL.WORK,LI.AUDIT.DATE.TIME,F.LIMIT.COL.ALLOC.WORK,ALLOC.ERR)
    IF ALLOC.ERR = '' THEN
        LOCATE LIMIT.ID IN R.LIMIT.COL.WORK(LI.ALOC.LIMIT.ID)<1,1> SETTING LIMIT.ID.POS THEN
            COLR.IDS = R.LIMIT.COL.WORK(LI.ALOC.COLL.RIGHT)<1,LIMIT.ID.POS>
            INS COLR.IDS BEFORE LIM.SORT.RGTS<LIMIT.ID.POS,1>
            INS LIMIT.ID BEFORE LIMIT.IDS<LIMIT.ID.POS,1>
            CONVERT SM TO VM IN LIM.SORT.RGTS
* This para is used to get all the LIMIT related informations.  Here all the LIMIT.PRIOR1, 2, 3
* amounts are calculated and passed to LI.CO.UPDATE.II
            GOSUB LIMIT.INFO
        END
    END
    RETURN
*
*-----ERROR---------------------------------------------------------------
*
    V$ERROR:
    RETURN TO V$ERROR
END

