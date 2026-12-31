* Version 4 07/06/01  GLOBUS Release No. G12.0.00 29/06/01
*-----------------------------------------------------------------------------
* <Rating>-313</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE CG.BASE.BUILDER
*-----------------------------------------------------------------------------
* Utility routine to build CG.TXN.BASE
*
*-----------------------------------------------------------------------------
* Modification History:
*
* 05/09/02 - GLOBUS_EN_10000785
*            Changes for ML CGT development. Make into TEMPLATE standards
*
* 25/10/02 - GLOBUS_EN_10001473
*          Conversion Of all Error Messages to Error Codes
*
* 13/03/07 - GLOBUS_EN_10003200
*            Removal of POS.CON.SCAC
*
*-----------------------------------------------------------------------------
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.SEC.ACC.MASTER
    $INSERT I_F.DATES
    $INSERT I_F.CG.BASE.BUILDER
    $INSERT I_F.SECURITY.MASTER
    $INSERT I_DAS.COMMON
    $INSERT I_DAS.SECURITY.POSITION

* Call $RUN Routine and Exit if running as Phantom *

    IF PHNO THEN
        RETURN
    END

*************************************************************************

    GOSUB DEFINE.PARAMETERS

    IF LEN(V$FUNCTION) GT 1 THEN
        RETURN
    END

    CALL MATRIX.UPDATE

    GOSUB INITIALISE          ;* Special Initialising

*************************************************************************

* Main Program Loop

    LOOP

        CALL RECORDID.INPUT

    UNTIL MESSAGE = 'RET' DO

        V$ERROR = ''

        IF MESSAGE = 'NEW FUNCTION' THEN

            GOSUB CHECK.FUNCTION        ;* Special Editing of Function

            IF V$FUNCTION EQ 'L' THEN
                CALL FUNCTION.DISPLAY
                V$FUNCTION = ''
            END
            IF V$FUNCTION EQ 'V' THEN
                FILE.TYPE = "I"
            END

        END ELSE

            GOSUB CHECK.ID    ;* Special Editing of ID

            IF V$ERROR THEN
                CONTINUE
            END

            CALL RECORD.READ

            IF MESSAGE = 'REPEAT' THEN
                CONTINUE
            END

            CALL MATRIX.ALTER

            GOSUB CHECK.RECORD          ;* Special Editing of Record

            LOOP
                GOSUB PROCESS.FIELDS    ;* ) For Input
                GOSUB PROCESS.MESSAGE   ;* ) Applications
            WHILE MESSAGE = 'ERROR' DO REPEAT

        END

    REPEAT

    RETURN          ;* From main program

*************************************************************************
*                      S u b r o u t i n e s                            *
*************************************************************************

PROCESS.FIELDS:

* Input or display the record fields.

    LOOP

        IF SCREEN.MODE EQ 'MULTI' THEN
            IF FILE.TYPE EQ 'I' THEN
                CALL FIELD.MULTI.INPUT
            END ELSE
                CALL FIELD.MULTI.DISPLAY
            END
        END ELSE
            IF FILE.TYPE EQ 'I' THEN
                CALL FIELD.INPUT
            END ELSE
                CALL FIELD.DISPLAY
            END
        END

    UNTIL MESSAGE <> "" DO

        GOSUB CHECK.FIELDS    ;* Special Field Editing

        IF T.SEQU NE '' THEN
            T.SEQU<-1> = A + 1
        END

    REPEAT

    RETURN

*************************************************************************

PROCESS.MESSAGE:

* Processing after exiting from field input (PF5)

    IF MESSAGE = 'VAL' OR MESSAGE EQ 'VER' THEN
        MESSAGE = ''
        BEGIN CASE
        CASE V$FUNCTION EQ 'R'
            END.ERROR = ""
REM > GOSUB CHECK.REVERSAL              ;* Special Reversal checks
        CASE V$FUNCTION EQ 'V'
REM > GOSUB CHECK.VERIFY                ;* Special Verify checks
            GOSUB CHECK.CHANGES         ;* look for changed field
            IF YWRITE EQ 0 AND NOT(END.ERROR) THEN
                GOSUB CALL.$RUN         ;* update using $RUN
                RETURN
            END
        CASE OTHERWISE
            GOSUB AUTH.CROSS.VALIDATION ;* Special Cross Validation
        END CASE

        IF NOT(V$ERROR) THEN
            GOSUB BEFORE.AUTH.WRITE     ;* Special Processing before write
        END

        IF NOT(V$ERROR) THEN
            CALL AUTH.RECORD.WRITE

            IF MESSAGE <> "ERROR" AND V$FUNCTION EQ 'V' THEN
REM > GOSUB AFTER.AUTH.WRITE            ;* Special Processing after write
                GOSUB CALL.$RUN
            END
        END
    END

    RETURN

*************************************************************************

PROCESS.DISPLAY:

* Display the record fields.

    IF SCREEN.MODE EQ 'MULTI' THEN
        CALL FIELD.MULTI.DISPLAY
    END ELSE
        CALL FIELD.DISPLAY
    END

    RETURN

*************************************************************************

CHECK.CHANGES:

    YWRITE = 0
    IF END.ERROR EQ '' THEN
        A = 1
        LOOP UNTIL A GT V OR YWRITE DO
            IF R.NEW(A) NE R.OLD(A) THEN
                YWRITE = 1
            END ELSE
                A += 1
            END
        REPEAT
    END

    RETURN

*************************************************************************
    CALL.$RUN:

* Process the 'Work' file using the $Run Routine *

    V$FUNCTION = FUNCTION.SAVE

REM > CALL TEMPLATE.W$RUN

    IF V$FUNCTION EQ 'B' THEN
        V$FUNCTION = 'V'
    END

    RETURN

*************************************************************************
*                      Special Tailored Subroutines                     *
*************************************************************************

CHECK.ID:

* Validation and changes of the ID entered.  Set ERROR to 1 if in error.

    CALL EB.FORMAT.ID('CG')
    IF E THEN
        V$ERROR = 1
        CALL ERR
    END

    IF ID.NEW[2,5] < R.DATES(EB.DAT.JULIAN.DATE) AND V$FUNCTION = "I" THEN
        E ="SC.CBB.CANT.INP.AN.OLD.REC"
        V$ERROR = 1
        CALL ERR
    END

    RETURN

*************************************************************************

CHECK.RECORD:
* Validation and changes of the Record.  Set ERROR to 1 if in error.

    NO.SAMS = DCOUNT(R.NEW(CG.BBU.SAM.ID),VM)
    FOR SAM.CNT = 1 TO NO.SAMS

        NO.SMS = DCOUNT(R.NEW(CG.BBU.SM.ID)<1,SAM.CNT>,SM)
        FOR SM.CNT = 1 TO NO.SMS
            IF R.NEW(CG.BBU.SM.ID)<1,SAM.CNT,SM.CNT> EQ 'ALL' THEN
                CONTINUE
            END
            R.SECURITY.MASTER = '' ; SECURITY.MASTER.ID = R.NEW(CG.BBU.SM.ID)<1,SAM.CNT,SM.CNT>
            YERR = ''
            CALL F.READ(FN.SECURITY.MASTER,SECURITY.MASTER.ID,R.SECURITY.MASTER,F.SECURITY.MASTER,YERR)
            YENRI = R.SECURITY.MASTER<SC.SCM.SHORT.NAME,LNGG>
            YENRI.FLD = CG.BBU.SM.ID:".":SAM.CNT:'.':SM.CNT
            LOCATE YENRI.FLD IN T.FIELDNO<1> SETTING YPOS THEN
                T.ENRI<YPOS> = YENRI
            END
        NEXT SM.CNT

    NEXT SAM.CNT

    RETURN

*************************************************************************

CHECK.FIELDS:

    CALL CG.BASE.BUILDER.CHECK.FIELDS

    IF E THEN
        T.SEQU = "IFLD"
        CALL ERR
    END

    RETURN

*************************************************************************

AUTH.CROSS.VALIDATION:
*
    V$ERORR = ''
    ETEXT = ''
    TEST = ''

    CALL CG.BASE.BUILDER.CROSSVAL

    IF END.ERROR THEN
        A = 1
        LOOP UNTIL T.ETEXT<A> <> "" DO A = A+1 ; REPEAT
        T.SEQU = 'D'
        T.SEQU<-1> = A
        V$ERROR = 1
        MESSAGE = 'ERROR'
    END

    RETURN

*************************************************************************

CHECK.REVERSAL:


    RETURN

*************************************************************************

CHECK.VERIFY:


    RETURN

*************************************************************************

AFTER.AUTH.WRITE:


    RETURN

*************************************************************************

BEFORE.AUTH.WRITE:

    R.NEW(CG.BBU.SELECTED.IDS) = ""

    GOSUB READ.CG.BASE.BUILD.TODAY

    IF V$FUNCTION = 'R' THEN
        LOCATE ID.NEW IN R.CG.BASE.BUILD.TODAY<1> SETTING CG.POS THEN
            R.CG.BASE.BUILD.TODAY = DELETE(R.CG.BASE.BUILD.TODAY,CG.POS)
        END

    END ELSE
        IF R.NEW(CG.BBU.FIELD.NO) THEN
            GOSUB PROCESS.CUSTOMER.SELECTION
            GOSUB PROCESS.SAM.SELECTION
        END ELSE
            GOSUB PROCESS.SAM.SM.FIELDS
        END

        IF R.NEW(CG.BBU.SELECTED.IDS) THEN
            LOCATE ID.NEW IN R.CG.BASE.BUILD.TODAY<1> SETTING CG.POS ELSE
                INS ID.NEW BEFORE R.CG.BASE.BUILD.TODAY<CG.POS>
            END
        END
    END

    GOSUB WRITE.CG.BASE.BUILD.TODAY

    RETURN

*************************************************************************

CHECK.FUNCTION:

* Validation of function entered.  Set FUNCTION to null if in error.

    FUNCTION.SAVE = V$FUNCTION
    IF V$FUNCTION EQ "B" THEN
        V$FUNCTION = "V"
        ID.ALL = ""
    END
    IF INDEX('ADEFQ',V$FUNCTION,1) THEN
        E ='SC.CBB.FUNT.NOT.ALLOWED.APP'
        CALL ERR
        V$FUNCTION = ''
    END

    RETURN

*************************************************************************

INITIALISE:

    F.STANDARD.SELECTION = ""
    CALL OPF("F.STANDARD.SELECTION",F.STANDARD.SELECTION)

    F.CUSTOMER = ""
    FN.CUSTOMER = "F.CUSTOMER"
    CALL OPF(FN.CUSTOMER,F.CUSTOMER)

    F.SEC.ACC.CUST = ""
    CALL OPF("F.SEC.ACC.CUST",F.SEC.ACC.CUST)

    F.CG.BASE.BUILD.TODAY = ""
    CALL OPF("F.CG.BASE.BUILD.TODAY",F.CG.BASE.BUILD.TODAY)

    FN.SECURITY.MASTER = 'F.SECURITY.MASTER'
    F.SECURITY.MASTER = ''
    CALL OPF(FN.SECURITY.MASTER,F.SECURITY.MASTER)

    FN.SEC.ACC.MASTER = 'F.SEC.ACC.MASTER'
    F.SEC.ACC.MASTER = ''
    CALL OPF(FN.SEC.ACC.MASTER,F.SEC.ACC.MASTER)

    DEPOT.SUFF = 999:VM:777

    RETURN

*************************************************************************

DEFINE.PARAMETERS:
* SEE 'I_RULES' FOR DESCRIPTIONS *

    CALL CG.BASE.BUILDER.FIELD.DEFINITIONS

    RETURN

************************************************************************
PROCESS.CUSTOMER.SELECTION:
************************************************************************
*
    SELECT.CUSTOMER = 'SSELECT ':FN.CUSTOMER
    NO.OF.FLDS = DCOUNT(R.NEW(CG.BBU.FIELD.NO),VM)

    FOR I = 1 TO NO.OF.FLDS
        IF I = 1 THEN
            SELECT.CUSTOMER := ' WITH ':R.NEW(CG.BBU.FIELD.NO)<1,I>:' ':R.NEW(CG.BBU.OPERAND)<1,I>:'  "':R.NEW(CG.BBU.FIELD.CONTENT)<1,I>:'"'

        END ELSE
            SELECT.CUSTOMER := ' AND ':R.NEW(CG.BBU.FIELD.NO)<1,I>:' ':R.NEW(CG.BBU.OPERAND)<1,I>:'  "':R.NEW(CG.BBU.FIELD.CONTENT)<1,I>:'"'

        END
    NEXT I

    SELECT.CUSTOMER = CHANGE(SELECT.CUSTOMER," UL " ," UNLIKE ")
    SELECT.CUSTOMER = CHANGE(SELECT.CUSTOMER," LK " ," LIKE ")

    R.NEW(CG.BBU.SELECTED.IDS) = ""
    R.NEW(CG.BBU.RESULT.TEXT) = ""

    CUSTOMER.LIST = ""
    SYS.RET.ERR = ""
    CALL EB.READLIST(SELECT.CUSTOMER,CUSTOMER.LIST,"",NO.SEL.CUSTOMER,SYS.RET.ERR)

    IF SYS.RET.ERR LT 0 THEN
        TEXT = "ERROR IN SELECTION OF ":FN.CUSTOMER: " " : SELECT.CUSTOMER
        GOSUB PROGRAM.ABORT
    END

    RETURN
*
************************************************************************
PROCESS.SAM.SELECTION:
************************************************************************
*
    LOOP

        REMOVE CUS.ID FROM CUSTOMER.LIST SETTING MORE.CUS.IDS

    WHILE CUS.ID:MORE.CUS.IDS

        GOSUB READ.SEC.ACC.CUST

        LOOP

            REMOVE SAM.ID FROM SAM.LIST SETTING MORE.SAM.IDS

        WHILE SAM.ID:MORE.SAM.IDS

            R.SEC.ACC.MASTER = ''
            YERR = ''
            CALL F.READ("F.SEC.ACC.MASTER",SAM.ID,R.SEC.ACC.MASTER,F.SEC.ACC.MASTER,YERR)
            DEALER.BK = R.SEC.ACC.MASTER<SC.SAM.DEALER.BOOK>
            IF DEALER.BK OR FIELD(SAM.ID,'-',2) MATCHES DEPOT.SUFF THEN
                CONTINUE
            END

            GOSUB ADD.SAM.SM.IDS

        REPEAT

    REPEAT

    RETURN

*
************************************************************************
ADD.SAM.SM.IDS:
************************************************************************
*
    GOSUB SEL.SECURITY.POSITION

    LOOP

        REMOVE POS.ID FROM POS.ID.LIST SETTING MORE.POS.IDS

    WHILE POS.ID:MORE.POS.IDS

        SAM.SM.ID = FIELD(POS.ID,".",1,2)

        GOSUB INSERT.SAM.SM.ID

    REPEAT

    RETURN
*
************************************************************************
INSERT.SAM.SM.ID:
************************************************************************
*
    YPORTFOLIO.NO = FIELD(SAM.SM.ID,'.',1)
    YCUSTOMER.NO = FIELD(YPORTFOLIO.NO,'-',1)
    YSECURITY.NO = FIELD(SAM.SM.ID,'.',2)
    YCG.TXN.BASE.ID = ''
    CALL SC.GET.BASE.ID(YCUSTOMER.NO,YSECURITY.NO,YPORTFOLIO.NO,YCG.TXN.BASE.ID)
    IF YCG.TXN.BASE.ID THEN
        LOCATE YCG.TXN.BASE.ID IN R.NEW(CG.BBU.SELECTED.IDS)<1,1> SETTING SEL.POS ELSE
            INS YCG.TXN.BASE.ID BEFORE R.NEW(CG.BBU.SELECTED.IDS)<1,SEL.POS>
        END
    END

    RETURN
*
************************************************************************
PROCESS.SAM.SM.FIELDS:
************************************************************************
*
    NO.OF.SAMS = DCOUNT(R.NEW(CG.BBU.SAM.ID)<1>,VM)

    FOR I = 1 TO NO.OF.SAMS
        IF R.NEW(CG.BBU.SM.ID)<1,I> = "ALL" THEN
            SAM.ID = R.NEW(CG.BBU.SAM.ID)<1,I>
            GOSUB ADD.SAM.SM.IDS
        END ELSE
            NO.OF.SMS = DCOUNT(R.NEW(CG.BBU.SM.ID)<1,I>,SM)

            FOR J = 1 TO NO.OF.SMS
                SAM.SM.ID = R.NEW(CG.BBU.SAM.ID)<1,I>:".":R.NEW(CG.BBU.SM.ID)<1,I,J>
                GOSUB INSERT.SAM.SM.ID
            NEXT J

        END
    NEXT I

    RETURN
*
************************************************************************
READ.SEC.ACC.CUST:
************************************************************************
*
    READ.ERR = ""
    SAM.LIST = ""
    CALL F.READ("F.SEC.ACC.CUST",CUS.ID,SAM.LIST,F.SEC.ACC.CUST,READ.ERR)

    RETURN

************************************************************************
SEL.SECURITY.POSITION:
************************************************************************
*
    POS.ID.LIST = dasSecurityPositionSecurityAccount
    THE.ARGS = SAM.ID
    TABLE.SUFFIX = ''
    CALL DAS('SECURITY.POSITION', POS.ID.LIST, THE.ARGS, TABLE.SUFFIX)

    RETURN
*
************************************************************************
READ.CG.BASE.BUILD.TODAY:
************************************************************************
*
    READ.ERR = ""
    RETRY = ""
    R.CG.BASE.BUILD.TODAY = ""
    CALL F.READU("F.CG.BASE.BUILD.TODAY",TODAY,R.CG.BASE.BUILD.TODAY,F.CG.BASE.BUILD.TODAY,READ.ERR,RETRY)

    RETURN
*
************************************************************************
WRITE.CG.BASE.BUILD.TODAY:
************************************************************************
*
    IF R.CG.BASE.BUILD.TODAY THEN
        WRITE R.CG.BASE.BUILD.TODAY TO F.CG.BASE.BUILD.TODAY,TODAY
    END ELSE
        DELETE F.CG.BASE.BUILD.TODAY,TODAY
    END

    RETURN
*
************************************************************************
PROGRAM.ABORT:
************************************************************************
*
    CALL FATAL.ERROR("CG.BASE.BUILDER")

END
