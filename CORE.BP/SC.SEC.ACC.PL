*-----------------------------------------------------------------------------
* <Rating>-143</Rating>
*-----------------------------------------------------------------------------
* Version 4 22/05/01  GLOBUS Release No. G12.0.00 29/06/01
    SUBROUTINE SC.SEC.ACC.PL
*-----------------------------------------------------------------------------
* This program is an enquiry screen for the SC.SEC.ACC.PL file.
* SC.SEC.ACC.PL holds details of each portfolio's Profit and Loss
* for this month. The file is built by SC.EOD.CALC.PL at End of Day.
*
* Att. 1 SC.APL.REAL.PL.COMM   ; This month's realized Profit and
*                                Loss from Commissions.
* Att. 2 SC.APL.REAL.PL.INC    ; This month's realized Profit and Loss
*                                from income.
* Att. 3 SC.APL.REAL.PL.MKT    ; This month's realized Profit and
*                                Loss due to changes in Market Prices.
* Att. 4 SC.APL.REAL.PL.CHG    ; This month's realized Profit and
*                                Loss dus to Currency Changes.
* Att. 5 SC.APL.UNREAL.PL.ACCR ; This month's unrealized Profit and
*                                Loss due to interest accruals.
* Att. 6 SC.APL.UNREAL.PL.MKT  ; This month's unrealized Profit and
*                                Loss due to changes in Market Prices.
* Att. 7 SC.APL.UNREAL.PL.CHG  ; This month's unrealized Profit and
*                                Loss due to changes in currency value.
*-----------------------------------------------------------------------------
* Modification History:
*
* 08/08/97 - GB9700924
*            ING0102 - 10 Digit Customer Number
* 24/09/02 - EN_10001219
*            Conversion of error messages to error codes.
*
* 07/05/09 - GLOBUS_BG_100023538 - dgearing@temenos.com
*            Incorrect id mask inherited from previous applications.
*            Tidy up, remove OPF's before define parameters as they are
*            not needed. Replace goto main.repeat with continue.
*            This is also a live file.
*---------------------------------------------------------------------
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.SEC.ACC.MASTER
*************************************************************************
*
    GOSUB DEFINE.PARAMETERS

    IF LEN(V$FUNCTION) GT 1 THEN
        GOTO V$EXIT
    END

    CALL MATRIX.UPDATE

    GOSUB INITIALISE                   ; * Special Initialising

*************************************************************************

* Main Program Loop

    LOOP
        CALL RECORDID.INPUT

    UNTIL MESSAGE = 'RET' DO

        V$ERROR = ''

        IF MESSAGE = 'NEW FUNCTION' THEN

            GOSUB CHECK.FUNCTION         ; * Special Editing of Function

            IF V$FUNCTION EQ 'E' OR V$FUNCTION EQ 'L' THEN
                CALL FUNCTION.DISPLAY
                V$FUNCTION = ''
            END

        END ELSE

            GOSUB CHECK.ID               ; * Special Editing of ID
            IF V$ERROR THEN
                CONTINUE
            END

            CALL RECORD.READ

            IF MESSAGE = 'REPEAT' THEN
                CONTINUE
            END

            CALL MATRIX.ALTER

            GOSUB CHECK.RECORD           ; * Special Editing of Record
            IF V$ERROR THEN
                CONTINUE
            END
            LOOP
                GOSUB PROCESS.FIELDS      ; * ) For Input
                GOSUB PROCESS.MESSAGE     ; * ) Applications
            WHILE MESSAGE = 'ERROR' DO
            REPEAT
        END
    REPEAT

V$EXIT:
    RETURN                             ; * From main program

*************************************************************************
*                      S u b r o u t i n e s                            *
*************************************************************************
*--------------
PROCESS.FIELDS:
* Input or display the record fields
*--------------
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
        *
        GOSUB CHECK.FIELDS              ; * Special Field Editing
        *
        IF E THEN                       ; * If error in CHECK.FIELDS
            T.SEQU = 'IFLD'
            CALL ERR
        END ELSE
            IF T.SEQU NE '' THEN
                T.SEQU<-1> = A + 1
            END
        END
    REPEAT

    RETURN

************************************************************************
PROCESS.MESSAGE:
* Processing after exiting from field input (PF5)

    IF MESSAGE = 'VAL' THEN
        MESSAGE = ''
        BEGIN CASE
            CASE V$FUNCTION EQ 'D'
                REM >          GOSUB CHECK.DELETE              ;* Special Deletion checks
            CASE OTHERWISE
                REM >          GOSUB CROSS.VALIDATION          ;* Special Cross Validation
        END CASE
        IF NOT(V$ERROR) THEN
            GOSUB BEFORE.UNAU.WRITE      ; * Special Processing before write
        END
        IF NOT(V$ERROR) THEN
            CALL UNAUTH.RECORD.WRITE
            REM >       IF MESSAGE <> "ERROR" THEN
            REM >          GOSUB AFTER.UNAU.WRITE          ;* Special Processing after write
            REM >       END
        END

    END

    IF MESSAGE = 'AUT' THEN
        REM >    GOSUB AUTH.CROSS.VALIDATION          ;* Special Cross Validation
        REM >    IF NOT(ERROR) THEN
        REM >       GOSUB BEFORE.AUTH.WRITE         ;* Special Processing before write
        REM >    END

        IF NOT(V$ERROR) THEN

            CALL AUTH.RECORD.WRITE

            REM >       IF MESSAGE <> "ERROR" THEN
            REM >          GOSUB AFTER.AUTH.WRITE          ;* Special Processing after write
            REM >       END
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
*                      Special Tailored Subroutines                     *
*************************************************************************
*--------
CHECK.ID:
* Validation of ID
*--------
*
*
    RETURN

*************************************************************************
CHECK.RECORD:
* Validation and changes of the Record.  Set ERROR to 1 if in error.

    RETURN

*************************************************************************
*------------
CHECK.FIELDS:
* Special Field Editing
*------------
*
    RETURN
*
*************************************************************************
CROSS.VALIDATION:


    RETURN

*************************************************************************
AUTH.CROSS.VALIDATION:


    RETURN

*************************************************************************
CHECK.DELETE:


    RETURN

*************************************************************************
*-----------------
BEFORE.UNAU.WRITE:
*-----------------
*
*
    RETURN
*************************************************************************
AFTER.UNAU.WRITE:


    RETURN

*************************************************************************
AFTER.AUTH.WRITE:


    RETURN

*************************************************************************
BEFORE.AUTH.WRITE:


    RETURN

*************************************************************************
*--------------
CHECK.FUNCTION:
* Validation of function entered
*--------------
*
    IF INDEX('VR',V$FUNCTION,1) THEN
        E ='SC.SSAP.FUNT.NOT.ALLOW.APP'
        CALL ERR
        V$FUNCTION = ''
    END
    RETURN

*************************************************************************
*----------
INITIALISE:
*----------

    RETURN
*************************************************************************
DEFINE.PARAMETERS:
* SEE 'I_RULES' FOR DESCRIPTIONS *

    MAT F = "" ; MAT N = "" ; MAT T = ""
    MAT CHECKFILE = "" ; MAT CONCATFILE = ""
    ID.CHECKFILE = 'SEC.ACC.MASTER':FM:SC.SAM.ACCOUNT.NAME:FM:'L..S'
    ID.CONCATFILE = ''
    ID.T = 'A' ; ID.N = '18.1'      ; * GB9700924
    ID.F = "SEC.ACC.NO" ; * GB9700924
    ID.R = ""

    X = 0
    X += 1 ; F(X) = 'REAL.PL.COMM' ; N(X) = '10..C' ; T(X)<3> = 'NOINPUT'
    X += 1 ; F(X) = 'REAL.PL.INC' ; N(X) = '10..C' ; T(X)<3> = 'NOINPUT'
    X += 1 ; F(X) = 'REAL.PL.MKT' ; N(X) = '10..C' ; T(X)<3> = 'NOINPUT'
    X += 1 ; F(X) = 'REAL.PL.CHG' ; N(X) = '10..C' ; T(X)<3> = 'NOINPUT'
    X += 1 ; F(X) = 'UNREAL.PL.ACCR' ; N(X) = '10..C' ; T(X)<3> = 'NOINPUT'
    X += 1 ; F(X) = 'UNREAL.PL.MKT' ; N(X) = '10..C' ; T(X)<3> = 'NOINPUT'
    X += 1 ; F(X) = 'UNREAL.PL.CHG' ; N(X) = '10..C' ; T(X)<3> = 'NOINPUT'
*
    V = X ; * LIVE FILE!!!
*
    RETURN

*************************************************************************

    END
