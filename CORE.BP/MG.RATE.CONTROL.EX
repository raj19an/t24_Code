* Version 6 02/06/00  GLOBUS Release No. G10.2.01 25/02/00
*-----------------------------------------------------------------------------
* <Rating>-33</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE MG.RATE.CONTROL.EX
*
*     MORTGAGE RATE CONTROL EXCEPTION
*     ===============================
*
*
* 18/08/97 - GB9700954
*            ING0113 Up to 9999 Interest key types
*
* 13/09/02 - EN_10001111
*            Conversion of error messages to error codes.
*
* 22/05/08 - BG_100018525
*            reduce compiler ratings
*
    $INSERT I_COMMON
    $INSERT I_EQUATE

*************************************************************************

    GOSUB DEFINE.PARAMETERS

    IF LEN(V$FUNCTION) GT 1 THEN
*         GOTO V$EXIT
        RETURN      ;* BG_100018525 S/E
    END

    CALL MATRIX.UPDATE

*************************************************************************

* Main Program Loop

    LOOP

        CALL RECORDID.INPUT

    UNTIL MESSAGE = 'RET' DO

        V$ERROR = ''

        IF MESSAGE = 'NEW FUNCTION' THEN

            GOSUB CHECK.FUNCTION        ;* Special Editing of Function

            IF V$FUNCTION EQ 'E' OR V$FUNCTION EQ 'L' THEN
                CALL FUNCTION.DISPLAY
                V$FUNCTION = ''
            END

        END ELSE

            CALL RECORD.READ

            IF MESSAGE = 'REPEAT' THEN
*                GOTO MAIN.REPEAT
                CONTINUE      ;* BG_100018525 S/E
            END

            CALL MATRIX.ALTER

            GOSUB PROCESS.DISPLAY       ;* For Display applications

        END

* MAIN.REPEAT:   ;* BG_100018525 S/E
    REPEAT

*  V$EXIT:      ;* BG_100018525 S/E
    RETURN          ;* From main program

*************************************************************************
*                      S u b r o u t i n e s                            *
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

CHECK.FUNCTION:

* Validation of function entered.  Set FUNCTION to null if in error.

    IF INDEX('V',V$FUNCTION,1) THEN
        E ='MG.RTN.FUNT.NOT.ALLOW.APP.3'
        CALL ERR
        V$FUNCTION = ''
    END

    RETURN

*************************************************************************

DEFINE.PARAMETERS:  * SEE 'I_RULES' FOR DESCRIPTIONS *

    MAT F = "" ; MAT N = "" ; MAT T = ""
    MAT CHECKFILE = "" ; MAT CONCATFILE = ""
    ID.CHECKFILE = "" ; ID.CONCATFILE = ""

    ID.F='INTEREST.KEY' ; ID.N='7' ; ID.T='A'     ;* GB9700954

    F(1)='XX.MESSAGE' ; N(1)='35' ; T(1)='A'
    F(2)='RATE.UPDATED' ; N(2)='1' ; T(2)='A'

    V=11

    RETURN

*************************************************************************

END
