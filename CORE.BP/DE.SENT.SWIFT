* Version 3 02/06/00  GLOBUS Release No. G10.2.01 25/02/00
*-----------------------------------------------------------------------------
* <Rating>-90</Rating>

    SUBROUTINE DE.SENT.SWIFT


    $INSERT I_COMMON
    $INSERT I_EQUATE

*************************************************************************
* 24/09/02 - GLOBUS_EN_10001221
*          Conversion Of all Error Messages to Error Codes

* 16/05/03 - EN_10001784
*            OSN Numbers.  Introduce the field OSN no.
*
* 19/02/07 - BG_100013037
*            CODE.REVIEW changes.
*
************************************************************************

    GOSUB DEFINE.PARAMETERS

    IF LEN(V$FUNCTION) GT 1 THEN
        RETURN      ;* BG_100013037 - S / E
    END

    CALL MATRIX.UPDATE

REM > GOSUB INITIALISE                  ;* Special Initialising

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

REM > GOSUB CHECK.ID                    ;* Special Editing of ID
REM > IF ERROR THEN GOTO MAIN.REPEAT

            CALL RECORD.READ

            IF MESSAGE NE 'REPEAT' THEN ;* BG_100013037 - S

                CALL MATRIX.ALTER

                GOSUB PROCESS.DISPLAY   ;* For Display applications
            END     ;* BG_100013037 - E

        END

MAIN.REPEAT:
    REPEAT

    V$EXIT:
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
*                      Special Tailored Subroutines                     *
*************************************************************************

CHECK.ID:

* Validation and changes of the ID entered.  Set ERROR to 1 if in error.


    RETURN


*************************************************************************

CHECK.FUNCTION:

* Validation of function entered.  Set FUNCTION to null if in error.

    IF INDEX('VS',V$FUNCTION,1) THEN
        E ='DE.RTN.NO.FUNCTIONS.ALLOWED.ON.FILE'
        CALL ERR
        V$FUNCTION = ''
    END

    RETURN

*************************************************************************

INITIALISE:


    RETURN

*************************************************************************

DEFINE.PARAMETERS:

* SEE 'I_RULES' FOR DESCRIPTIONS *;* BG_100013037 - S / E


    MAT F = "" ; MAT N = "" ; MAT T = ""
    MAT CHECKFILE = "" ; MAT CONCATFILE = ""
    ID.CHECKFILE = "" ; ID.CONCATFILE = ""

    ID.F = "KEY" ; ID.N = "23.18" ; ID.T = "A"
    F(1) = "SENT.TIME.STAMP" ; N(1) = "35.3" ; T(1) = "A"
    F(2) = "OSN.NO" ; N(2) = "6" ; T(2) = "A"     ;* EN_10001784 S/E

    V = 11

    RETURN

*************************************************************************

END
