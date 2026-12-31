*-----------------------------------------------------------------------------
* <Rating>83</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE AZ.ACCT.BAL


*MODIFICATIONS
*********************************************************************
* 16/04/03 - EN_10001740/EN_10001773
*          New routine created
*
* 24/07/03 - BG_100004856/BG_100004858
*            Fields in this appln made multivalue.
*
* 27/11/03 - EN_10002091
*            New fields added.
*
* 14/04/04 - EN_10002231
*            A new field added for IRA amount and 5 reserved fields for future use.
*
* 02/05/05 - EN_10002493
*            Introducing two new assoicate sub value fields which is hold the charge amount and
*            charge liqudation account on a particular date. Open up the two existing reserved field
*            in the DATE multi value set (RESERVED5, RESERVED4).
*
* 05/08/05 - EN_10002616
*            RESERVED3 changed to INT.ADJ.AMT & it holds the interest
*            adjustment amount for Loans.
*
* 15/04/05 - EN_10002905
*            New field CURR.HIST.NO introduced, to hold the current history of the AZ.ACCT.BAL record.
*
* 20/04/07 - EN_10003299
*            New fields PEN.DATE, PEN.CHG.CODE and PEN.CHG.AMT are introduced. These fields will hold
*            penalty related information for AZ deposits. Once charge entries are raised, these fields
*            would be cleared. AZ.UPDATE.ACCT.BAL is used to insert and remove values to these fields.
*            SAR Ref: SAR-2005-02-10-0002
*
* 14/06/09 - EN_10004148
*            Introducing new assoicate sub value field which hold the charge code with in charge amount and
*            charge liqudation account on a particular date.
*            Sar.Ref:SAR-2009-02-13-0001
* 10/02/11 - DEFECT:-13328 ; TASK - 151747
*            Problem with defining mask for the id of the file.
*************************************************************************
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.COMPANY
    $INSERT I_F.ACCOUNT
    $INSERT I_F.CURRENCY      ;* EN_10002091 - S
    $INSERT I_F.AZ.ACCT.BAL   ;* EN_10002091 - E

*************************************************************************

    GOSUB INITIALISE                ;* Special Initialising
 
    GOSUB DEFINE.PARAMETERS

    IF LEN(V$FUNCTION) GT 1 THEN
        GOTO V$EXIT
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
REM >       GOSUB CHECK.ID                  ;* Special Editing of ID
REM >       IF V$ERROR THEN GOTO MAIN.REPEAT
            CALL RECORD.READ
            IF MESSAGE = 'REPEAT' THEN
                GOTO MAIN.REPEAT
            END
            CALL MATRIX.ALTER
            GOSUB PROCESS.DISPLAY       ;* For Display applications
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

    IF INDEX('V',V$FUNCTION,1) THEN
        E ='AZ.RTN.FUNT.NOT.ALLOWED.APP.3'
        CALL ERR
        V$FUNCTION = ''
    END

    RETURN

*************************************************************************

INITIALISE:
* define right justification in id only when its not present in id company
    MASK.FACTOR = R.COMPANY(EB.COM.ACCOUNT.MASK)
    IF MASK.FACTOR[1,1] NE 'R' THEN
        MASK.FACTOR = "R":MASK.FACTOR
    END


    RETURN

*************************************************************************

DEFINE.PARAMETERS:
    MAT F = "" ; MAT N = "" ; MAT T = ""
    MAT CHECKFILE = "" ; MAT CONCATFILE = ""
    ID.CHECKFILE = "" ; ID.CONCATFILE = ""
    ID.F = "ACCOUNT.NUMBER" ; ID.N = "16..C" ; ID.T<1> = 'ACC' ; ID.T<4> = MASK.FACTOR
    ID.CHECKFILE = 'ACCOUNT':FM:AC.SHORT.TITLE:FM:'L.A'
    Z = 0
    Z += 1 ; F(Z) = 'CURRENCY' ; N(Z) = "3" ; T(Z) = 'CCY'
    CHECKFILE(Z)="CURRENCY":FM:EB.CUR.CCY.NAME:FM:'L.A'
    Z += 1 ; F(Z) = 'XX<DATE' ; N(Z) = '11..C' ; T(Z)<1> = 'D'
    Z += 1 ; F(Z) = 'XX-PRINCIPAL' ; N(Z) = '19' ; T(Z)<1> = 'AMT' ; T(Z)<2,2> = AZ.ACCT.CURRENCY ; T(Z)<5> = 'R'
    Z += 1 ; F(Z) = 'XX-INTEREST' ; N(Z) = '19' ; T(Z)<1> = 'AMT' ; T(Z)<2,2> = AZ.ACCT.CURRENCY ; T(Z)<5> = 'R'
    Z += 1 ; F(Z) = 'XX-CHARGES' ; N(Z) = '19' ; T(Z)<1> = 'AMT' ; T(Z)<2,2> = AZ.ACCT.CURRENCY ; T(Z)<5> = 'R'
    Z += 1 ; F(Z) = 'XX-XX<TYPE.B' ; N(Z) = '19' ; T(Z)<1> = 'AMT' ; T(Z)<2,2> = AZ.ACCT.CURRENCY ; T(Z)<5> = 'R'
    Z += 1 ; F(Z) = 'XX-XX>SUB.ACCT' ; N(Z) = '19' ; T(Z)<1> = 'ACC'
    Z += 1 ; F(Z) = 'XX-TYPE.N' ; N(Z) = '19' ; T(Z)<1> = 'AMT' ; T(Z)<2,2> = AZ.ACCT.CURRENCY ; T(Z)<5> = 'R'
    Z += 1 ; F(Z) = 'XX-TYPE.A' ; N(Z) = '19' ; T(Z)<1> = 'AMT' ; T(Z)<2,2> = AZ.ACCT.CURRENCY ; T(Z)<5> = 'R'
    Z += 1 ; F(Z) = 'XX-IRA.AMOUNT' ; N(Z) = '19' ; T(Z)<1> = 'AMT' ; T(Z)<2,2> = AZ.ACCT.CURRENCY ; T(Z)<5> = 'R'
    Z += 1 ; F(Z) = "XX-XX<CHG.AMOUNT" ; N(Z) = "19" ; T(Z)<1> = "AMT" ; T(Z)<2,2> = AZ.ACCT.CURRENCY ; T(Z)<5> = 'R'
    Z += 1 ; F(Z) = "XX-XX-CHG.LIQ.ACCT" ; N(Z) = "19" ; T(Z)<1> = "ACC"        ;* EN_10002493 - E
    Z += 1 ; F(Z) = "XX-XX>CHG.CODE" ; N(Z) = "19" ; T(Z) ='CHG': FM:'CHG':VM:'COM'    ;*EN_10004148 S/E
    Z += 1 ; F(Z) = "XX-INT.ADJ.AMT" ; N(Z) = "25" ; T(Z) = "A"
    Z += 1 ; F(Z) = "XX-RESERVED2" ; N(Z) = "3" ; T(Z) = "" ; T(Z)<3> = "NOINPUT"
    Z += 1 ; F(Z) = "XX>RESERVED1" ; N(Z) = "3" ; T(Z) = "" ; T(Z)<3> = "NOINPUT"
    Z += 1 ; F(Z) = 'CONSOL.BAL' ; N(Z) = '19' ; T(Z)<1> = 'AMT' ; T(Z)<2,2> = AZ.ACCT.CURRENCY ; T(Z)<5> = 'R'
    Z += 1 ; F(Z) = 'CURR.HIST.NO' ; N(Z) = '14' ; T(Z)<3> = 'NOINPUT'          ;*EN_10002905 S

    Z += 1 ; F(Z) = "XX<PEN.DATE" ; N(Z) = "11" ; T(Z)<1> = "D"       ;*EN_10003299 - S
    Z += 1 ; F(Z) = "XX-XX<PEN.CHG.CODE" ; N(Z) = "20" ; T(Z)<1> = "CHG"
    Z += 1 ; F(Z) = "XX>XX>PEN.CHG.AMT" ; N(Z) = "19" ; T(Z)<1> = "AMT" ; T(Z)<5> = 'R'   ;*EN_10003299 - E

    Z += 1 ; F(Z) = "RESERVED.6" ; N(Z) = "3" ; T(Z) = "" ; T(Z)<3> = "NOINPUT"
    Z += 1 ; F(Z) = "RESERVED.5" ; N(Z) = "3" ; T(Z) = "" ; T(Z)<3> = "NOINPUT"
    Z += 1 ; F(Z) = "RESERVED.4" ; N(Z) = "3" ; T(Z) = "" ; T(Z)<3> = "NOINPUT"
    Z += 1 ; F(Z) = "RESERVED.3" ; N(Z) = "3" ; T(Z) = "" ; T(Z)<3> = "NOINPUT"
    Z += 1 ; F(Z) = "RESERVED.2" ; N(Z) = "3" ; T(Z) = "" ; T(Z)<3> = "NOINPUT"
    Z += 1 ; F(Z) = "RESERVED.1" ; N(Z) = "3" ; T(Z) = "" ; T(Z)<3> = "NOINPUT"
    V = Z
    RETURN




*************************************************************************

END

