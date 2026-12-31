*-----------------------------------------------------------------------------
* <Rating>-20</Rating>
*-----------------------------------------------------------------------------
*

* Subroutine Type: Subroutine

* Incoming : ENQ.DATA Common Variable contains all the Enquiry Selection Criteria Details

* Outgoing : ENQ.DATA Common Variable

* Attached to : ENQUIRY STMT.ENT.BOOK

* Purpose  : To get the Selection Field values and passed to main routine
*-----------------------------------------------------------------------------
* MODIFICATION HISTORY:
*************************
* 07/12/11 - Defect 319668 / Task 320322
*            Validation added to check for value,book or processing.date.    
************************************************************************************************

    SUBROUTINE E.MB.STMT.BOOK.BUILD(ENQ.DATA)

*************************************************************************************************

    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_ENQUIRY.COMMON
    $INSERT I_F.ENQUIRY

***************************************************************************************************

    GOSUB INITIALISE
    GOSUB PROCESS

    RETURN
****************************************************************************************************

INITIALISE:

    ACCT.POS = ""
    ACCT.NO = ""
    BOOK.POS = ""
    BOOK.VAL = ""
    PROCESS.POS = ""
    PROCESS.VAL = ""
    VALUE.POS = ""
    VALUE.VAL = ""
    OPER.VAL = ""
    SET.FLAG = ""
    OLD.ENQ.DATA = ENQ.DATA
    RETURN

PROCESS:


    LOCATE "ACCT.ID" IN ENQ.DATA<2,1> SETTING ACCT.POS THEN
        ACCT.NO = ENQ.DATA<4,ACCT.POS>
    END

    LOCATE "BOOKING.DATE" IN ENQ.DATA<2,1> SETTING BOOK.POS THEN
        BOOK.VAL = ENQ.DATA<4,BOOK.POS>
        OPER.VAL = ENQ.DATA<3,BOOK.POS>
        IF BOOK.VAL  THEN
            SET.FLAG = 1
        END
    END

    LOCATE "VALUE.DATE" IN ENQ.DATA<2,1> SETTING VALUE.POS THEN
        VALUE.VAL = ENQ.DATA<4,VALUE.POS>
        OPER.VAL = ENQ.DATA<3,VALUE.POS>
        IF VALUE.VAL THEN
            SET.FLAG = 2
        END
    END

    LOCATE "PROCESSING.DATE" IN ENQ.DATA<2,1> SETTING PROCESS.POS THEN
        PROCESS.VAL = ENQ.DATA<4,PROCESS.POS>
        OPER.VAL = ENQ.DATA<3,PROCESS.POS>
        IF PROCESS.VAL THEN
            SET.FLAG = 3
        END
    END
* Do not modify ENQ.DATA when selection has any two dates.
    BEGIN CASE
    CASE BOOK.VAL
        IF PROCESS.VAL NE '' OR  VALUE.VAL NE '' THEN
            ENQ.DATA = OLD.ENQ.DATA
            RETURN
        END
    CASE PROCESS.VAL
        IF BOOK.VAL NE '' OR  VALUE.VAL NE '' THEN
            ENQ.DATA = OLD.ENQ.DATA
            RETURN
        END

    CASE VALUE.VAL
        IF BOOK.VAL NE '' OR  PROCESS.VAL NE '' THEN
            ENQ.DATA = OLD.ENQ.DATA
            RETURN
        END

    END CASE

    ENQ.DATA<2,1> = "ACCT.ID"
    ENQ.DATA<3,1> = "EQ"
    ENQ.DATA<4,1> = ACCT.NO

    BEGIN CASE

    CASE SET.FLAG = 1

        ENQ.DATA<2,2> = "BOOKING.DATE"
        ENQ.DATA<3,2> =  OPER.VAL
        ENQ.DATA<4,2> = BOOK.VAL

    CASE SET.FLAG = 2

        ENQ.DATA<2,2> = "VALUE.DATE"
        ENQ.DATA<3,2> =  OPER.VAL
        ENQ.DATA<4,2> = VALUE.VAL

    CASE SET.FLAG = 3

        ENQ.DATA<2,2> = "PROCESSING.DATE"
        ENQ.DATA<3,2> =  OPER.VAL
        ENQ.DATA<4,2> = PROCESS.VAL

    END CASE

    RETURN
*-------------------------------------------------------------------------------------

END

