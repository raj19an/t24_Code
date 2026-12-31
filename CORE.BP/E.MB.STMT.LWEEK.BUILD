*-----------------------------------------------------------------------------
* <Rating>-20</Rating>
*-----------------------------------------------------------------------------
******************************************************************************************
* Subroutine Type: Subroutine

* Incoming : ENQ.DATA Common Variable contains all the Enquiry Selection Criteria Details

* Outgoing : ENQ.DATA Common Variable

* Attached to : ENQUIRY STMT.ENT.BOOK.LWEEK

* Purpose  : To get the Selection Field values and passed to main routine

************************************************************************************************

    SUBROUTINE E.MB.STMT.LWEEK.BUILD(ENQ.DATA)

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
**************
    ACCT.POS = ""
    ACCT.NO = ""
    BOOK.VAL = ""
    DATE.FLAG = ""

    RETURN

*********************
PROCESS:
*********************

    LOCATE "ACCT.ID" IN ENQ.DATA<2,1> SETTING ACCT.POS THEN
        ACCT.NO = ENQ.DATA<4,ACCT.POS>
    END

    BOOK.VAL = "!TODAY-7W"
    DATE.FLAG = "BOOK"

    ENQ.DATA<2,1> = "ACCT.ID"
    ENQ.DATA<3,1> = "EQ"
    ENQ.DATA<4,1> = ACCT.NO

    ENQ.DATA<2,2> = "BOOKING.DATE"
    ENQ.DATA<3,2> = "GT"
    ENQ.DATA<4,2> = BOOK.VAL

    RETURN
END

