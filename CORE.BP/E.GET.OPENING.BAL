* Version 3 02/06/00  GLOBUS Release No. 200508 30/06/05
*-----------------------------------------------------------------------------
* <Rating>-10</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE E.GET.OPENING.BAL
*-----------------------------------------------------------------------------
* This Routine is to Fetch the Opening Balance for the given Account Number
* and the Booking Date while launching an Enquiry WR.CASH.TRANS.
*-----------------------------------------------------------------------------
* Modification History :
*-----------------------------------------------------------------------------
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_ENQUIRY.COMMON
*-----------------------------------------------------------------------------

    GOSUB INITIALISE
    GOSUB MAIN.PROCESS ; *to get the Opening Balance for the given account.

    RETURN

*
*-----------------------------------------------------------------------------
*

INITIALISE:
*** to initialise the Variables

    ACCT.NO = O.DATA
    BAL.DATE = ''
    ACCT.REC = ''
    BAL.TYPE = 'BOOKING'
    ACCT.BAL = ''
    CREDIT.MVMT = ''
    DEBIT.MVMT = ''
    ERR.MSG = ''

    RETURN

*
*-----------------------------------------------------------------------------
*
*** <region name= MAIN.PROCESS>
MAIN.PROCESS:
*** <desc>to get the Opening Balance for the given account.</desc>

*** Get the Booking date given in the Selection Criteria

    SEL.FIELDS = RAISE(ENQ.SELECTION<2>)

    LOCATE "BOOKING.DATE" IN SEL.FIELDS SETTING POS THEN

        SEL.DATE = ENQ.SELECTION<4,POS>
        CONVERT ' ' TO FM IN SEL.DATE
        START.DATE = SEL.DATE<1>
        CALL CDT('',START.DATE,"-1W")

*** Get the Opening Balance
        CALL EB.GET.ACCT.BALANCE(ACCT.NO, ACCT.REC, BAL.TYPE, START.DATE, '', ACCT.BAL, CREDIT.MVMT, DEBIT.MVMT, ERR.MSG)

*** Assigning the Opening Balance to O.DATA
        O.DATA = ACCT.BAL

    END

    RETURN

*** </region>
*-----------------------------------------------------------------------------

    END
