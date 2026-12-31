*-----------------------------------------------------------------------------
* <Rating>-141</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE AA.GET.SETTLEMENT.LINKED.ARRANGEMENT.ACCT.BAL(ARRANGEMENT.REF, ACCOUNT.CCY, ACCT.WORK.BAL, ACCT.OD.BAL)
*--------------------------------------------------------------------------------------------------------------------*

*** <region name= Program Description>
*** <desc>Purpose of the sub-routine</desc>
*
** This routine will simply call the routine AA.GET.SETTLEMENT.LINKED.ACCT.BAL in order to get
** the available balance. i.e, this routine will return the available balance of arrangement which
** belongs to the ACCOUNTS product line. In future, we can use this routine to implement any logic
** related to settlement property class with ACCOUNTS product line.
*
** Incoming Arguments:
*
*  ARRANGEMENT.REF - Holds the arrangement reference.
*
** Outgoing Arguments:
*
*  ACCOUNT.CCY - Currency in which the balance to be calculated.
*  ACCT.WORK.BAL - Returns the Working balance after subtracting the locked amounts for the given account.
*  ACCT.OD.BAL - Returns Working balance + Available limit amount - any amount locked in the passed a/c.
*
*** </region>

*------------------------------------------------------------------------------------------------------------
*** <region name= Modification History>
*** <desc>Changes done to the sub-routine</desc>
* Modification History :
*
* 29-11-10 - Enhancement - 56328 (MTR3B) / Coding Task - 57525
*            Initial Version. Hirarchy Processing.
*
*** </region>
*------------------------------------------------------------------------------------------------------------

*** <region name= Inserts>
*** <desc>Inserts used in the sub-routine</desc>

    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.AA.ARRANGEMENT

*** </region>
*------------------------------------------------------------------------------------------------------------

*** <region name= Process Logic>
*** <desc>Program Control</desc>

    GOSUB INITIALISE          ;*Initialise the local variables here...

    GOSUB GET.ARRANGEMENT.ACCT.NO        ;* Read and get the information about the incoming account.

* This will return the available balance of the account. The arrangements from account product line is considered
* and processed as similar to the normal accounts. Hence calling the below routine.

    CALL AA.GET.SETTLEMENT.LINKED.ACCT.BAL(ACCOUNT.NO, ACCOUNT.CCY, ACCT.WORK.BAL, ACCT.OD.BAL)

    RETURN

*** </region>
*------------------------------------------------------------------------------------------------------------

*** <region name= Initialise>
*** <desc>Initialise local variables and file variables</desc>

INITIALISE:

    ACCOUNT.CCY = '' ;* Initialise the local variables here...
    ADJ.WORK.BAL = 0
    OD.BAL.AMT = 0

    RETURN

*** </region>
*------------------------------------------------------------------------------------------------------------

*** <region name= Get Arrangement Account Number>
*** <desc>Get Arrangement Account Number</desc>

GET.ARRANGEMENT.ACCT.NO:

    FN.ARRANGEMENT = 'F.AA.ARRANGEMENT'
    F.ARRANGEMENT = ''

    R.ARRANGEMENT = '' ;* Core routine AA.GET.SETTLEMENT is not used since the AA common variables are getting changed.
    ARR.ERR = ''

    CALL F.READ(FN.ARRANGEMENT, ARRANGEMENT.REF, R.ARRANGEMENT, F.ARRANGEMENT, ARR.ERR)

    IF R.ARRANGEMENT THEN
        ACCOUNT.NO = R.ARRANGEMENT<AA.ARR.LINKED.APPL.ID> ;* Contains the account number for the arrangement.
    END

    RETURN

*** </region>
*------------------------------------------------------------------------------------------------------------
    END
