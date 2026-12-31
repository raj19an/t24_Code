*-----------------------------------------------------------------------------
* <Rating>-43</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE AA.GET.SETTLEMENT.LINKED.ARRANGEMENT.BAL(ARRANGEMENT.ID, AVAILABLE.AMOUNT, TO.CHECK.ACTIVITY, RESERVED.2, RESERVED.3, RETURN.ERROR)
*------------------------------------------------------------------------------------------------------------

*** <region name= Program Description>
*** <desc>Purpose of the sub-routine</desc>
*
** This routine will determine the available balance of the arrangement linked as the
** settlement account in due processing. This routine will calculate the available balance
** based on the payment rules defined for an activity which is given in the new field PAYIN.ACTIVITY.
*
*  Incoming Arguments:
*
*  ARRANGEMENT.ID - Holds the Arrangement ID which is linked as the settlement account.
*  TO.CHECK.ACTIVITY - Activity to be triggered in another arrangement.
*
*  Outgoing Arguments:
*
*  AVAILABLE.AMOUNT - Available amount for the given arrangement to make settlement.
*  RETURN.ERROR - Variable will return error if any.
*
*  RESERVED.1 - This parameter will be used in future.
*  RESERVED.2 - This parameter will be used in future.
*  RESERVED.3 - This parameter will be used in future.
*
*** </region>

*------------------------------------------------------------------------------------------------------------
*** <region name= Modification History>
*** <desc>Changes done to the sub-routine</desc>
* Modification History :
*
* 03-09-10 - Enhancement - 56325(MTR3B) / Coding Task - 58434
*            Initial version. (Link to Another Arrangement)
*
* 07-10-10 - Enhancement - 56325(MTR3B) / Coding Task - 92378
*            Linking to another Arrangement
*
* 18/10/10 - Task : 109199
*            Defect : 105559
*            Product only properties require date to be passed to return record from CAT file
*
* 29-11-10 - Enhancement - 56328 (MTR3B) / Coding Task - 57525
*            Hirarchy Processing. Just comments given.
*
*** </region>
*------------------------------------------------------------------------------------------------------------

*** <region name= Inserts>
*** <desc>Inserts used in the sub-routine</desc>

    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_AA.APP.COMMON
    $INSERT I_AA.CONTRACT.DETAILS

*** </region>
*------------------------------------------------------------------------------------------------------------

*** <region name= Process Logic>
*** <desc>Program Control</desc>
    AVAILABLE.AMOUNT = ""

    OPTION = 'SAVE'

    GOSUB CALL.AA.COMMON.MANAGER        ;* Call AA.COMMON.MANAGER to store AA commons.

    SAVE.AA.ACCOUNT.DETAILS = AA$ACCOUNT.DETAILS

    SAVE.EFFECTIVE.DATE = AA$ACTIVITY.EFF.DATE ;* Save and Restore effective date

    AA$ACCOUNT.DETAILS = ""

    OPTION = 'CLEAR'

    GOSUB CALL.AA.COMMON.MANAGER        ;* Call AA.COMMON.MANAGER to clear AA commons.

    GOSUB GET.PROPERTY.RECORD ;* Get Payout Rules Property record.

    NEW.AA.ACCOUNT.DETAILS = AA$ACCOUNT.DETAILS

    GOSUB CALL.APPLY.PAYMENT.RULES      ;* Get Bill property due balances.

    OPTION = 'RESTORE'

    GOSUB CALL.AA.COMMON.MANAGER        ;* Call AA.COMMON.MANAGER to restore AA commons.

    AA$ACCOUNT.DETAILS = SAVE.AA.ACCOUNT.DETAILS

    AA$ACTIVITY.EFF.DATE = SAVE.EFFECTIVE.DATE

    RETURN

*** </region>
*------------------------------------------------------------------------------------------------------------

*** <region name= Call AA.COMMON.MANAGER>
*** <desc>Make a cakk to AA.COMMON.MANAGER which helps to save/clear/restore the AA commons</desc>

CALL.AA.COMMON.MANAGER:

    OPT.TYPE = ''
    CALL AA.COMMON.MANAGER(OPTION, OPT.TYPE)

    RETURN

*** </region>
*------------------------------------------------------------------------------------------------------------

*** <region name= Get Property Record>
*** <desc>Get Payout Rules Property record</desc>

GET.PROPERTY.RECORD:

    TEMPLATE = ''   ;* Initialise the necessary parameters...
    PROPERTY = FIELD(TO.CHECK.ACTIVITY,"-",3,1)   ;* Doubt
    PROPERTY.DATE = SAVE.EFFECTIVE.DATE
    AA$PROPERTY.CLASS.ID = 'PAYOUT.RULES'
    BASE.ARR.REC = ''
    R.PAYMENT.RULES = ''
    RETURN.ERROR = ''

    CALL AA.GET.PROPERTY.RECORD(TEMPLATE, ARRANGEMENT.ID, PROPERTY, PROPERTY.DATE, AA$PROPERTY.CLASS.ID, BASE.ARR.REC, R.PAYMENT.RULES, RETURN.ERROR)

    RETURN

*** </region>
*------------------------------------------------------------------------------------------------------------

*** <region name= Call Apply Payment Rules>
*** <desc>Make a Call to AA.APPLY.PAYMENT.RULES which will return the property due balances</desc>

CALL.APPLY.PAYMENT.RULES:

    APPL.TYPE = ''  ;* Initialise the necessary parameters here...
    APPL.ORDER = ''
    PAYMENT.PROPERTIES = ''
    REPAYMENT.DATE = ''
    BILL.REFERENCE = ''
    BILL.STATUS = ''
    BILL.PROPERTY = ''
    BILL.PAYMENT.DATE = ''
    RETURN.ERROR = ''

    CALL AA.APPLY.PAYMENT.RULES(ARRANGEMENT.ID, APPL.TYPE, APPL.ORDER, PAYMENT.PROPERTIES, REPAYMENT.DATE, BILL.REFERENCE, BILL.STATUS,
    BILL.PROPERTY, BILL.PROPERTY.DUE.AMOUNT, BILL.PAYMENT.DATE, R.PAYMENT.RULES, RETURN.ERROR)

    CHANGE SM TO VM IN BILL.PROPERTY.DUE.AMOUNT
    CHANGE VM TO FM IN BILL.PROPERTY.DUE.AMOUNT

    AVAILABLE.AMOUNT = SUM(BILL.PROPERTY.DUE.AMOUNT)

    RETURN

*** </region>
*------------------------------------------------------------------------------------------------------------

    END
