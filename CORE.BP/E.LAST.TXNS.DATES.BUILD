*-----------------------------------------------------------------------------
* <Rating>-45</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE E.LAST.TXNS.DATES.BUILD(ENQ.DATA)
*-----------------------------------------------------------------------------
* We need to get last n txns for an account within last 6 months. Hence we need
* to calculate the start.date and end date to fetch the txns. The end date remains
* today, whereas the startdate is 6 months before from today. In this routine we
* arrive the start date and end date and populate it in ENQ.DATA. So that the
* core routine could get entries within this period.
****

    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_GTS.COMMON
    $INSERT I_ENQUIRY.COMMON
    $INSERT I_F.COMPANY
    $INSERT I_F.ACCOUNT
*-----------------------------------------------------------------------------
    GOSUB INITIALISE
    GOSUB DETERMINE.START.DATE
    GOSUB FORM.ENQ.DATA

    RETURN
*-----------------------------------------------------------------------------
INITIALISE:
*------------
    END.DATE = TODAY
    Y.DATE = TODAY[7,2]
    CURR.MONTH = TODAY[5,2]
    START.MONTH = CURR.MONTH - 6        ;* start month is 6 months from now

    RETURN
*-----------------------------------------------------------------------------
DETERMINE.START.DATE:
*--------------------
*
    IF START.MONTH < 0 THEN
        Y.MONTH = 12 + START.MONTH
        Y.YEAR = TODAY[1,4] - 1
    END ELSE
        Y.MONTH = START.MONTH
        Y.YEAR = TODAY[1,4]
    END
*
    IF Y.MONTH LT 10 THEN
        Y.MONTH = "0":Y.MONTH ;* Append zero to date
    END
*
    START.DATE = Y.YEAR:Y.MONTH:Y.DATE
    GOSUB GET.START.DATE.FOR.MONTH.END
    BOOK.DATES = START.DATE:@SM:END.DATE

    RETURN
*-----------------------------------------------------------------------------
GET.START.DATE.FOR.MONTH.END:
*------------------------------------
*
* Now we need to derive the Last Calendar Date for the month which could be 30 or 31
* Supply an invalid date with a -1C displacement to CDT and it will give us the real last calendar
* date for the month.

    MY.REGION = R.COMPANY(EB.COM.LOCAL.REGION)

    END.DATE.DISPL = "+1C"
    CALL CDT(MY.REGION,START.DATE, END.DATE.DISPL)

    END.DATE.DISPL = "-1C"
    CALL CDT(MY.REGION,START.DATE, END.DATE.DISPL)

    RETURN
*-----------------------------------------------------------------------------
FORM.ENQ.DATA:
*-------------
*
    ENQ.DATA<2,-1> = "BOOKING.DATE"
    ENQ.DATA<3,-1> = "RG"
    ENQ.DATA<4,-1> = BOOK.DATES

    RETURN
*-----------------------------------------------------------------------------

END

