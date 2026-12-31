*-----------------------------------------------------------------------------
* <Rating>-1</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE E.CONV.SEAT.OVERAL.RES
**********************************************************************************************
* Conversion routine attached to the ENQUIRY SCRIPT.SUMMARY
* Populate the status based on the OVERALL.RESULT value in SEAT.RESULTS
**********************************************************************************************

    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_ENQUIRY.COMMON

    BEGIN CASE

    CASE O.DATA EQ ''
        O.DATA = 'NO SEAT RTN'  ;* If no SEAT routine is attached then OVERALL.RESULT is ''

    CASE O.DATA EQ 0
        O.DATA = "SUCCESS"

    CASE OTHERWISE
        O.DATA = "FAILURE"

    END CASE

    RETURN
END

