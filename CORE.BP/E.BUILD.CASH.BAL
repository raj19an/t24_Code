*-----------------------------------------------------------------------------
* <Rating>0</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE E.BUILD.CASH.BAL(ENQ.DATA)
*-----------------------------------------------------------------------------
* Its a build routine used in the NOFILE enquiry CASH.BALANCE.FORECAST
*-----------------------------------------------------------------------------
* MODIFICATION HISTORY
* 
*-----------------------------------------------------------------------------
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_ENQUIRY.COMMON

    LOCATE "PORTFOLIO.ID" IN ENQ.DATA<2,1> SETTING ID.POS THEN
        PF.ID = ENQ.DATA<4,ID.POS>
    END
    LOCATE "AM.CRITERIA" IN ENQ.DATA<2,2> SETTING ID.POS THEN
        AM.CRI = ENQ.DATA<4,ID.POS>
    END
    IF PF.ID NE '' AND AM.CRI NE '' THEN
        ENQ.ERROR = 'Enter either Portfolio or Criteria group-not both'
    END
    RETURN

END
