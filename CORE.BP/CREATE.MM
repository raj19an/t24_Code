*-----------------------------------------------------------------------------
* <Rating>0</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE CREATE.MM
*-----------------------------------------------------------------------------
* Modification History :
*-----------------------
*07/07/09 - BG_100024380(TTS0908303)
*          The New User Routine created to input a MM contract through OFS.
*          This routine needs to be attached in the version record of the
*          Application MM.MONEY.MARKET as a Auth Routine.
*
* Created by : cbaskar@temenos.com
*------------------------------------------------------------------------------
    $INSERT I_COMMON
    $INSERT I_EQUATE
    Y.MSG = "MM.MONEY.MARKET,/I/PROCESS//0,SUSER2/123456,MM0100209143,CUSTOMER.ID=562006,CURRENCY=USD,PRINCIPAL=1000,MATURITY.DATE=1M,CATEGORY=21053,INTEREST.RATE=4"
    Y.MSG.ID = ''
    Y.OFS = "OFSHLB"
    OPTIONS = ''
    CALL OFS.POST.MESSAGE(Y.MSG,Y.MSG.ID,Y.OFS,OPTIONS)
    RETURN
END
