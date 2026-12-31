* Version 1 13/04/00  GLOBUS Release No. 200508 30/06/05
*-----------------------------------------------------------------------------
* <Rating>-27</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE DX.PRI.TO.MKT.PRI(DX.REP.POS.ID)
*-----------------------------------------------------------------------------
* Mutli-threaded Close of Business routine
*
*-----------------------------------------------------------------------------
* Modification History:
*
* 06/08/2010 - 74186
*              When DX.PRICE is converted to DX.MARKET.PRICE , it builds with incorrect key.
*
* 
*-----------------------------------------------------------------------------
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_DX.PRI.TO.MKT.PRI.COMMON
*-----------------------------------------------------------------------------
* Perform the transaction/contract processing in this routine. All files & standard
* variables should be setup in XX.EOD.LOAD and passed using the named common I_DX.PRI.TO.MKT.PRI.EOD.COMMON
    R.DX.REP.POSITION = ''
    ERR = ''
    CALL F.READ(FN.DX.REP.POSITION, DX.REP.POS.ID, R.DX.REP.POSITION, F.DX.REP.POSITION, ERR)

    SOURCE.REF = FIELD(R.DX.REP.POSITION<11,1>, '.',1)
    MATURITY = R.DX.REP.POSITION<4>
    CALL.PUT = R.DX.REP.POSITION<6>
    TRADE.CCY = FIELD(DX.REP.POS.ID, '/',3)
    GOSUB READ.DX.PRICE

    IF CALL.PUT EQ '' THEN
        STRIKE = ''
        INT.STRIKE = ''
        INT.PRICE = ''
        PRICE = R.DX.PRICE<4>

        GOSUB UPDATE.MARKET.PRICE       ;* Update the Dx Market Price for Future

    END ELSE
        STRIKE = R.DX.REP.POSITION<7>
        INT.STRIKE = R.DX.REP.POSITION<5>
        INT.PRICE = ''

        IF CALL.PUT EQ 'CALL' THEN
            LOCATE STRIKE IN R.DX.PRICE<17,1> SETTING POS THEN
                PRICE = R.DX.PRICE<19,POS>
            END
            GOSUB UPDATE.MARKET.PRICE   ;* Update the Dx Market Price for CALL Option
        END

        IF CALL.PUT EQ 'PUT' THEN
            LOCATE STRIKE IN R.DX.PRICE<17,1> SETTING POS THEN
                PRICE = R.DX.PRICE<24,POS>
            END
            GOSUB UPDATE.MARKET.PRICE   ;* Update the Dx Market Price for PUT Option
        END

    END


    CALL F.DELETE(FN.DX.PRICE, DX.PRICE.ID)

    RETURN
*** </region>

*-----------------------------------------------------------------------------
*** <region name= UPDATE.MARKET.PRICE>
UPDATE.MARKET.PRICE:
***<desc>to update the Market price based on the DX.PRICE</desc>
    OPTION.TYPE = ''
    USR.FLD.NAME = ''
    USR.FLD.VAL = ''
    USR.FLD.PRICE =''

    CALL DX.MAINTAIN.DX.PRICE('',SOURCE.REF,'',PRICE,INT.PRICE,CONTRACT.CODE,MATURITY,STRIKE,INT.STRIKE,CALL.PUT,'',OPTION.TYPE,TRADE.CCY,USR.FLD.NAME,USR.FLD.VAL,USR.FLD.PRICE,RESVD06,RET.MSG)

    RETURN

*** </region>
*-----------------------------------------------------------------------------

*** <region name= READ.DX.PRICE>
READ.DX.PRICE:
*** <desc>READ DX.PRICE  </desc>
    CONTRACT.CODE = FIELD(DX.REP.POS.ID,'/',2)
    DX.PRICE.ID = PRICE.SET:'-':CONTRACT.CODE:'-':MATURITY
    R.DX.PRICE = ''
    YERR = ''
    CALL F.READ(FN.DX.PRICE,DX.PRICE.ID,R.DX.PRICE,F.DX.PRICE,YERR)

    RETURN
*** </region>


END
