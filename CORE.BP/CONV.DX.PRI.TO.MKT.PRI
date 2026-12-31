*
*-----------------------------------------------------------------------------
* <Rating>49</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE CONV.DX.PRI.TO.MKT.PRI(DX.PRICE.ID, R.DX.PRICE, FN.DX.PRICE)
*-----------------------------------------------------------------------------
* Template file routine, to be used as a basis for building a FILE.ROUTINE
* to be run as part of the CONVERSION.DETAILS record.
* This routine should only be used to do such things as change record keys etc
* where ever possible use the RECORD.ROUTINE to convert/populate record data fields.
*-----------------------------------------------------------------------------
* Modification History:
*
*
*-----------------------------------------------------------------------------
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_DAS.COMMON
    $INSERT I_DAS.DX.REP.POSITION

    GOSUB INITIALISATION
    GOSUB PROCESS   ;*move all the DX.PRICE records to  DX.MARKET.PRICE file.

    RETURN
*-----------------------------------------------------------------------------
INITIALISATION:
* open files etc

    FN.DX.REP.POSITION = 'F.DX.REP.POSITION'
    F.DX.REP.POSITION = ''
    CALL OPF(FN.DX.REP.POSITION, F.DX.REP.POSITION)

    RETURN


*-----------------------------------------------------------------------------

*** <region name= PROCESS>
PROCESS:
*** <desc>move all the DX.PRICE records to  DX.MARKET.PRICE file. </desc>

    CONTRACT.CODE = R.DX.PRICE<2>

    DAS.FILE.NAME = 'DX.REP.POSITION'
    DAS.FILE.SUFFIX = ''
    DAS.LIST = dasDxRepPositionForContract
    DAS.ARGS = CONTRACT.CODE

    GOSUB DAS.INTERFACE

    LOOP
        REMOVE DX.REP.POS.ID FROM DAS.LIST SETTING MORE
        CALL F.READ(FN.DX.REP.POSITION, DX.REP.POS.ID, R.DX.REP.POSITION, F.DX.REP.POSITION, ERR)

    WHILE DX.REP.POS.ID:MORE DO
        SOURCE.REF = FIELD(R.DX.REP.POSITION<11,1>, '.',1)
        MATURITY = R.DX.REP.POSITION<4>
        CALL.PUT = R.DX.REP.POSITION<6>
        TRADE.CCY = FIELD(DX.REP.POS.ID, '/',3)

        IF CALL.PUT EQ '' THEN
            STRIKE = ''
            INT.STRIKE = ''
            INT.PRICE = ''
            PRICE = R.DX.PRICE<4>

            GOSUB UPDATE.MARKET.PRICE   ;* Update the Dx Market Price for Future

        END ELSE
            STRIKE = R.DX.REP.POSITION<5>
            INT.STRIKE = R.DX.REP.POSITION<7>
            INT.PRICE = ''

            IF CALL.PUT EQ 'CALL' THEN
                LOCATE STRIKE IN R.DX.PRICE<17,1> SETTING POS THEN
                    PRICE = R.DX.PRICE<19,POS>
                END
                GOSUB UPDATE.MARKET.PRICE         ;* Update the Dx Market Price for CALL Option
            END

            IF CALL.PUT EQ 'PUT' THEN
                LOCATE STRIKE IN R.DX.PRICE<17,1> SETTING POS THEN
                    PRICE = R.DX.PRICE<24,POS>
                END
                GOSUB UPDATE.MARKET.PRICE         ;* Update the Dx Market Price for PUT Option
            END

        END

    REPEAT

    CALL F.DELETE(FN.DX.PRICE, DX.PRICE.ID)

    RETURN
*** </region>

*-----------------------------------------------------------------------------
*** <region name= UPDATE.MARKET.PRICE>
UPDATE.MARKET.PRICE:
***<desc>to update the Market price based on the DX.PRICE</desc>

    CALL DX.MAINTAIN.DX.PRICE('',SOURCE.REF,'',PRICE,INT.PRICE,CONTRACT.CODE,MATURITY,STRIKE,INT.STRIKE,CALL.PUT,'',OPTION.TYPE,TRADE.CCY,USR.FLD.NAME,USR.FLD.VAL,USR.FLD.PRICE,RESVD06,RET.MSG)

    RETURN

*** </region>
*-----------------------------------------------------------------------------

*** <region name= DAS.INTERFACE>
DAS.INTERFACE:
*** <desc></desc>

    CALL DAS(DAS.FILE.NAME,DAS.LIST,DAS.ARGS,DAS.FILE.SUFFIX)

    RETURN

*** </region>

END
