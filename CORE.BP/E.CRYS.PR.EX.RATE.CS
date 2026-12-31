* Version n dd/mm/yy  GLOBUS Release No. 200508 30/06/05
*-----------------------------------------------------------------------------
* <Rating>0</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE E.CRYS.PR.EX.RATE.CS

$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_ENQUIRY.COMMON

      MARKET.PRICE = FIELD(O.DATA,"@",1)
      MARKET.PRICE.SEC = FIELD(O.DATA,"@",2)
      IF MARKET.PRICE.SEC THEN
         O.DATA = MARKET.PRICE / MARKET.PRICE.SEC
      END ELSE
         O.DATA = 0
      END
      RETURN
   END
