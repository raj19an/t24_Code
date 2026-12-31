* Version n dd/mm/yy  GLOBUS Release No. 200508 30/06/05
*-----------------------------------------------------------------------------
* <Rating>100</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE E.CALC.NOM.TOTAL.CH

$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_ENQUIRY.COMMON

      TOT.NOM = FIELD(O.DATA,"@",1,1)
      IF TOT.NOM EQ '' THEN TOT.NOM = 0
      NOMINAL = FIELD(O.DATA,"@",2,1)
      FLAG = FIELD(O.DATA,"@",3,1)

      IF FLAG NE "R" AND FLAG NE "D" THEN
         TOT.NOM += NOMINAL
         *END ELSE
         *TOT.NOM = "REVERSAL OR DELETED"
      END

      O.DATA = TOT.NOM
      RETURN
   END
