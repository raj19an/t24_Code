* Version 3 02/06/00  GLOBUS Release No. G11.0.00 29/06/00
*-----------------------------------------------------------------------------
* <Rating>-10</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE EU.LD.PRINC.INC
*-----------------------------------------------------------------------------
* Program Description  : Input routine for LD.LOANS.AND.DEPOSITS,PRINC
*                        Created as part of EN_10002708
*-----------------------------------------------------------------------------
* Modification History :
*-----------------------------------------------------------------------------
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_F.LD.LOANS.AND.DEPOSITS
*-----------------------------------------------------------------------------

* Check that this is a non-revolving commitment

   CONTRACT.CATEGORY = R.NEW(LD.CATEGORY)
   CONTRACT.TYPE = R.NEW(LD.L.C.U.TYPE)
   NON.REVOLVING.TYPES = 'NON-REVOLVING':VM:'NC'
   
   IF CONTRACT.CATEGORY GE 21095 AND CONTRACT.CATEGORY LE 21099 THEN ; * Commitment
      IF CONTRACT.TYPE MATCHES NON.REVOLVING.TYPES THEN

         OUTSTANDING.AMOUNT = ''
         CALL EU.LD.COM.OUTSTANDING(OUTSTANDING.AMOUNT)
         
         R.NEW(LD.AMOUNT.INCREASE) = OUTSTANDING.AMOUNT
         R.NEW(LD.AMT.V.DATE) = TODAY
         
      END
   END

      RETURN

*-----------------------------------------------------------------------------
*
   END

