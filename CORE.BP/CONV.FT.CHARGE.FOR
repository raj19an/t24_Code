*-----------------------------------------------------------------------------
* <Rating>0</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE CONV.FT.CHARGE.FOR(YID,YREC,YFILE)
      * This is the conversion routine which is called from the
      * conversion detail CONV.FUNDS.TRANSFER.CHARGE.FOR
      * Modification history
      ***********************
      * 27/08/03 - CI_10012037
      *            The field CUSTOMER.SPREAD is not converted correctly.
      ******************************************************************
$INSERT I_COMMON
$INSERT I_EQUATE
      * It checks the CHARGE.FOR field. If the value is other than null, SENDER and
      * RECEIVER, it assigns the value to CUSTOMER.SPREAD.
      IF (YREC<52,1> NE '') AND (YREC<52,1> NE 'SENDER') AND (YREC<52,1> NE 'RECEIVER') THEN
         YREC<53> = YREC<52,1>
         YREC<52,1> = ''
      END
      RETURN
   END
