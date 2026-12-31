* Version n dd/mm/yy  GLOBUS Release No. 200508 30/06/05
*-----------------------------------------------------------------------------
* <Rating>0</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE CALC.FROM.DATE.CH(ENQ)
*
* This routine will obtain the OPEN.ONLINE.BAL for the
*
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_ENQUIRY.COMMON
$INSERT I_F.ACCOUNT
$INSERT I_F.DATES
      BDATE = ''
      LOC.POS = ''
*
      LOCATE "VALUE.DATE.SEL" IN ENQ<2,1> SETTING LOC.POS THEN
         BDATE = ENQ<4,LOC.POS>
      END
      IF BDATE EQ '19980101' THEN
         BDATE = ''
      END
      IF BDATE = "" THEN
         BDATE = R.DATES(EB.DAT.TODAY)
         CALL CDT ("",BDATE,'-60C')
      END
      ENQ<4,LOC.POS> = BDATE
*
      RETURN
   END
