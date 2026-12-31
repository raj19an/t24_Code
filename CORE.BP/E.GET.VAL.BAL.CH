* Version n dd/mm/yy  GLOBUS Release No. 200508 30/06/05
*-----------------------------------------------------------------------------
* <Rating>0</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE E.GET.VAL.BAL.CH
*
* This routine will obtain the OPEN.ONLINE.BAL for the
* account number entered. Called by enquiry STMT.ENT.BCA1.V.
*
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_ENQUIRY.COMMON
$INSERT I_F.ACCOUNT
$INSERT I_F.DATES
*
      BDATE = ''
      LOC.POS = ''
      LOCATE "VALUE.DATE.SEL" IN ENQ.SELECTION<2,1> SETTING LOC.POS THEN
         BDATE = ENQ.SELECTION<4,LOC.POS>
      END
      CALL CDT("",BDATE,'-1C')
      IF BDATE = "" THEN
         BDATE = R.DATES(EB.DAT.TODAY)
         CALL CDT ("",BDATE,'-60C')
      END
      INP.ACCOUNT = O.DATA
      INP.DATE = BDATE
      Y.OUT.DATA = ''
      CALL GET.ENQ.BALANCE(INP.ACCOUNT,INP.DATE,Y.OUT.DATA)
      O.DATA = Y.OUT.DATA
*
   END
