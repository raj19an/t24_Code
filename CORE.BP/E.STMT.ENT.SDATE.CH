* Version n dd/mm/yy  GLOBUS Release No. 200508 30/06/05
*-----------------------------------------------------------------------------
* <Rating>-1</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE E.STMT.ENT.SDATE.CH
*
* This subroutine will obtain the SELECTION.DATE from the
* ENQUIRY selection
*
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_ENQUIRY.COMMON
$INSERT I_F.DATES
      BDATE = R.DATES(EB.DAT.TODAY)
      CALL CDT ("",BDATE,'-60C')
      O.DATA = BDATE

*      O.DATA = ENQ.SELECTION<4,2>
      RETURN
   END
