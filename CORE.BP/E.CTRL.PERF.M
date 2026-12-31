* Version n dd/mm/yy  GLOBUS Release No. 200508 30/06/05
*-----------------------------------------------------------------------------
* <Rating>0</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE E.CTRL.PERF.M(ENQUIRY.DATA)
************************************************************************
*
* GLOBUS_BG_100002102
*          Consolidated changes for TAKE ON TYPE returns.
*
* 13/01/2004 - EN_10002106
*              A check is made for a valid PERF.TYPE.
*
* 27/04/04 - EN_10002250
*            Annualised Deitz Performance
*            Centralise Processing
************************************************************************
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_ENQUIRY.COMMON
      START.DATE.DEF = TODAY
      PERIOD = "MONTHLY"
      CALL AM.ENQ.PERF.VALIDATE(ENQUIRY.DATA,START.DATE.DEF,PERIOD,"","")
      IF E THEN
         CALL TXT(E)
         ENQ.ERROR = E
      END
      RETURN

   END
