* Version n dd/mm/yy  GLOBUS Release No. 200512 09/12/05
*-----------------------------------------------------------------------------
* <Rating>380</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE EU.SC.POS.BUILD(SCPOS.ID)
********************************************************
** This eod routine is used to rebuild the SC.POSITIONS.
** Becuase SECURITY.TRANS has been rebuilt already.
*
*  22/08/05 - EN_10002628
*             Multi-threading of EU EOD Process
*             Ref SAR-2005-07-19-0008
********************************************************
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_F.SC.PARAMETER
$INSERT I_EU.COMMON
$INSERT I_EU.SC.POS.BUILD.COMMON

      GOSUB INITIALISE
      GOSUB PROCESS
      RETURN
*
***********
INITIALISE:
***********
      PROCESS.REC = 1
      RETURN
*
********
PROCESS:
********
      BEGIN CASE
         CASE SC.PARAM.REC<SC.PARAM.RECALC.COST> = 'TRADE.DATE'
            READV DUM FROM FV.TRN.CON.TRADE.DATE, SCPOS.ID, 0 ELSE PROCESS.REC = ''
         CASE SC.PARAM.REC<SC.PARAM.RECALC.COST> = 'VALUE.DATE'
            READV DUM FROM FV.TRN.CON.VALUE.DATE, SCPOS.ID, 0 ELSE PROCESS.REC = ''
         CASE 1
            READV DUM FROM FV.TRN.CON.TRADE.DATE, SCPOS.ID, 0 ELSE PROCESS.REC = ''
      END CASE

      IF PROCESS.REC THEN
         C$EU.CONV.ERROR = ""
         CALL SC.RECALC.SEC.POSN(SCPOS.ID)
      END
*
      IF ETEXT THEN C$EU.CONV.ERROR = ETEXT
      RETURN
   END

